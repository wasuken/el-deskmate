;;; deskmate-core.el --- ペットのプラグインと共通処理 -*- lexical-binding: t; -*-

(require 'cl-lib)

(defvar deskmate-plugin-state-functions nil
  "Functions called when plugins start or stop.")
(defvar deskmate--speech-history)
(declare-function deskmate-snapshot "deskmate-state")
(declare-function deskmate-register-source "deskmate-events")
(declare-function deskmate-unregister-source "deskmate-events")
(declare-function deskmate-emit "deskmate-events")
(defvar deskmate-mode)

(require 'deskmate-custom)
(require 'deskmate-events)
(require 'deskmate-queue)
(require 'deskmate-watchdog)
(defcustom deskmate-plugins nil
  "ペットをオンにしたときに使うプラグインの一覧。"
  :group 'deskmate :type '(repeat symbol))

(defvar deskmate--plugins (make-hash-table :test #'eq))
(defvar deskmate--active nil)
(defvar deskmate--running nil)

(cl-defun deskmate-define-plugin (name &key on off)
  "NAMEの起動関数ONと停止関数OFFを登録する。どちらも引数は取らない。"
  (puthash name (cons on off) deskmate--plugins))

(defun deskmate--call (name function)
  (condition-case err
      (progn (when function (funcall function)) t)
    (error
     (if deskmate--watchdog-starting
         (deskmate--watchdog-problem (format "プラグイン %s" name) (error-message-string err))
       (message "ペットのプラグイン %s: %s" name (error-message-string err)))
     nil)))

(defun deskmate--sync ()
  (cond
   ((and (bound-and-true-p deskmate-mode) (not deskmate--running))
    (setq deskmate--running t deskmate--speech-history nil)
    (let ((deskmate--watchdog-starting t))
      (dolist (name (delete-dups (copy-sequence deskmate-plugins)))
        (when-let* ((plugin (gethash name deskmate--plugins)))
          (if (deskmate--call name (car plugin))
              (push (cons name (cdr plugin)) deskmate--active)
            (deskmate--call name (cdr plugin))))))
    (deskmate--watchdog-startup-complete)
    (run-hook-with-args 'deskmate-plugin-state-functions t))
   ((and deskmate--running (not (bound-and-true-p deskmate-mode)))
    (setq deskmate--running nil)
    (dolist (plugin deskmate--active)
      (deskmate--call (car plugin) (cdr plugin)))
    (setq deskmate--active nil)
    (deskmate--speech-off)
    (run-hook-with-args 'deskmate-plugin-state-functions nil))))

(cl-defstruct (deskmate--source (:constructor deskmate--make-source))
  id epoch (sequence 0))

(defun deskmate-open-source (id)
  "Register ID and return its event source handle."
  (deskmate--make-source :id id :epoch (deskmate-register-source id)))

(defun deskmate-close-source (source)
  "Unregister SOURCE when non-nil."
  (when source
    (deskmate-unregister-source (deskmate--source-id source))))

(defun deskmate-emit-source (source kind activity)
  "Emit KIND for ACTIVITY using SOURCE and its sequence counter."
  (let ((sequence (cl-incf (deskmate--source-sequence source))))
    (deskmate-emit (list :schema-version 1
                     :pet-id (plist-get (deskmate-snapshot) :id)
                     :source-id (deskmate--source-id source)
                     :source-epoch (deskmate--source-epoch source)
                     :sequence sequence
                     :event-id (number-to-string sequence)
                     :activity-id activity
                     :kind kind))))

(defcustom deskmate-speech-gap 10
  "ペットの発話の間に空ける秒数。"
  :group 'deskmate
  :type 'natnum)

(cl-defstruct (deskmate--utterance (:constructor deskmate--make-utterance))
  priority state text queued valid key cooldown)

(defvar deskmate--reactions nil)
(defvar deskmate--reaction-timer nil)
(defvar deskmate--last-reaction (make-hash-table :test #'equal))
(defvar deskmate--last-spoken nil)
(defvar deskmate--speech-history nil)

(defun deskmate--on-cooldown-p (key cooldown now)
  (let ((last (gethash key deskmate--last-reaction)))
    (and last (> cooldown 0) (< (- now last) cooldown))))

(defun deskmate--speech-discard-p (utterance now)
  (let ((cooldown (deskmate--utterance-cooldown utterance))
        (valid (deskmate--utterance-valid utterance)))
    (or (and (/= (deskmate--utterance-priority utterance) 10)
             (>= (- now (deskmate--utterance-queued utterance)) 60))
        (and cooldown (deskmate--on-cooldown-p (deskmate--utterance-key utterance) cooldown now))
        (and valid (not (funcall valid))))))

(defun deskmate--speech-cancel-timer ()
  (when deskmate--reaction-timer
    (cancel-timer deskmate--reaction-timer)
    (setq deskmate--reaction-timer nil)))

(defun deskmate--speech-off ()
  (deskmate--speech-cancel-timer)
  (setq deskmate--reactions nil deskmate--last-spoken nil))

(defun deskmate--speech-render (utterance now)
  (let ((state (deskmate--utterance-state utterance))
        (text (deskmate--utterance-text utterance)))
    (deskmate-set-state state)
    (deskmate-say text)
    (setq deskmate--last-spoken now)
    (when (deskmate--utterance-cooldown utterance)
      (puthash (deskmate--utterance-key utterance) now deskmate--last-reaction))
    (push (list now (deskmate--utterance-priority utterance) state text) deskmate--speech-history)
    (when-let* ((last (nthcdr 19 deskmate--speech-history)))
      (setcdr last nil))))

(defun deskmate--flush-reactions ()
  (let* ((now (float-time))
         (idle (current-idle-time))
         (ready (and idle (>= (float-time idle) 1.5) (not (input-pending-p)))))
    (setq deskmate--reactions
          (cl-delete-if (lambda (utterance) (deskmate--speech-discard-p utterance now))
                        deskmate--reactions))
    (while (and ready deskmate--reactions
                (or (null deskmate--last-spoken)
                    (>= (- now deskmate--last-spoken) deskmate-speech-gap)))
      (let ((utterance (pop deskmate--reactions)))
        (unless (deskmate--speech-discard-p utterance now)
          (deskmate--speech-render utterance now))))
    (unless deskmate--reactions
      (deskmate--speech-cancel-timer))))

(defun deskmate--speech-enqueue (priority state text &optional valid key cooldown)
  (when (and deskmate--running (bound-and-true-p deskmate-mode))
    (let ((utterance (deskmate--make-utterance
                      :priority priority :state state :text text :queued (float-time)
                      :valid valid :key key :cooldown cooldown)))
      (setq deskmate--reactions
            (cl-stable-sort (append deskmate--reactions (list utterance))
                            #'> :key #'deskmate--utterance-priority))
      (unless deskmate--reaction-timer
        (setq deskmate--reaction-timer (run-at-time 0 0.2 #'deskmate--flush-reactions))))))

(cl-defun deskmate-react (key state text &key (cooldown 300) (priority 5))
  "入力が落ち着いたら優先度PRIORITYでSTATEとTEXTを出す。
KEYごとにCOOLDOWN秒あける。"
  (when (and deskmate--running (bound-and-true-p deskmate-mode))
    (let ((now (float-time))
          (priority (deskmate--priority 'plugin key priority)))
      (unless (or (deskmate--on-cooldown-p key cooldown now)
                  (and (> cooldown 0)
                       (cl-find-if (lambda (utterance)
                                     (and (deskmate--utterance-cooldown utterance)
                                          (equal key (deskmate--utterance-key utterance))
                                          (not (deskmate--speech-discard-p utterance now))))
                                   deskmate--reactions)))
        (deskmate--speech-enqueue priority state text nil key cooldown)))))


(defvar deskmate-refresh-functions nil
  "Functions called after a state change to refresh the display.")

(defun deskmate-set-state (state &optional seconds)
  "Show STATE for SECONDS, defaulting to the configured action duration.
With the mode disabled this is a no-op. Return a cancellable playback ID."
  (interactive (list (intern (completing-read "Pet state: " deskmate--states nil t))))
  (unless (memq state deskmate--states)
    (user-error "Unknown pet state: %s" state))
  (when-let* ((deskmate-mode) (instance (deskmate-default-instance)))
    (let ((id (deskmate--request instance state (or seconds deskmate-action-duration))))
      (run-hooks 'deskmate-refresh-functions)
      id)))

(provide 'deskmate-core)
