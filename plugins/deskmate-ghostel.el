;;; deskmate-ghostel.el --- Ghostelの仕事をペットに伝える -*- lexical-binding: t; -*-

(require 'deskmate-core)

(declare-function ghostel-foreground-pid "ghostel")

(defcustom deskmate-ghostel-ignored-commands
  '("vim" "nvim" "less" "man" "ssh" "tmux" "htop" "top" "codex" "claude")
  "作業として扱わないGhostelのコマンド名。"
  :group 'deskmate
  :type '(repeat string))

(defconst deskmate-ghostel-minimum 3)
(defvar deskmate-ghostel-source nil)
(defvar deskmate-ghostel-jobs (make-hash-table :test #'eq))
(defvar deskmate-ghostel-pending nil)

(cl-defstruct (deskmate-ghostel-job (:constructor deskmate-ghostel-make-job))
  start timer id ignored)

(defun deskmate-ghostel-announce (job)
  (let ((id (symbol-name (gensym "ghostel-"))))
    (setf (deskmate-ghostel-job-id job) id)
    (deskmate-emit-source deskmate-ghostel-source 'started id)))

(defun deskmate-ghostel-check (buffer job)
  (when (and (buffer-live-p buffer) (eq (gethash buffer deskmate-ghostel-jobs) job))
    (setf (deskmate-ghostel-job-timer job) nil)
    (let ((command (with-current-buffer buffer
                     (when-let* (((fboundp 'ghostel-foreground-pid))
                                 (pid (ghostel-foreground-pid)))
                       (alist-get 'comm (process-attributes pid))))))
      (if (member command deskmate-ghostel-ignored-commands)
          (setf (deskmate-ghostel-job-ignored job) t)
        (deskmate-ghostel-announce job)))))

(defun deskmate-ghostel-start (buffer)
  (when (and (buffer-live-p buffer) (not (gethash buffer deskmate-ghostel-jobs)))
    (let ((job (deskmate-ghostel-make-job :start (float-time))))
      (puthash buffer job deskmate-ghostel-jobs)
      (with-current-buffer buffer
        (add-hook 'kill-buffer-hook #'deskmate-ghostel-killed nil t))
      (setf (deskmate-ghostel-job-timer job)
            (run-at-time deskmate-ghostel-minimum nil #'deskmate-ghostel-check buffer job)))))

(defun deskmate-ghostel-forget (buffer job)
  (remhash buffer deskmate-ghostel-jobs)
  (when-let* ((timer (deskmate-ghostel-job-timer job)))
    (cancel-timer timer))
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (remove-hook 'kill-buffer-hook #'deskmate-ghostel-killed t))))

(defun deskmate-ghostel-finish (buffer status &optional killed)
  (when-let* ((job (gethash buffer deskmate-ghostel-jobs)))
    (deskmate-ghostel-forget buffer job)
    (when (and (not (deskmate-ghostel-job-ignored job))
               (or (deskmate-ghostel-job-id job)
                   (and (not killed)
                        (>= (- (float-time) (deskmate-ghostel-job-start job))
                            deskmate-ghostel-minimum))))
      (let (timer)
        (setq timer
              (run-at-time
               0 nil
               (lambda ()
                 (setq deskmate-ghostel-pending (delq timer deskmate-ghostel-pending))
                 (unless (deskmate-ghostel-job-id job)
                   (deskmate-ghostel-announce job))
                 (deskmate-emit-source deskmate-ghostel-source
                               (cond ((or (null status) (eql status 130)) 'cancelled)
                                     ((eql status 0) 'finished)
                                     (t 'failed))
                               (deskmate-ghostel-job-id job)))))
        (push timer deskmate-ghostel-pending)))))

(defun deskmate-ghostel-killed ()
  (deskmate-ghostel-finish (current-buffer) nil t))

(defun deskmate-ghostel-on ()
  (setq deskmate-ghostel-source (deskmate-open-source "ghostel"))
  (add-hook 'ghostel-command-start-functions #'deskmate-ghostel-start)
  (add-hook 'ghostel-command-finish-functions #'deskmate-ghostel-finish))

(defun deskmate-ghostel-off ()
  (remove-hook 'ghostel-command-start-functions #'deskmate-ghostel-start)
  (remove-hook 'ghostel-command-finish-functions #'deskmate-ghostel-finish)
  (maphash #'deskmate-ghostel-forget deskmate-ghostel-jobs)
  (mapc #'cancel-timer deskmate-ghostel-pending)
  (setq deskmate-ghostel-pending nil)
  (deskmate-close-source deskmate-ghostel-source)
  (setq deskmate-ghostel-source nil))

(deskmate-define-plugin 'ghostel :on #'deskmate-ghostel-on :off #'deskmate-ghostel-off)

(provide 'deskmate-ghostel)
