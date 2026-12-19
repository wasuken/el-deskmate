;;; deskmate-queue.el --- ペットの仕事を一つずつ実行する -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'warnings)

(defvar deskmate--priority-warnings (make-hash-table :test #'equal))

(defun deskmate--priority (kind name priority)
  (unless (integerp priority)
    (error "ペットの優先度は整数で指定してください: %S" priority))
  (let ((adjusted (max 0 (min 9 priority)))
        (key (cons kind name)))
    (unless (or (= priority adjusted) (gethash key deskmate--priority-warnings))
      (puthash key t deskmate--priority-warnings)
      (display-warning 'deskmate
                       (format "%s %s の優先度を %d から %d に変更しました"
                               kind name priority adjusted)))
    adjusted))

(cl-defstruct (deskmate--entry (:constructor deskmate--make-entry))
  name priority queued run)

(cl-defstruct (deskmate--queue (:constructor deskmate--make-queue))
  waiting current dispatch idle-timer
  (skipped (make-hash-table :test #'eq)))

(defun deskmate--queue-run-next (queue)
  (setf (deskmate--queue-dispatch queue) nil)
  (unless (deskmate--queue-current queue)
    (when-let* ((entry (pop (deskmate--queue-waiting queue))))
      (setf (deskmate--queue-current queue) entry)
      (funcall (deskmate--entry-run entry) entry))))

(defun deskmate--queue-wake (queue)
  (when (and (deskmate--queue-waiting queue)
             (not (or (deskmate--queue-current queue)
                      (deskmate--queue-dispatch queue))))
    (setf (deskmate--queue-dispatch queue)
          (run-at-time 0 nil #'deskmate--queue-run-next queue))))

(defun deskmate--queue-add (queue name priority run)
  (if (or (eq name (and (deskmate--queue-current queue)
                       (deskmate--entry-name (deskmate--queue-current queue))))
          (cl-find name (deskmate--queue-waiting queue) :key #'deskmate--entry-name))
      (cl-incf (gethash name (deskmate--queue-skipped queue) 0))
    (let ((entry (deskmate--make-entry :name name :priority priority
                                     :queued (float-time) :run run)))
      (setf (deskmate--queue-waiting queue)
            (cl-stable-sort (append (deskmate--queue-waiting queue) (list entry))
                            #'> :key #'deskmate--entry-priority))
      (deskmate--queue-wake queue)
      entry)))

(defun deskmate--queue-finish (queue entry)
  (when (eq entry (deskmate--queue-current queue))
    (setf (deskmate--queue-current queue) nil)
    (deskmate--queue-wake queue)))

(defun deskmate--queue-start-idle (queue run)
  (unless (deskmate--queue-idle-timer queue)
    (setf (deskmate--queue-idle-timer queue)
          (run-at-time 60 60 #'deskmate--queue-add queue 'idle 0 run))))

(defun deskmate--queue-clear (queue)
  (dolist (timer (list (deskmate--queue-dispatch queue) (deskmate--queue-idle-timer queue)))
    (when timer (cancel-timer timer)))
  (setf (deskmate--queue-waiting queue) nil
        (deskmate--queue-current queue) nil
        (deskmate--queue-dispatch queue) nil
        (deskmate--queue-idle-timer queue) nil))

(provide 'deskmate-queue)
