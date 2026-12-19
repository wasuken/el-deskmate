;;; deskmate-watchdog.el --- ペットのジョブとプラグインの異常を見張る -*- lexical-binding: t; -*-

(require 'cl-lib)

(declare-function deskmate--speech-enqueue "deskmate-core")
(declare-function deskmate--jobs-halt "deskmate-jobs")
(declare-function deskmate--quarantine-job "deskmate-jobs")

(defvar deskmate--jobs-mode)
(defvar deskmate--watchdog-starting nil)
(defvar deskmate--watchdog-startup-errors nil)
(defvar deskmate--watchdog-failure-times nil)
(defvar deskmate--watchdog-job-failures (make-hash-table :test #'eq))

(defun deskmate--watchdog-problem (subject reason)
  (let ((text (format "%s: %s" subject reason)))
    (message "ペットの%s" text)
    (if deskmate--watchdog-starting
        (push text deskmate--watchdog-startup-errors)
      (deskmate--speech-enqueue 10 'error text))))

(defun deskmate--watchdog-startup-complete ()
  (when deskmate--watchdog-startup-errors
    (let ((errors (nreverse deskmate--watchdog-startup-errors)))
      (setq deskmate--watchdog-startup-errors nil)
      (deskmate--speech-enqueue 10 'error
                              (concat "起動時の問題\n" (mapconcat #'identity errors "\n"))))))

(defun deskmate--watchdog-reset ()
  (setq deskmate--watchdog-failure-times nil
        deskmate--watchdog-job-failures (make-hash-table :test #'eq)))

(defun deskmate--watchdog-halt (reason)
  (deskmate--jobs-halt 'alert reason)
  (let ((failures deskmate--watchdog-job-failures))
    (deskmate--speech-enqueue
     10 'error (format "全ジョブ停止: %s" reason)
     (lambda ()
       (and (eq deskmate--jobs-mode 'alert) (eq failures deskmate--watchdog-job-failures))))))

(defun deskmate--watchdog-backlog (count)
  (when (> count 20)
    (deskmate--watchdog-halt "待ちが20件を超えました")))

(defun deskmate--watchdog-result (name reason)
  (if (not reason)
      (when-let* ((counts (gethash name deskmate--watchdog-job-failures)))
        (setcdr counts 0))
    (let* ((now (float-time))
           (counts (or (gethash name deskmate--watchdog-job-failures)
                       (puthash name (cons 0 0) deskmate--watchdog-job-failures))))
      (cl-incf (car counts))
      (cl-incf (cdr counts))
      (setq deskmate--watchdog-failure-times
            (cons now (cl-delete-if (lambda (time) (> (- now time) 600))
                                    deskmate--watchdog-failure-times)))
      (cond
       ((>= (length deskmate--watchdog-failure-times) 10)
        (deskmate--watchdog-halt "10分間で10回失敗しました"))
       ((>= (cdr counts) 3)
        (let ((failure-table deskmate--watchdog-job-failures)
              (detail (format "3回連続で失敗: %s" reason)))
          (deskmate--quarantine-job name detail)
          (deskmate--speech-enqueue
           9 'error (format "%s を停止: %s" name detail)
           (lambda () (eq failure-table deskmate--watchdog-job-failures)))))))))

(provide 'deskmate-watchdog)
