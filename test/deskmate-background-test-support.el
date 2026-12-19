;;; deskmate-background-test-support.el --- バックグラウンド処理の仮想時計 -*- lexical-binding: t; -*-

(require 'deskmate-test-support)

(defvar deskmate-bg-test--now nil)
(defvar deskmate-bg-test--timers nil)

(defun deskmate-bg-test--advance (seconds)
  (let ((target (+ deskmate-bg-test--now seconds))
        next)
    (while (progn
             (setq deskmate-bg-test--timers (cl-stable-sort deskmate-bg-test--timers #'< :key #'car)
                   next (car deskmate-bg-test--timers))
             (and next (<= (car next) target)))
      (pcase-let ((`(,time ,repeat ,function . ,args) next))
        (setq deskmate-bg-test--now time)
        (if repeat
            (setcar next (+ time repeat))
          (setq deskmate-bg-test--timers (delq next deskmate-bg-test--timers)))
        (apply function args)))
    (setq deskmate-bg-test--now target)))

(defmacro deskmate-bg-test--with-clock (&rest body)
  `(let ((deskmate-bg-test--now 1000)
         (deskmate-bg-test--timers nil)
         (real-time (symbol-function 'float-time)))
     (cl-letf (((symbol-function 'float-time)
                (lambda (&optional time)
                  (if time (funcall real-time time) deskmate-bg-test--now)))
               ((symbol-function 'run-at-time)
                (lambda (delay repeat function &rest args)
                  (let ((timer (cl-list* (+ deskmate-bg-test--now delay) repeat function args)))
                    (setq deskmate-bg-test--timers (append deskmate-bg-test--timers (list timer)))
                    timer)))
               ((symbol-function 'cancel-timer)
                (lambda (timer)
                  (setq deskmate-bg-test--timers (delq timer deskmate-bg-test--timers)))))
       ,@body)))

(defmacro deskmate-bg-test--with-definitions (&rest body)
  `(let ((deskmate--job-definitions (make-hash-table :test #'eq))
         (deskmate--job-result-functions nil))
     ,@body))

(defmacro deskmate-bg-test--with-input (&rest body)
  `(let ((idle 2) pending-input)
     (cl-letf (((symbol-function 'current-idle-time) (lambda () idle))
               ((symbol-function 'input-pending-p) (lambda (&rest _) pending-input)))
       ,@body)))

(provide 'deskmate-background-test-support)
