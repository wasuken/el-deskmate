;;; deskmate-flymake.el --- Flymakeのエラーが直ったら反応する -*- lexical-binding: t; -*-

(require 'deskmate-core)

(declare-function flymake-diagnostics "flymake")
(declare-function flymake-diagnostic-type "flymake")
(declare-function flymake-running-backends "flymake")
(declare-function flymake-reporting-backends "flymake")
(defvar flymake-mode)

(defvar deskmate-flymake-timer nil)
(defvar deskmate-flymake-buffer nil)
(defvar deskmate-flymake-baseline nil)
(defvar deskmate-flymake-errors (make-hash-table :test #'eq :weakness 'key))

(defun deskmate-flymake-tick ()
  (let ((buffer (window-buffer (selected-window))))
    (unless (eq deskmate-flymake-buffer buffer)
      (setq deskmate-flymake-buffer buffer
            deskmate-flymake-baseline t))
    (with-current-buffer buffer
      (if (not (bound-and-true-p flymake-mode))
          (remhash buffer deskmate-flymake-errors)
        (when (cl-subsetp (flymake-running-backends) (flymake-reporting-backends))
          (let ((since (gethash buffer deskmate-flymake-errors))
                (now (float-time)))
            (if (cl-some (lambda (diagnostic)
                           (let ((type (flymake-diagnostic-type diagnostic)))
                             (or (eq type :error)
                                 (eq (get type 'flymake-category) 'flymake-error))))
                         (flymake-diagnostics))
                (unless since (puthash buffer now deskmate-flymake-errors))
              (when (and since (not deskmate-flymake-baseline) (>= (- now since) 10))
                (deskmate-react 'flymake 'happy "直った！"))
              (remhash buffer deskmate-flymake-errors)))
          (setq deskmate-flymake-baseline nil))))))

(defun deskmate-flymake-on ()
  (setq deskmate-flymake-timer (run-at-time 0.5 0.5 #'deskmate-flymake-tick)))

(defun deskmate-flymake-off ()
  (when deskmate-flymake-timer
    (cancel-timer deskmate-flymake-timer))
  (setq deskmate-flymake-timer nil
        deskmate-flymake-buffer nil
        deskmate-flymake-baseline nil)
  (clrhash deskmate-flymake-errors))

(deskmate-define-plugin 'flymake :on #'deskmate-flymake-on :off #'deskmate-flymake-off)

(provide 'deskmate-flymake)
