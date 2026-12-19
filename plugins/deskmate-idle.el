;;; deskmate-idle.el --- 久しぶりの入力に反応する -*- lexical-binding: t; -*-

(require 'deskmate-core)

(defvar deskmate-idle-timer nil)
(defvar deskmate-idle-away nil)

(defun deskmate-idle-mark-away ()
  (setq deskmate-idle-away t))

(defun deskmate-idle-return ()
  (when deskmate-idle-away
    (setq deskmate-idle-away nil)
    (deskmate-react 'idle 'happy "おかえり")))

(defun deskmate-idle-on ()
  (setq deskmate-idle-timer (run-with-idle-timer 600 t #'deskmate-idle-mark-away))
  (add-hook 'pre-command-hook #'deskmate-idle-return))

(defun deskmate-idle-off ()
  (remove-hook 'pre-command-hook #'deskmate-idle-return)
  (when deskmate-idle-timer
    (cancel-timer deskmate-idle-timer))
  (setq deskmate-idle-timer nil
        deskmate-idle-away nil))

(deskmate-define-plugin 'idle :on #'deskmate-idle-on :off #'deskmate-idle-off)

(provide 'deskmate-idle)
