;;; deskmate-slime.el --- SLIMEのデバッガに反応する -*- lexical-binding: t; -*-

(require 'deskmate-core)

(defun deskmate-slime-debug ()
  (deskmate-react 'slime 'error "デバッガが開いた…" :cooldown 10))

(defun deskmate-slime-on ()
  (add-hook 'sldb-hook #'deskmate-slime-debug))

(defun deskmate-slime-off ()
  (remove-hook 'sldb-hook #'deskmate-slime-debug))

(deskmate-define-plugin 'slime :on #'deskmate-slime-on :off #'deskmate-slime-off)

(provide 'deskmate-slime)
