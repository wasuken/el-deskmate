;;; deskmate.el --- An animated companion for Emacs -*- lexical-binding: t; -*-

;; Portions derived from elpet (MIT), https://github.com/vritser/elpet

;; Author: wasuken
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; URL: https://github.com/wasuken/el-deskmate
;; Keywords: games, multimedia

;;; Commentary:

;; Display an animated companion with configurable character assets, status
;; reactions, speech bubbles and optional activity and job plugins.
;; See README.md for installation and configuration.

;;; Code:

(add-to-list 'load-path
             (expand-file-name "plugins" (file-name-directory (or load-file-name buffer-file-name))))
(require 'deskmate-custom)
(require 'deskmate-core)
(require 'deskmate-view)

(autoload 'deskmate-install-pack "deskmate-pack" nil t)
(autoload 'deskmate-top "deskmate-top" nil t)
(autoload 'deskmate-desk "deskmate-desk" nil t)
;;;###autoload
(define-minor-mode deskmate-mode
  "Toggle the animated Emacs companion.
The pet belongs to the frame selected when enabled.  No DSH server,
Electron or network connection is required."
  :global t :group 'deskmate
  (let ((enable deskmate-mode))
    (if deskmate--default-instance
        (progn
          (deskmate--with-default (deskmate--save-preferences))
          (deskmate-destroy deskmate--default-instance))
      (deskmate--cleanup))
    (setq deskmate-mode enable)
    (when enable
      (condition-case err
          (progn
            (setq deskmate--default-instance (deskmate-create))
            (setf (deskmate-instance-view deskmate--default-instance) (deskmate--make-view))
            (deskmate--with-default (save-selected-window (deskmate--start))))
        (error
         (setq deskmate--last-display-error (error-message-string err))
         (deskmate-destroy deskmate--default-instance)
         (setq deskmate-mode nil)
         (signal (car err) (cdr err)))))))


(defun deskmate-sync-plugins ()
  "Load and synchronize selected plugins with the companion mode."
  (when (and (bound-and-true-p deskmate-mode) (not deskmate--running))
    (let ((deskmate--watchdog-starting t))
      (dolist (name (delete-dups (copy-sequence deskmate-plugins)))
        (unless (gethash name deskmate--plugins)
          (condition-case err
              (let ((feature (format "deskmate-%s" name)))
                (require (intern feature))
                (unless (gethash name deskmate--plugins)
                  (error "登録されていません")))
            (error
             (remhash name deskmate--plugins)
             (deskmate--watchdog-problem (format "プラグイン %s" name)
                                       (error-message-string err))))))))
  (deskmate--sync))

(add-hook 'deskmate-mode-hook #'deskmate-sync-plugins)

(provide 'deskmate)
;;; deskmate.el ends here
