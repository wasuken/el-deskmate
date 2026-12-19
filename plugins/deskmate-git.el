;;; deskmate-git.el --- Magitのコミットに反応する -*- lexical-binding: t; -*-

(require 'deskmate-core)

(declare-function magit-gitdir "magit-git")
(declare-function magit-rev-parse "magit-git")

(defvar deskmate-git-last-head (make-hash-table :test #'equal))

(defun deskmate-git-committed ()
  ;; メッセージ確定と再描画の通知が重なっても、同じ作業ツリーのHEADは一度だけ扱う。
  (when-let* (((fboundp 'magit-gitdir))
              ((fboundp 'magit-rev-parse))
              (repo (magit-gitdir))
              (head (magit-rev-parse "HEAD"))
              ((not (equal head (gethash repo deskmate-git-last-head)))))
    (puthash repo head deskmate-git-last-head)
    (deskmate-react 'git 'happy "えらい" :cooldown 0)))

(defun deskmate-git-on ()
  (add-hook 'git-commit-post-finish-hook #'deskmate-git-committed)
  (add-hook 'magit-post-commit-hook #'deskmate-git-committed))

(defun deskmate-git-off ()
  (remove-hook 'git-commit-post-finish-hook #'deskmate-git-committed)
  (remove-hook 'magit-post-commit-hook #'deskmate-git-committed)
  (clrhash deskmate-git-last-head))

(deskmate-define-plugin 'git :on #'deskmate-git-on :off #'deskmate-git-off)

(provide 'deskmate-git)
