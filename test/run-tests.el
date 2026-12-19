;;; run-tests.el --- Run the deskmate ERT suite -*- lexical-binding: t; -*-

;;; Commentary:
;; Run from the repository root with emacs -Q --batch -l test/run-tests.el.

;;; Code:

(require 'ert)

(let* ((test-directory (file-name-directory load-file-name))
       (root (expand-file-name ".." test-directory))
       ;; Test the checked-out source even if compiled artifacts exist.
       (load-suffixes (cons ".el" (remove ".el" load-suffixes)))
       (load-file-rep-suffixes '("")))
  (add-to-list 'load-path root)
  (add-to-list 'load-path (expand-file-name "plugins" root))
  (add-to-list 'load-path test-directory)
  (dolist (file (directory-files test-directory t "-test\\.el\\'"))
    (load file nil 'nomessage))
  (ert-run-tests-batch-and-exit))

;;; run-tests.el ends here
