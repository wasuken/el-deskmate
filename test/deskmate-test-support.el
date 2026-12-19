;;; deskmate-test-support.el --- ペットのテスト用公開API -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'deskmate)

(defvar deskmate-test--root
  (expand-file-name "../" (file-name-directory load-file-name)))
(defvar deskmate-test--events nil)
(defvar deskmate-test--speech nil)
(defvar deskmate-test--states nil)
(defvar deskmate-test--sources nil)
(defvar deskmate-mode nil)
(defvar deskmate-mode-hook nil)

(defun deskmate-test--mode (enabled)
  (setq deskmate-mode enabled)
  (run-hooks 'deskmate-mode-hook))

(defmacro deskmate-test--with (plugins &rest body)
  (declare (indent 1))
  `(let ((deskmate-plugins ,plugins)
         (deskmate-speech-gap 0)
         (deskmate--last-reaction (make-hash-table :test #'equal))
         (deskmate-test--events nil)
         (deskmate-test--speech nil)
         (deskmate-test--states nil)
         (deskmate-test--sources nil)
         (deskmate-mode-hook '(deskmate-sync-plugins)))
     (cl-letf (((symbol-function 'deskmate-snapshot) (lambda () '(:id "test")))
               ((symbol-function 'deskmate-register-source)
                (lambda (id) (push id deskmate-test--sources) 0))
               ((symbol-function 'deskmate-unregister-source)
                (lambda (id) (setq deskmate-test--sources
                                   (delete id deskmate-test--sources))))
               ((symbol-function 'deskmate-emit)
                (lambda (event)
                  (should (member (plist-get event :source-id) deskmate-test--sources))
                  (should (equal (plist-get event :pet-id) "test"))
                  (push event deskmate-test--events)))
               ((symbol-function 'deskmate-set-state)
                (lambda (state) (push state deskmate-test--states)))
               ((symbol-function 'deskmate-say)
                (lambda (text) (push text deskmate-test--speech))))
       (unwind-protect
           (progn (deskmate-test--mode t) ,@body)
         (deskmate-test--mode nil)))))

(defun deskmate-test--kinds ()
  (mapcar (lambda (event) (plist-get event :kind))
          (reverse deskmate-test--events)))

(defun deskmate-test--wait (predicate &optional timeout)
  (let ((deadline (+ (float-time) (or timeout 8))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

(provide 'deskmate-test-support)
