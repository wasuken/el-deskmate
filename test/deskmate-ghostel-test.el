;;; deskmate-ghostel-test.el --- Ghostelの作業通知を検証する -*- lexical-binding: t; -*-

(require 'deskmate-test-support)
(require 'deskmate-ghostel)

(defvar-local deskmate-test--foreground nil)
(defvar ghostel-command-start-functions nil)
(defvar ghostel-command-finish-functions nil)

(defmacro deskmate-test--with-ghostel (&rest body)
  `(cl-letf (((symbol-function 'ghostel-foreground-pid)
              (lambda () deskmate-test--foreground))
             ((symbol-function 'process-attributes)
              (lambda (command) (list (cons 'comm command)))))
     (deskmate-test--with '(ghostel) ,@body)))

(defun deskmate-test--ghostel-start (buffer command)
  (with-current-buffer buffer
    (setq deskmate-test--foreground command)
    (run-hook-with-args 'ghostel-command-start-functions buffer)))

(defun deskmate-test--ghostel-finish (buffer status)
  (with-current-buffer buffer
    (run-hook-with-args 'ghostel-command-finish-functions buffer status)))

(ert-deftest deskmate-g1-long-command-reports-success-and-failure ()
  (with-temp-buffer
    (let ((buffer (current-buffer)))
      (deskmate-test--with-ghostel
       (dolist (status '(0 3))
         (setq deskmate-test--events nil)
         (deskmate-test--ghostel-start buffer "sleep")
         (deskmate-test--wait (lambda () deskmate-test--events))
         (should (equal (deskmate-test--kinds) '(started)))
         (deskmate-test--ghostel-finish buffer status)
         (deskmate-test--wait (lambda () (= (length deskmate-test--events) 2)))
         (should (equal (deskmate-test--kinds)
                        (list 'started (if (= status 0) 'finished 'failed)))))))))

(ert-deftest deskmate-g2-short-command-is-silent ()
  (let ((deskmate-ghostel-minimum 0.1))
    (with-temp-buffer
      (deskmate-test--with-ghostel
       (deskmate-test--ghostel-start (current-buffer) "sleep")
       (deskmate-test--ghostel-finish (current-buffer) 0)
       (accept-process-output nil 0.2)
       (should-not deskmate-test--events)))))

(ert-deftest deskmate-g3-interrupted-or-missing-status-only-cancels ()
  (let ((deskmate-ghostel-minimum 0.1))
    (with-temp-buffer
      (let ((buffer (current-buffer)))
        (deskmate-test--with-ghostel
         (dolist (status '(130 nil))
           (setq deskmate-test--events nil)
           (deskmate-test--ghostel-start buffer "sleep")
           (deskmate-test--wait (lambda () deskmate-test--events))
           (deskmate-test--ghostel-finish buffer status)
           (deskmate-test--wait (lambda () (= (length deskmate-test--events) 2)))
           (should (equal (deskmate-test--kinds) '(started cancelled)))))))))

(ert-deftest deskmate-g4-finish-without-start-is-silent ()
  (with-temp-buffer
    (deskmate-test--with-ghostel
     (deskmate-test--ghostel-finish (current-buffer) 0)
     (accept-process-output nil 0.05)
     (should-not deskmate-test--events))))

(ert-deftest deskmate-g5-ignores-excluded-foreground-commands ()
  (let ((deskmate-ghostel-minimum 0.1)
        (buffers (mapcar #'generate-new-buffer
                         '("vim" "nvim" "less" "man" "ssh" "tmux" "htop" "top" "codex" "claude"))))
    (unwind-protect
        (deskmate-test--with-ghostel
         (dolist (buffer buffers)
           (deskmate-test--ghostel-start buffer "bash")
           (with-current-buffer buffer
             (setq deskmate-test--foreground (buffer-name))))
         (accept-process-output nil 0.2)
         (dolist (buffer buffers)
           (deskmate-test--ghostel-finish buffer 0))
         (accept-process-output nil 0.05)
         (should-not deskmate-test--events))
      (mapc #'kill-buffer buffers))))

(ert-deftest deskmate-g6-keeps-concurrent-buffers-separate ()
  (let ((deskmate-ghostel-minimum 0.1)
        (a (generate-new-buffer " *pet a*"))
        (b (generate-new-buffer " *pet b*")))
    (unwind-protect
        (deskmate-test--with-ghostel
         (deskmate-test--ghostel-start a "sleep")
         (deskmate-test--wait (lambda () deskmate-test--events))
         (let ((id-a (plist-get (car deskmate-test--events) :activity-id)))
           (deskmate-test--ghostel-start b "sleep")
           (deskmate-test--wait (lambda () (= (length deskmate-test--events) 2)))
           (let ((id-b (plist-get (car deskmate-test--events) :activity-id)))
             (should-not (equal id-a id-b))
             (deskmate-test--ghostel-finish b 0)
             (deskmate-test--wait (lambda () (= (length deskmate-test--events) 3)))
             (should (equal id-b (plist-get (car deskmate-test--events) :activity-id)))
             (deskmate-test--ghostel-finish a 1)
             (deskmate-test--wait (lambda () (= (length deskmate-test--events) 4)))
             (should (equal id-a (plist-get (car deskmate-test--events) :activity-id)))
             (should (equal (deskmate-test--kinds) '(started started finished failed))))))
      (kill-buffer a)
      (kill-buffer b))))

(ert-deftest deskmate-g7-killing-buffer-cancels-work ()
  (let ((deskmate-ghostel-minimum 0.1)
        (buffer (generate-new-buffer " *pet killed*")))
    (unwind-protect
        (deskmate-test--with-ghostel
         (deskmate-test--ghostel-start buffer "sleep")
         (deskmate-test--wait (lambda () deskmate-test--events))
         (kill-buffer buffer)
         (deskmate-test--wait (lambda () (= (length deskmate-test--events) 2)))
         (should (equal (deskmate-test--kinds) '(started cancelled)))
         (should (equal (plist-get (car deskmate-test--events) :activity-id)
                        (plist-get (cadr deskmate-test--events) :activity-id))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))
