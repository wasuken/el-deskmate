;;; deskmate-process-test.el --- 子プロセス監視を検証する -*- lexical-binding: t; -*-

(require 'deskmate-test-support)
(require 'deskmate-process)
(require 'compile)
(require 'comint)

(defvar deskmate-test--children nil)
(define-derived-mode deskmate-test--compilation-mode compilation-mode "ペットテスト")

(defmacro deskmate-test--with-processes (&rest body)
  `(let ((deskmate-test--children nil))
     (unwind-protect (progn ,@body)
       (dolist (process deskmate-test--children)
         (when (process-live-p process) (delete-process process))))))

(defun deskmate-test--child (name seconds &optional status buffer)
  (let ((process (start-process name buffer shell-file-name shell-command-switch
                                (format "sleep %s; exit %d" seconds (or status 0)))))
    (push process deskmate-test--children)
    process))

(ert-deftest deskmate-p1-long-process-reports-success-and-failure ()
  (deskmate-test--with-processes
   (deskmate-test--with '(process)
     (deskmate-test--child "job" 4)
     (deskmate-test--wait (lambda () (memq 'started (deskmate-test--kinds))))
     (should (equal (deskmate-test--kinds) '(started)))
     (deskmate-test--wait (lambda () (memq 'finished (deskmate-test--kinds))))
     (setq deskmate-test--events nil)
     (deskmate-test--child "job" 4 7)
     (deskmate-test--wait (lambda () (memq 'failed (deskmate-test--kinds))))
     (should (equal (deskmate-test--kinds) '(started failed))))))

(ert-deftest deskmate-p2-short-process-is-silent ()
  (let ((deskmate-process-interval 4))
    (deskmate-test--with-processes
     (deskmate-test--with '(process)
       (deskmate-test--child "short" 2.7)
       (accept-process-output nil 4.2)
       (should-not deskmate-test--events)))))

(ert-deftest deskmate-p3-catches-all-twenty-between-polls ()
  (let ((deskmate-process-interval 5.5))
    (deskmate-test--with-processes
     (deskmate-test--with '(process)
       (dotimes (_ 20)
         (deskmate-test--child "staggered" 4)
         (accept-process-output nil 0.04))
       (deskmate-test--wait (lambda () (= 40 (length deskmate-test--events))))
       (let ((ids (make-hash-table :test #'equal)))
         (dolist (event deskmate-test--events)
           (push (plist-get event :kind) (gethash (plist-get event :activity-id) ids)))
         (should (= 20 (hash-table-count ids)))
         (maphash (lambda (_ kinds) (should (equal kinds '(started finished)))) ids))))))

(ert-deftest deskmate-p4-signal-only-cancels ()
  (let ((deskmate-process-min-seconds 0.1))
    (deskmate-test--with-processes
     (deskmate-test--with '(process)
       (let ((child (deskmate-test--child "signal" 2)))
         (deskmate-test--wait (lambda () deskmate-test--events))
         (signal-process child 'SIGKILL)
         (deskmate-test--wait (lambda () (memq 'cancelled (deskmate-test--kinds))))
         (should (equal (deskmate-test--kinds) '(started cancelled))))))))

(ert-deftest deskmate-p5-query-flag-excludes-except-git ()
  (let ((deskmate-process-min-seconds 0.1))
    (deskmate-test--with-processes
     (deskmate-test--with '(process)
       (dolist (name '("background" "git"))
         (set-process-query-on-exit-flag (deskmate-test--child name 0.8) nil))
       (deskmate-test--wait (lambda () (cl-every (lambda (p) (not (process-live-p p)))
                                            deskmate-test--children)))
       (accept-process-output nil 0.6)
       (should (equal (deskmate-test--kinds) '(started finished)))))))

(ert-deftest deskmate-p6-ignores-language-server-and-repl ()
  (let ((deskmate-process-min-seconds 0.1))
    (with-temp-buffer
      (comint-mode)
      (deskmate-test--with-processes
       (deskmate-test--with '(process)
         (deskmate-test--child "lsp-worker" 0.6)
         (deskmate-test--child "interactive" 0.6 0 (current-buffer))
         (accept-process-output nil 1.1)
         (should-not deskmate-test--events))))))

(ert-deftest deskmate-p7-watches-async-shell-command ()
  (let ((deskmate-process-min-seconds 0.1)
        (buffer (generate-new-buffer " *pet async*")))
    (unwind-protect
        (deskmate-test--with '(process)
          (save-window-excursion
            (async-shell-command "sleep 0.7" buffer)
            (deskmate-test--wait (lambda () (memq 'finished (deskmate-test--kinds))))
            (should (equal (deskmate-test--kinds) '(started finished)))))
      (kill-buffer buffer))))

(ert-deftest deskmate-p8-ignores-compilation-derived-modes ()
  (let ((deskmate-process-min-seconds 0.1))
    (with-temp-buffer
      (deskmate-test--compilation-mode)
      (deskmate-test--with-processes
       (deskmate-test--with '(process)
         (deskmate-test--child "compile-job" 0.6 0 (current-buffer))
         (accept-process-output nil 1.1)
         (should-not deskmate-test--events))))))

(ert-deftest deskmate-p9-ignores-already-running-processes ()
  (let ((deskmate-process-min-seconds 0.1))
    (deskmate-test--with-processes
     (deskmate-test--child "already-running" 0.6)
     (deskmate-test--with '(process)
       (accept-process-output nil 1.1)
       (should-not deskmate-test--events)))))

(ert-deftest deskmate-p10-keeps-working-until-last-process-finishes ()
  (let ((deskmate-process-min-seconds 0.1)
        (deskmate-process-interval 0.05))
    (deskmate-test--with-processes
     (deskmate-test--with '(process)
       (let ((first (deskmate-test--child "first" 0.45 1))
             (last (deskmate-test--child "last" 0.9)))
         (deskmate-test--wait (lambda () (not (process-live-p first))))
         (accept-process-output nil 0.1)
         (should (process-live-p last))
         (should (equal (deskmate-test--kinds) '(started started)))
         (deskmate-test--wait (lambda () (memq 'failed (deskmate-test--kinds))))
         (should-not (process-live-p last))
         (should (equal (deskmate-test--kinds) '(started started finished failed))))))))
