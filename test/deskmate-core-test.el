;;; deskmate-core-test.el --- ペットの起動と反応を検証する -*- lexical-binding: t; -*-

(require 'deskmate-test-support)
(require 'deskmate-core)
(require 'deskmate-process)
(require 'deskmate-ghostel)
(require 'deskmate-slime)
(require 'deskmate-flymake)
(require 'deskmate-git)
(require 'deskmate-idle)

(ert-deftest deskmate-c1-loading-the-package-starts-no-plugins ()
  (with-temp-buffer
    (let ((exit-code
           (call-process
            (expand-file-name invocation-name invocation-directory)
            nil (current-buffer) nil "-Q" "--batch"
            "-L" deskmate-test--root
            "--eval" "(setq load-file-rep-suffixes (list \"\"))"
            "--eval" "(setq load-suffixes (cons \".el\" (remove \".el\" load-suffixes)))"
            "--eval"
            "(progn
               (require 'deskmate-core)
               (when (featurep 'deskmate-view) (error \"Core loaded the display\"))
               (require 'deskmate)
               (when (or deskmate-mode deskmate-plugins deskmate-jobs
                         deskmate--running deskmate--active
                         (deskmate-default-instance))
                 (error \"Loading the package started the companion\")))")))
      (should (equal (list exit-code (buffer-string)) '(0 ""))))))

(ert-deftest deskmate-c2-plugin-follows-mode-once ()
  (let ((deskmate--plugins (make-hash-table :test #'eq))
        calls)
    (deskmate-define-plugin 'test :on (lambda () (push 'on calls))
                          :off (lambda () (push 'off calls)))
    (deskmate-test--with '(test test)
      (deskmate-test--mode t)
      (deskmate-test--mode nil)
      (deskmate-test--mode nil)
      (should (equal (reverse calls) '(on off))))))

(defun deskmate-test--resources ()
  ;; Emacs 31 may create its own undo timer during lazy library loading.
  (list (cl-remove-if (lambda (timer)
                        (eq (timer--function timer) 'undo-auto--boundary-timer))
                      timer-list)
        (copy-sequence timer-idle-list)
        (mapcar (lambda (hook) (and (boundp hook) (copy-sequence (symbol-value hook))))
                '(pre-command-hook post-command-hook kill-buffer-hook
                  ghostel-command-start-functions ghostel-command-finish-functions
                  sldb-hook git-commit-post-finish-hook magit-post-commit-hook))
        (mapcar #'symbol-function
                '(make-process start-process start-file-process
                  process-sentinel set-process-sentinel))))

(ert-deftest deskmate-c3-unlisted-plugin-does-not-install-resources ()
  (let ((resources (deskmate-test--resources)))
    (deskmate-test--with nil
      (should (equal resources (deskmate-test--resources)))
      (should-not deskmate-test--sources))))

(ert-deftest deskmate-c4-off-removes-hooks-advice-and-timers ()
  (with-temp-buffer
    (let ((resources (deskmate-test--resources))
          (sentinel (lambda (&rest _)))
          child)
      (unwind-protect
          (deskmate-test--with '(process ghostel slime flymake git idle)
            (should (equal deskmate-test--sources '("ghostel" "process")))
            (run-hook-with-args 'ghostel-command-start-functions (current-buffer))
            (setq child (start-process "pet cleanup" nil "sleep" "2"))
            (set-process-sentinel child sentinel)
            (deskmate-react 'test 'happy "待機")
            (should-not (equal resources (deskmate-test--resources)))
            (deskmate-test--mode nil)
            (should (equal resources (deskmate-test--resources)))
            (should (eq (process-sentinel child) sentinel))
            (should-not deskmate-test--sources))
        (when (and child (process-live-p child))
          (delete-process child))))))

(ert-deftest deskmate-c5-failed-plugin-does-not-stop-others ()
  (let ((deskmate--plugins (copy-hash-table deskmate--plugins))
        cleaned)
    (deskmate-define-plugin 'broken :on (lambda () (error "故障"))
                          :off (lambda () (setq cleaned t)))
    (deskmate-test--with '(broken process)
      (should cleaned)
      (should (equal deskmate-test--sources '("process"))))))

(ert-deftest deskmate-c6-cooldown-is-per-key-and-can-be-disabled ()
  (let ((now 1000))
    (cl-letf (((symbol-function 'float-time)
               (lambda (&optional time) (if time (float time) now)))
              ((symbol-function 'current-idle-time) (lambda () 2)))
      (deskmate-test--with nil
        (deskmate-react 'a 'happy "初回")
        (deskmate--flush-reactions)
        (setq now 1299)
        (deskmate-test--mode nil)
        (deskmate-test--mode t)
        (deskmate-react 'a 'happy "まだ")
        (deskmate-react 'b 'happy "別件")
        (deskmate--flush-reactions)
        (setq now 1300)
        (deskmate-react 'a 'happy "再開")
        (deskmate-react 'a 'happy "制限なし" :cooldown 0)
        (deskmate--flush-reactions)
        (should (equal (reverse deskmate-test--speech) '("初回" "別件" "再開" "制限なし")))))))

(ert-deftest deskmate-c7-waits-for-input-and-drops-expired-reactions ()
  (let ((now 1000) (idle 0) pending)
    (cl-letf (((symbol-function 'float-time)
               (lambda (&optional time) (if time (float time) now)))
              ((symbol-function 'current-idle-time) (lambda () idle))
              ((symbol-function 'input-pending-p) (lambda (&rest _) pending)))
      (deskmate-test--with nil
        (deskmate-react 'old 'happy "期限切れ")
        (deskmate--flush-reactions)
        (setq now 1060 idle 1.49)
        (deskmate-react 'new 'happy "表示")
        (deskmate--flush-reactions)
        (should-not deskmate-test--speech)
        (setq idle 1.5 pending t)
        (deskmate--flush-reactions)
        (should-not deskmate-test--speech)
        (setq pending nil)
        (deskmate--flush-reactions)
        (should (equal deskmate-test--speech '("表示")))))))

(ert-deftest deskmate-c8-reenable-does-not-double-reactions ()
  (cl-letf (((symbol-function 'current-idle-time) (lambda () (seconds-to-time 2))))
    (deskmate-test--with '(slime)
      (run-hooks 'sldb-hook)
      (deskmate-test--mode nil)
      (deskmate-test--mode t)
      (run-hooks 'sldb-hook)
      (deskmate-test--wait (lambda () deskmate-test--speech))
      (accept-process-output nil 0.25)
      (should (equal deskmate-test--speech '("デバッガが開いた…")))
      (should (equal deskmate-test--states '(error))))))
