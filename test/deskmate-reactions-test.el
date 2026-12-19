;;; deskmate-reactions-test.el --- 短い反応のプラグインを検証する -*- lexical-binding: t; -*-

(require 'deskmate-test-support)
(require 'deskmate-slime)
(require 'deskmate-flymake)
(require 'deskmate-git)
(require 'deskmate-idle)
(require 'flymake)

(defvar sldb-hook nil)
(defvar git-commit-post-finish-hook nil)
(defvar magit-post-commit-hook nil)
(defvar deskmate-test--now nil)
(defvar-local deskmate-test--flymake-reports nil)

(defmacro deskmate-test--with-clock (&rest body)
  `(let ((deskmate-test--now 1000)
         (real-time (symbol-function 'float-time)))
     (cl-letf (((symbol-function 'float-time)
                (lambda (&optional time)
                  (if time (funcall real-time time) deskmate-test--now)))
               ((symbol-function 'current-idle-time) (lambda () (seconds-to-time 2))))
       ,@body)))

(defun deskmate-test--drain ()
  (accept-process-output nil 0.25))

(ert-deftest deskmate-s1-slime-debugger-reacts-with-error ()
  (deskmate-test--with-clock
   (deskmate-test--with '(slime)
     (run-hooks 'sldb-hook)
     (deskmate-test--wait (lambda () deskmate-test--speech))
     (should (equal deskmate-test--states '(error))))))

(ert-deftest deskmate-s2-nested-debugger-is-suppressed-for-ten-seconds ()
  (deskmate-test--with-clock
   (deskmate-test--with '(slime)
     (run-hooks 'sldb-hook)
     (deskmate-test--drain)
     (setq deskmate-test--now 1009)
     (run-hooks 'sldb-hook)
     (deskmate-test--drain)
     (should (equal deskmate-test--states '(error)))
     (setq deskmate-test--now 1010)
     (run-hooks 'sldb-hook)
     (deskmate-test--drain)
     (should (equal deskmate-test--states '(error error))))))

(defun deskmate-test--flymake-first (report &rest _)
  (setf (alist-get 'first deskmate-test--flymake-reports) report))

(defun deskmate-test--flymake-second (report &rest _)
  (setf (alist-get 'second deskmate-test--flymake-reports) report))

(defun deskmate-test--flymake-setup (buffer)
  (switch-to-buffer buffer)
  (insert "診断対象\n")
  (setq-local flymake-diagnostic-functions
              '(deskmate-test--flymake-first deskmate-test--flymake-second))
  (let ((flymake-start-on-flymake-mode nil))
    (flymake-mode 1))
  (flymake-start nil t))

(defun deskmate-test--flymake-report (backend type)
  (funcall (alist-get backend deskmate-test--flymake-reports)
           (when type
             (list (flymake-make-diagnostic (current-buffer) 1 2 type "テスト診断")))))

(defmacro deskmate-test--with-flymake (&rest body)
  `(let ((buffer (generate-new-buffer " *pet diagnostics*")))
     (unwind-protect
         (save-window-excursion
           (deskmate-test--with-clock
            (deskmate-test--with '(flymake)
              (deskmate-test--flymake-setup buffer)
              ,@body)))
       (kill-buffer buffer))))

(defun deskmate-test--flymake-round (first &optional second)
  (flymake-start nil t)
  (deskmate-test--flymake-report 'first first)
  (deskmate-test--flymake-report 'second second)
  (deskmate-flymake-tick)
  (deskmate-test--drain))

(ert-deftest deskmate-f1-celebrates-when-selected-buffer-is-fixed ()
  (cl-letf (((symbol-function 'deskmate-test--drain) #'deskmate--flush-reactions))
    (deskmate-test--with-flymake
     (deskmate-test--flymake-round :error :error)
     (setq deskmate-test--now 1010)
     (deskmate-test--flymake-round nil :error)
     (should-not deskmate-test--speech)
     (deskmate-test--flymake-round nil :warning)
     (should (equal deskmate-test--speech '("直った！")))
     (should (equal deskmate-test--states '(happy))))))

(ert-deftest deskmate-f2-ignores-errors-that-last-less-than-ten-seconds ()
  (deskmate-test--with-flymake
   (deskmate-test--flymake-round :error)
   (setq deskmate-test--now 1009.9)
   (deskmate-test--flymake-round nil)
   (should-not deskmate-test--speech)))

(ert-deftest deskmate-f3-warning-changes-are-silent ()
  (deskmate-test--with-flymake
   (deskmate-test--flymake-round :warning)
   (setq deskmate-test--now 1020)
   (deskmate-test--flymake-round nil)
   (should-not deskmate-test--speech)))

(ert-deftest deskmate-f4-changing-buffers-is-silent ()
  (let ((other (generate-new-buffer " *pet other diagnostics*")))
    (unwind-protect
        (deskmate-test--with-flymake
         (deskmate-test--flymake-round :error)
         (setq deskmate-test--now 1020)
         (deskmate-test--flymake-setup other)
         (deskmate-test--flymake-round nil)
         (with-current-buffer buffer
           (flymake-start nil t)
           (deskmate-test--flymake-report 'first nil)
           (deskmate-test--flymake-report 'second nil))
         (switch-to-buffer buffer)
         (deskmate-flymake-tick)
         (deskmate-test--drain)
         (should-not deskmate-test--speech))
      (kill-buffer other))))

(ert-deftest deskmate-f5-waits-for-all-backend-reports ()
  (cl-letf (((symbol-function 'deskmate-test--drain) #'deskmate--flush-reactions))
    (deskmate-test--with-flymake
     (deskmate-test--flymake-round :error)
     (setq deskmate-test--now 1020)
     (flymake-start nil t)
     (deskmate-test--flymake-report 'first nil)
     (deskmate-flymake-tick)
     (deskmate-test--drain)
     (should-not deskmate-test--speech)
     (deskmate-test--flymake-report 'second nil)
     (deskmate-flymake-tick)
     (deskmate-test--drain)
     (should (equal deskmate-test--speech '("直った！"))))))

(ert-deftest deskmate-f6-new-errors-are-silent ()
  (deskmate-test--with-flymake
   (deskmate-test--flymake-round nil)
   (setq deskmate-test--now 1020)
   (deskmate-test--flymake-round :error)
   (should-not deskmate-test--speech)))

(defmacro deskmate-test--with-git (&rest body)
  `(let ((head "111"))
     (cl-letf (((symbol-function 'magit-gitdir) (lambda () "/test/.git/"))
               ((symbol-function 'magit-rev-parse)
                (lambda (ref) (should (equal ref "HEAD")) head)))
       (deskmate-test--with-clock (deskmate-test--with '(git) ,@body)))))

(ert-deftest deskmate-t1-celebrates-both-magit-commit-paths ()
  (deskmate-test--with-git
   (run-hooks 'git-commit-post-finish-hook)
   (setq head "222")
   (run-hooks 'magit-post-commit-hook)
   (deskmate-test--drain)
   (should (equal deskmate-test--speech '("えらい" "えらい")))
   (should (equal deskmate-test--states '(happy happy)))))

(ert-deftest deskmate-t2-repeated-commit-notifications-react-once ()
  (deskmate-test--with-git
   (run-hooks 'git-commit-post-finish-hook)
   (run-hooks 'magit-post-commit-hook)
   (deskmate-test--drain)
   (run-hooks 'magit-post-commit-hook)
   (deskmate-test--drain)
   (should (equal deskmate-test--speech '("えらい")))))

(defmacro deskmate-test--with-idle (&rest body)
  `(let (idle-delay idle-callback)
     ;; バッチには入力待ちがないので、待機時間に達したタイマー通知を再現する。
     (cl-letf (((symbol-function 'run-with-idle-timer)
                (lambda (seconds _repeat callback &rest _)
                  (setq idle-delay seconds idle-callback callback)
                  (timer-create))))
       (deskmate-test--with-clock (deskmate-test--with '(idle) ,@body)))))

(defun deskmate-test--resume (seconds delay callback)
  (when (>= seconds delay)
    (funcall callback))
  (run-hooks 'pre-command-hook)
  (deskmate-test--drain))

(ert-deftest deskmate-i1-greets-after-ten-idle-minutes ()
  (deskmate-test--with-idle
   (deskmate-test--resume 600 idle-delay idle-callback)
   (run-hooks 'pre-command-hook)
   (deskmate-test--drain)
   (should (equal deskmate-test--speech '("おかえり")))))

(ert-deftest deskmate-i2-does-not-greet-before-ten-minutes ()
  (deskmate-test--with-idle
   (deskmate-test--resume 599.9 idle-delay idle-callback)
   (should-not deskmate-test--speech)))
