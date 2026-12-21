;;; deskmate-watchdog-test.el --- 異常検知と停止・再開を検証する -*- lexical-binding: t; -*-

(require 'deskmate-background-test-support)
(require 'deskmate-jobs)
(require 'deskmate-process)
(require 'deskmate-ghostel)
(require 'deskmate-slime)
(require 'deskmate-flymake)
(require 'deskmate-git)
(require 'deskmate-idle)

(defvar deskmate-jobs nil)
(defvar deskmate-rules nil)

(ert-deftest deskmate-w1-startup-failures-are-batched-and-other-jobs-run ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-bg-test--with-definitions
     (let* ((dir (make-temp-file "pet-watchdog-test-" t))
            (deskmate-job-directory (expand-file-name "jobs/" dir))
            (deskmate--bundled-jobs-directory (expand-file-name "bundled/" dir))
            (load-path (cons dir load-path))
            (deskmate-jobs '(broken-job good))
            (deskmate-rules '((bad-rule (good n >= 1) notify :priority 2))))
       (unwind-protect
           (progn
             (with-temp-file (expand-file-name "deskmate-broken-plugin.el" dir)
               (insert ";;; -*- lexical-binding: t; -*-\n(error \"プラグイン故障\")\n"))
             (make-directory deskmate-job-directory t)
             (with-temp-file (expand-file-name "deskmate-job-broken-job.el" deskmate-job-directory)
               (insert ";;; -*- lexical-binding: t; -*-\n(error \"ジョブ故障\")\n"))
             (deskmate-define-job 'good :every 1 :delay 0
                                :run (lambda (done) (funcall done '((n . 1)))))
             (deskmate-test--with nil
               (deskmate-test--mode nil)
               (setq deskmate-mode-hook '(deskmate-sync-plugins)
                     deskmate-plugins '(broken-plugin jobs))
               (deskmate-test--mode t)
               (deskmate-bg-test--advance 10)
               (should (equal (plist-get (deskmate-status) :values) '((good (n . 1)))))
               (should (= 1 (length deskmate-test--speech)))
               (dolist (item '("broken-plugin" "broken-job" "bad-rule"))
                 (should (string-search item (car deskmate-test--speech))))
               (should (= 10 (nth 1 (car deskmate--speech-history))))
               (deskmate-test--mode t)
               (deskmate-bg-test--advance 1)
               (should (= 1 (length deskmate-test--speech)))))
         (delete-directory dir t)))))))

(ert-deftest deskmate-w2-ten-failures-across-jobs-halt-everything ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-bg-test--with-definitions
     (let ((deskmate-jobs '(a b c d e))
           (failures 0))
       (dolist (name deskmate-jobs)
         (deskmate-define-job name :every 10 :delay 0
                            :run (lambda (done) (cl-incf failures) (funcall done nil "故障"))))
       (deskmate-test--with '(jobs)
         (deskmate-bg-test--advance 9)
         (should (eq (plist-get (deskmate-status) :mode) 'ok))
         (deskmate-bg-test--advance 1)
         (should (eq (plist-get (deskmate-status) :mode) 'alert))
         (deskmate-bg-test--advance 800)
         (should (= failures 10))
         (should (= 1 (length deskmate-test--speech)))
         (should (= 10 (nth 1 (car deskmate--speech-history))))))))))

(ert-deftest deskmate-w2-failures-older-than-ten-minutes-do-not-count ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(a b c d e f g h i))
          (failures 0))
      (dolist (name deskmate-jobs)
        (deskmate-define-job name :every 601 :delay 0
                           :run (lambda (done) (cl-incf failures) (funcall done nil "故障"))))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 601)
        (should (= failures 18))
        (should (eq (plist-get (deskmate-status) :mode) 'ok)))))))

(ert-deftest deskmate-w3-twenty-one-waiting-jobs-keep-in-flight-process-running ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-bg-test--with-definitions
     (let ((deskmate-jobs '(running)) child buffer late (completed 0))
       (deskmate-define-job 'running :every 100 :delay 0
                          :run (lambda (done)
                                 (setq late done
                                       child (deskmate-job-process '("sleep" "60") #'ignore)
                                       buffer (process-buffer child))))
       (dotimes (i 21)
         (let ((name (intern (format "fake-%d" i))))
           (push name deskmate-jobs)
           (deskmate-define-job name :every 100 :delay (if (= i 20) 2 1)
                              :run (lambda (done)
                                     (should-not (process-live-p child))
                                     (cl-incf completed)
                                     (funcall done nil)))))
       (deskmate-test--with '(jobs)
         (deskmate-bg-test--advance 1)
         (should (= 20 (plist-get (deskmate-status) :waiting)))
         (should (process-live-p child))
         (deskmate-bg-test--advance 1)
         (deskmate--flush-reactions)
         (should (process-live-p child))
         (should (buffer-live-p buffer))
         (should (equal (deskmate-status) '(:mode ok :waiting 21 :alerts nil :values nil)))
         (should (= 0 completed))
         (funcall late '((n . 1)))
         (should-not (process-live-p child))
         (should-not (buffer-live-p buffer))
         (deskmate-bg-test--advance 0)
         (should (= 21 completed))
         (should (eq (plist-get (deskmate-status) :mode) 'ok))
         (should (= 0 (plist-get (deskmate-status) :waiting)))
         (should (equal (alist-get 'running (plist-get (deskmate-status) :values))
                        '((n . 1))))
         (should deskmate-bg-test--timers)
         (should-not deskmate--speech-history)))))))

(ert-deftest deskmate-w4-only-consecutively-failing-job-is-quarantined ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-bg-test--with-definitions
     (let ((deskmate-jobs '(broken good))
           (bad-runs 0) (good-runs 0))
       (deskmate-define-job 'broken :every 1 :delay 0
                          :run (lambda (done)
                                 (if (= 2 (cl-incf bad-runs))
                                     (funcall done '((n . 1)))
                                   (funcall done nil "故障"))))
       (deskmate-define-job 'good :every 1 :delay 0
                          :run (lambda (done) (cl-incf good-runs) (funcall done nil)))
       (deskmate-test--with '(jobs)
         (deskmate-bg-test--advance 3)
         (should (= bad-runs 4))
         (should-not deskmate-test--speech)
         (deskmate-bg-test--advance 7)
         (should (= bad-runs 5))
         (should (= good-runs 11))
         (should (eq (plist-get (deskmate-status) :mode) 'ok))
         (should (= 1 (length deskmate-test--speech)))
         (should (= 9 (nth 1 (car deskmate--speech-history))))))))))

(ert-deftest deskmate-w5-manual-stop-and-restart-reset-failure-counts ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(broken))
          (runs 0))
      (deskmate-define-job 'broken :every 1 :delay 0
                         :run (lambda (done) (cl-incf runs) (funcall done nil "故障")))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 1)
        (call-interactively #'deskmate-stop-jobs)
        (deskmate-bg-test--advance 20)
        (should (= runs 2))
        (call-interactively #'deskmate-start-jobs)
        (should-not (gethash 'broken deskmate--watchdog-job-failures))
        (should-not deskmate--watchdog-failure-times)
        (deskmate-bg-test--advance 1)
        (should (= runs 4))
        (should (eq (plist-get (deskmate-status) :mode) 'ok)))))))

(ert-deftest deskmate-w6-stopping-jobs-leaves-all-six-plugins-running ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-test--with '(process ghostel slime flymake git idle jobs)
      (deskmate-stop-jobs)
      (should deskmate-mode)
      (should (equal deskmate-test--sources '("ghostel" "process")))
      (should (memq deskmate-process-timer deskmate-bg-test--timers))
      (should (memq deskmate-flymake-timer deskmate-bg-test--timers))
      (should (memq #'deskmate-git-committed git-commit-post-finish-hook))
      (should (memq #'deskmate-idle-return pre-command-hook))
      (run-hooks 'sldb-hook)
      (deskmate-bg-test--advance 0)
      (should (equal deskmate-test--speech '("デバッガが開いた…")))))))

(ert-deftest deskmate-w7-status-reflects-manual-stop-and-resume ()
  (deskmate-bg-test--with-clock
   (let ((deskmate-jobs nil))
     (deskmate-test--with '(jobs)
       (should (eq (plist-get (deskmate-status) :mode) 'ok))
       (deskmate-stop-jobs)
       (should (eq (plist-get (deskmate-status) :mode) 'stopped))
       (deskmate-start-jobs)
       (should (eq (plist-get (deskmate-status) :mode) 'ok))))))
