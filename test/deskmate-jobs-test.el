;;; deskmate-jobs-test.el --- ジョブのタイマーとプロセスを検証する -*- lexical-binding: t; -*-

(require 'deskmate-background-test-support)
(require 'deskmate-jobs)
(require 'deskmate-process)

(defvar deskmate-jobs nil)

(ert-deftest deskmate-j1-only-selected-jobs-run-on-their-schedule ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(selected default selected))
          calls)
      (deskmate-define-job 'selected :every 5 :delay 2
                         :run (lambda (done)
                                (push deskmate-bg-test--now calls)
                                (funcall done '((n . 1)))))
      (deskmate-define-job 'default :every 100
                         :run (lambda (done) (funcall done '((n . 2)))))
      (deskmate-define-job 'unlisted :every 1 :delay 0
                         :run (lambda (_) (ert-fail "一覧にないジョブが実行された")))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 1)
        (should-not (plist-get (deskmate-status) :values))
        (deskmate-bg-test--advance 8)
        (should (equal calls '(1007 1002)))
        (should (equal (plist-get (deskmate-status) :values) '((selected (n . 1)))))
        (deskmate-bg-test--advance 1)
        (should (equal (alist-get 'default (plist-get (deskmate-status) :values))
                       '((n . 2)))))))))

(ert-deftest deskmate-j2-timeout-kills-process-and-ignores-extra-results ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(slow next))
          child buffer late finished)
      (add-hook 'deskmate--job-result-functions
                (lambda (job _values reason) (push (cons (deskmate--job-name job) reason) finished)))
      (deskmate-define-job 'slow :priority 8 :every 100 :delay 0
                         :run (lambda (done)
                                (setq late done
                                      child (deskmate-job-process '("sleep" "60") #'ignore)
                                      buffer (process-buffer child))))
      (deskmate-define-job 'next :every 100 :delay 0
                         :run (lambda (done)
                                (funcall done '((n . 2)))
                                (funcall done '((n . 3)))))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 29.9)
        (should (process-live-p child))
        (should-not finished)
        (deskmate-bg-test--advance 0.1)
        (should-not (process-live-p child))
        (should-not (buffer-live-p buffer))
        (funcall late '((n . 9)))
        (should (equal finished '((next) (slow . "時間切れ"))))
        (should (equal (plist-get (deskmate-status) :values) '((next (n . 2))))))))))

(ert-deftest deskmate-j3-signalling-run-does-not-block-next-job ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(broken next))
          reason)
      (add-hook 'deskmate--job-result-functions
                (lambda (_ _values error-text) (when error-text (setq reason error-text))))
      (deskmate-define-job 'broken :priority 8 :every 100 :delay 0
                         :run (lambda (_) (error "故障")))
      (deskmate-define-job 'next :every 100 :delay 0
                         :run (lambda (done) (funcall done '((n . 1)))))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 0)
        (should (equal reason "故障"))
        (should (equal (plist-get (deskmate-status) :values) '((next (n . 1))))))))))

(ert-deftest deskmate-j4-unavailable-job-is-skipped-without-failure ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(unavailable)) checked)
      (add-hook 'deskmate--job-result-functions (lambda (&rest _) (ert-fail "結果を受信した")))
      (deskmate-define-job 'unavailable :every 1 :delay 0 :available (lambda () (setq checked t) nil)
                         :run (lambda (_) (ert-fail "利用できないジョブが実行された")))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 10)
        (should checked)
        (should-not (plist-get (deskmate-status) :values)))))))

(defun deskmate-bg-test--write-job (directory name number)
  (make-directory directory t)
  (with-temp-file (expand-file-name (format "deskmate-job-%s.el" name) directory)
    (insert ";;; -*- lexical-binding: t; -*-\n")
    (prin1 `(deskmate-define-job ',name :every 20 :delay 0
              :run (lambda (done) (funcall done '((n . ,number)))))
           (current-buffer))))

(ert-deftest deskmate-j5-user-job-file-wins-over-bundled-file ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let* ((dir (make-temp-file "pet-jobs-test-" t))
           (deskmate--bundled-jobs-directory (expand-file-name "bundled/" dir))
           (deskmate-job-directory (expand-file-name "user/" dir))
           (deskmate-jobs '(both bundled)))
      (unwind-protect
          (progn
            (deskmate-bg-test--write-job deskmate--bundled-jobs-directory 'both 1)
            (deskmate-bg-test--write-job deskmate--bundled-jobs-directory 'bundled 3)
            (deskmate-bg-test--write-job deskmate-job-directory 'both 2)
            (deskmate-test--with '(jobs)
              (deskmate-bg-test--advance 0)
              (let ((values (plist-get (deskmate-status) :values)))
                (should (equal (alist-get 'both values) '((n . 2))))
                (should (equal (alist-get 'bundled values) '((n . 3)))))))
        (delete-directory dir t))))))

(ert-deftest deskmate-j6-disabling-cleans-up-and-reenable-runs-once ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(slow)) children buffers)
      (deskmate-define-job 'slow :every 10 :delay 1
                         :run (lambda (_)
                                (let ((child (deskmate-job-process '("sleep" "60") #'ignore)))
                                  (push child children)
                                  (push (process-buffer child) buffers))))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 1)
        (deskmate-test--mode nil)
        (should-not deskmate-bg-test--timers)
        (should-not (cl-some #'process-live-p children))
        (should-not (cl-some #'buffer-live-p buffers))
        (deskmate-test--mode t)
        (deskmate-test--mode t)
        (deskmate-bg-test--advance 1)
        (should (= 2 (length children)))
        (should (process-live-p (car children))))
      (should-not deskmate-bg-test--timers)
      (should-not (cl-some #'process-live-p children))
      (should-not (cl-some #'buffer-live-p buffers))))))

(ert-deftest deskmate-j7-process-returns-before-callback-and-delivers-exit-and-output ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(external)) child)
      (deskmate-define-job 'external :every 100 :delay 0
                         :run (lambda (done)
                                (setq child
                                      (deskmate-job-process '("sh" "-c" "printf hello; exit 7")
                                                          (lambda (status output _stderr)
                                                            (funcall done
                                                                     `((code . ,status)
                                                                       (text . ,output))))))))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 0)
        (should (processp child))
        (should-not (plist-get (deskmate-status) :values))
        (let ((deadline (time-add (current-time) 2)))
          (while (and (not (plist-get (deskmate-status) :values))
                      (time-less-p (current-time) deadline))
            (accept-process-output child 0.02)))
        (should (equal (plist-get (deskmate-status) :values)
                       '((external (code . 7) (text . "hello"))))))))))

(ert-deftest deskmate-j8-job-process-does-not-trigger-process-plugin ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(git-fake)) child)
      (deskmate-define-job 'git-fake :every 100 :delay 0
                         :run (lambda (_)
                                (setq child (deskmate-job-process '("sleep" "60") #'ignore))))
      (deskmate-test--with '(process jobs)
        (deskmate-bg-test--advance 5)
        (should (process-live-p child))
        (should-not (process-query-on-exit-flag child))
        (should-not (string-prefix-p "git" (process-name child)))
        (should-not deskmate-test--events))))))

(ert-deftest deskmate-job-process-separates-stderr-and-cleans-up ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(external)) stdout stderr stderr-process)
      (deskmate-define-job 'external :every 100 :delay 0
                         :run (lambda (done)
                                (let ((child
                                       (deskmate-job-process
                                        '("sh" "-c" "printf warning >&2; exit 7")
                                        (lambda (code output errors)
                                          (funcall done `((code . ,code)
                                                          (stdout . ,output)
                                                          (stderr . ,errors)))))))
                                  (setq stdout (process-buffer child)
                                        stderr (get-buffer " *pet job stderr*")
                                        stderr-process (get-buffer-process stderr)))))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 0)
        (should (buffer-live-p stdout))
        (should (buffer-live-p stderr))
        (should (processp stderr-process))
        (let ((deadline (time-add (current-time) 2)))
          (while (and (not (plist-get (deskmate-status) :values))
                      (time-less-p (current-time) deadline))
            (accept-process-output nil 0.02)))
        (should (equal (plist-get (deskmate-status) :values)
                       '((external (code . 7) (stdout . "") (stderr . "warning")))))
        (should-not (buffer-live-p stdout))
        (should-not (buffer-live-p stderr))
        (should-not (process-live-p stderr-process)))))))

(ert-deftest deskmate-job-process-timeout-cleans-up-both-streams ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(external)) child stdout stderr stderr-process called)
      (deskmate-define-job 'external :every 100 :delay 0 :timeout 1
                         :run (lambda (_)
                                (setq child (deskmate-job-process
                                             '("sleep" "60")
                                             (lambda (&rest _) (setq called t)))
                                      stdout (process-buffer child)
                                      stderr (get-buffer " *pet job stderr*")
                                      stderr-process (get-buffer-process stderr))))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 0)
        (should (process-live-p child))
        (should (process-live-p stderr-process))
        (should (buffer-live-p stdout))
        (should (buffer-live-p stderr))
        (deskmate-bg-test--advance 1)
        (should-not (process-live-p child))
        (should-not (process-live-p stderr-process))
        (should-not (buffer-live-p stdout))
        (should-not (buffer-live-p stderr))
        (should-not called))))))

(ert-deftest deskmate-q7-job-priority-is-clamped-and-warned-once ()
  (deskmate-bg-test--with-definitions
   (let ((deskmate--priority-warnings (make-hash-table :test #'equal))
         (warnings 0))
     (cl-letf (((symbol-function 'display-warning) (lambda (&rest _) (cl-incf warnings))))
       (deskmate-test--with '(jobs)
         (should (= 9 (deskmate--job-priority
                        (deskmate-define-job 'test :priority 12 :every 1 :run #'ignore))))
         (should (= 0 (deskmate--job-priority
                        (deskmate-define-job 'test :priority -1 :every 1 :run #'ignore))))
         (should (= 1 warnings)))))))

(ert-deftest deskmate-q9-idle-job-runs-without-speaking ()
  (deskmate-bg-test--with-clock
   (let ((deskmate-jobs nil))
     (deskmate-test--with '(jobs)
       (deskmate-bg-test--advance 120)
       (should-not deskmate-test--speech)
       (should-not deskmate-test--states)
       (should-not (plist-get (deskmate-status) :values))))))
