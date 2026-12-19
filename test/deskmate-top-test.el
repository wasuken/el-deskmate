;;; deskmate-top-test.el --- ジョブ一覧の表示と操作を検証する -*- lexical-binding: t; -*-

(require 'deskmate-background-test-support)
(require 'deskmate-top)

(defvar deskmate-jobs nil)

(defmacro deskmate-bg-test--with-top (&rest body)
  `(save-window-excursion
     (unwind-protect
         (progn (call-interactively #'deskmate-top) ,@body)
       (when-let* ((buffer (get-buffer deskmate--top-buffer)))
         (kill-buffer buffer)))))

(defun deskmate-bg-test--top-row (name)
  (let ((pos (text-property-any (point-min) (point-max) 'tabulated-list-id name)))
    (should pos)
    (goto-char pos)
    (tabulated-list-get-entry)))

(ert-deftest deskmate-v1-shows-priority-order-and-per-job-metrics ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(low high broken)) finish)
      (deskmate-define-job 'low :priority 1 :every 100 :delay 1 :run #'ignore)
      (deskmate-define-job 'high :priority 8 :every 2 :delay 0
                         :run (lambda (done) (setq finish done)))
      (deskmate-define-job 'broken :priority 7 :every 10 :delay 2
                         :run (lambda (done) (funcall done nil "故障")))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 3)
        (deskmate-bg-test--with-top
         (goto-char (point-min))
         (should (eq 'high (tabulated-list-get-id)))
         (forward-line 1)
         (should (eq 'broken (tabulated-list-get-id)))
         (should (equal [ "1" "待ち" "2.0秒"]
                        (cl-subseq (deskmate-bg-test--top-row 'low) 1 4)))
         (funcall finish '((n . 88)))
         (deskmate-bg-test--advance 0)
         (call-interactively (key-binding (kbd "g")))
         (should (equal '("8" "定期待機" "—" "1" "1" "0" "3.0秒" "((n . 88))" "")
                        (cdr (append (deskmate-bg-test--top-row 'high) nil))))
         (should (equal "1" (aref (deskmate-bg-test--top-row 'broken) 6)))))))))

(ert-deftest deskmate-v2-shows-backlog-current-job-and-rolling-utilization ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(long next)) finished)
      (deskmate-define-job 'long :delay 0 :every 9999 :timeout 4000
                         :run (lambda (done) (setq finished done)))
      (deskmate-define-job 'next :delay 1 :every 9999 :run (lambda (done) (funcall done nil)))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 1800)
        (deskmate-bg-test--with-top
         (should (string-search "待ち 1   実行中 long   直近1時間の稼働率 50.0%" mode-line-process))
         (funcall finished nil)
         (deskmate-bg-test--advance 0)
         (deskmate-bg-test--advance 2700)
         (should (string-search "待ち 0   実行中 —   直近1時間の稼働率 25.0%" mode-line-process))))))))

(ert-deftest deskmate-v3-only-overdue-positive-priority-jobs-get-warning ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(running positive zero)))
      (deskmate-define-job 'running :priority 9 :every 100 :delay 0 :run #'ignore)
      (deskmate-define-job 'positive :priority 5 :every 2 :delay 1 :run #'ignore)
      (deskmate-define-job 'zero :priority 0 :every 2 :delay 1 :run #'ignore)
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 3)
        (deskmate-bg-test--with-top
         (should (equal "positive" (aref (deskmate-bg-test--top-row 'positive) 0)))
         (deskmate-bg-test--advance 2)
         (should (equal "⚠ positive" (aref (deskmate-bg-test--top-row 'positive) 0)))
         (should (equal "zero" (aref (deskmate-bg-test--top-row 'zero) 0)))))))))

(ert-deftest deskmate-v4-shows-stopped-jobs-and-their-reasons ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(broken good absent)))
      (deskmate-define-job 'broken :every 1 :delay 0
                         :run (lambda (done) (funcall done nil "テスト故障")))
      (deskmate-define-job 'good :every 100 :run #'ignore)
      (deskmate-define-job 'absent :every 100 :run #'ignore :available #'ignore)
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--advance 2)
        (deskmate-bg-test--with-top
         (should (equal "停止" (aref (deskmate-bg-test--top-row 'broken) 2)))
         (should (equal "3回連続で失敗: テスト故障" (aref (deskmate-bg-test--top-row 'broken) 9)))
         (should (string-search "利用できません" (aref (deskmate-bg-test--top-row 'absent) 9)))
         (deskmate-stop-jobs)
         (call-interactively (key-binding (kbd "g")))
         (should (equal "手動で停止" (aref (deskmate-bg-test--top-row 'good) 9)))))))))

(ert-deftest deskmate-v5-shows-only-twenty-recent-utterances-newest-first ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-test--with nil
      (dotimes (i 22)
        (deskmate-react i 'happy (format "発話%02d" i)))
      (deskmate-bg-test--advance 0)
      (deskmate-bg-test--with-top
       (goto-char (point-min))
       (let (numbers)
         (while (re-search-forward "発話\\([0-9][0-9]\\)$" nil t)
           (push (string-to-number (match-string 1)) numbers))
         (should (equal numbers (number-sequence 2 21)))))))))

(ert-deftest deskmate-v6-g-refreshes-and-q-closes-the-two-second-updater ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(sample)) (runs 0))
      (deskmate-define-job 'sample :every 0.75 :delay 0
                         :run (lambda (done) (funcall done `((n . ,(cl-incf runs))))))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--with-top
         (let ((buffer (current-buffer)) (timer deskmate--top-timer))
           (deskmate-bg-test--advance 1)
           (should (equal "—" (aref (deskmate-bg-test--top-row 'sample) 8)))
           (call-interactively (key-binding (kbd "g")))
           (should (equal "((n . 2))" (aref (deskmate-bg-test--top-row 'sample) 8)))
           (deskmate-bg-test--advance 0.9)
           (should (equal "((n . 2))" (aref (deskmate-bg-test--top-row 'sample) 8)))
           (deskmate-bg-test--advance 0.1)
           (should (equal "((n . 3))" (aref (deskmate-bg-test--top-row 'sample) 8)))
           (call-interactively (key-binding (kbd "q")))
           (should-not (buffer-live-p buffer))
           (should-not (memq timer deskmate-bg-test--timers)))))))))

(ert-deftest deskmate-v7-r-enqueues-the-job-on-the-selected-row ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-definitions
    (let ((deskmate-jobs '(sample))
          (runs 0))
      (deskmate-define-job 'sample :every 100 :delay 20
                         :run (lambda (done) (cl-incf runs) (funcall done '((n . 10)))))
      (deskmate-test--with '(jobs)
        (deskmate-bg-test--with-top
         (deskmate-bg-test--top-row 'sample)
         (call-interactively (key-binding (kbd "r")))
         (should (= 1 (plist-get (deskmate-status) :waiting)))
         (deskmate-bg-test--advance 0)
         (should (= runs 1))
         (should (equal (plist-get (deskmate-status) :values) '((sample (n . 10)))))))))))

(ert-deftest deskmate-j6-disabling-also-cleans-up-the-open-top-timer ()
  (deskmate-bg-test--with-clock
   (let ((deskmate-jobs nil))
     (deskmate-test--with '(jobs)
       (deskmate-bg-test--with-top
        (let ((top-timer deskmate--top-timer)
              (idle-timer (deskmate--queue-idle-timer deskmate--job-queue)))
          (should top-timer)
          (deskmate-test--mode nil)
          (should-not deskmate--top-timer)
          (should-not (memq top-timer deskmate-bg-test--timers))
          (should-not (memq idle-timer deskmate-bg-test--timers))
          (deskmate-test--mode t)
          (should (memq deskmate--top-timer deskmate-bg-test--timers))))))))
