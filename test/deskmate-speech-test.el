;;; deskmate-speech-test.el --- 発話の待機、期限と優先度を検証する -*- lexical-binding: t; -*-

(require 'deskmate-background-test-support)
(require 'deskmate-jobs)

(defvar deskmate-jobs nil)
(defvar deskmate-rules nil)

(ert-deftest deskmate-k1-default-and-ten-second-gap ()
  (should (= 10 (default-value 'deskmate-speech-gap)))
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-test--with nil
      (let ((deskmate-speech-gap 10))
        (deskmate-react 'first 'happy "最初")
        (deskmate-react 'second 'happy "次")
        (deskmate--flush-reactions)
        (deskmate--flush-reactions)
        (should (equal deskmate-test--speech '("最初")))
        (setq deskmate-bg-test--now 1009.9)
        (deskmate--flush-reactions)
        (should (equal deskmate-test--speech '("最初")))
        (setq deskmate-bg-test--now 1010)
        (deskmate--flush-reactions)
        (should (equal deskmate-test--speech '("次" "最初"))))))))

(ert-deftest deskmate-k2-even-system-alerts-wait-for-idle-and-no-input ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-test--with nil
      (setq idle 1.49)
      (deskmate--speech-enqueue 10 'error "警告")
      (deskmate-react 'plugin 'happy "通知")
      (deskmate--flush-reactions)
      (should-not deskmate-test--speech)
      (setq idle 1.5 pending-input t)
      (deskmate--flush-reactions)
      (should-not deskmate-test--speech)
      (setq pending-input nil)
      (deskmate--flush-reactions)
      (should (equal deskmate-test--speech '("通知" "警告")))))))

(ert-deftest deskmate-k3-zero-gap-drains-all-in-priority-and-arrival-order ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-test--with nil
      (deskmate-react 'default 'happy "5")
      (deskmate-react 'high 'error "8 前" :priority 8)
      (deskmate-react 'low 'happy "1" :priority 1)
      (deskmate-react 'same 'error "8 後" :priority 8)
      (deskmate-bg-test--advance 0)
      (should (equal (reverse deskmate-test--speech) '("8 前" "8 後" "5" "1")))
      (should-not deskmate-bg-test--timers)))))

(ert-deftest deskmate-k4-jobs-continue-while-speech-waits-for-input ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-bg-test--with-definitions
     (let ((deskmate-jobs '(sample))
           (deskmate-rules '((alert (sample n >= 1) notify :say "通知")))
           (count 0))
       (deskmate-define-job 'sample :every 1 :delay 0
                          :run (lambda (done) (funcall done `((n . ,(cl-incf count))))))
       (deskmate-test--with '(jobs)
         (setq idle 0)
         (deskmate-bg-test--advance 3)
         (should-not deskmate-test--speech)
         (should (equal (plist-get (deskmate-status) :values) '((sample (n . 4)))))
         (setq idle 2)
         (deskmate--flush-reactions)
         (should (equal deskmate-test--speech '("通知")))))))))

(ert-deftest deskmate-k5-stale-notification-does-not-return-with-same-condition ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-bg-test--with-definitions
     (let ((deskmate-jobs '(sample))
           (deskmate-rules '((alert (sample n >= 1) notify :say "%s")))
           (value 1))
       (deskmate-define-job 'sample :every 1 :delay 0
                          :run (lambda (done) (funcall done `((n . ,value)))))
       (deskmate-test--with '(jobs)
         (setq idle 0)
         (deskmate-bg-test--advance 0)
         (setq value 0)
         (deskmate-bg-test--advance 1)
         (setq value 2 idle 2)
         (deskmate-bg-test--advance 1)
         (deskmate--flush-reactions)
         (should (equal deskmate-test--speech '("2")))))))))

(ert-deftest deskmate-k6-reactions-share-queue-and-expire-during-gap ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-test--with nil
      (let ((deskmate-speech-gap 10))
        (dotimes (i 7)
          (deskmate-react i 'happy (number-to-string i)))
        (deskmate--flush-reactions)
        (dotimes (i 6)
          (setq deskmate-bg-test--now (+ 1010 (* i 10)))
          (deskmate--flush-reactions))
        (should (equal (reverse deskmate-test--speech) '("0" "1" "2" "3" "4" "5")))
        (should-not deskmate-bg-test--timers))))))

(ert-deftest deskmate-priority-10-speech-survives-expiration ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-test--with nil
      (setq pending-input t)
      (deskmate--speech-enqueue 10 'error "警告")
      (deskmate--speech-enqueue 9 'error "通知")
      (setq deskmate-bg-test--now 1059.9)
      (deskmate--flush-reactions)
      (should (= 2 (length deskmate--reactions)))
      (setq deskmate-bg-test--now 1060)
      (deskmate--flush-reactions)
      (should (equal (mapcar #'deskmate--utterance-priority deskmate--reactions) '(10)))
      (setq deskmate-bg-test--now 1120)
      (deskmate--flush-reactions)
      (should-not deskmate-test--speech)
      (should (= 1 (length deskmate--reactions)))
      (setq pending-input nil)
      (deskmate--flush-reactions)
      (should (equal deskmate-test--speech '("警告")))
      (should-not deskmate--reactions)))))

(ert-deftest deskmate-priority-10-speech-respects-validity-and-cooldown ()
  (deskmate-bg-test--with-clock
   (deskmate-bg-test--with-input
    (deskmate-test--with nil
      (setq pending-input t)
      (let ((valid t))
        (deskmate--speech-enqueue 10 'error "無効" (lambda () valid))
        (deskmate--speech-enqueue 10 'error "cooldown" nil 'alert 300)
        (setq deskmate-bg-test--now 1061)
        (setq valid nil)
        (puthash 'alert 1060 deskmate--last-reaction)
        (setq pending-input nil)
        (deskmate--flush-reactions)
        (should-not deskmate-test--speech)
        (should-not deskmate--reactions))))))
