;;; deskmate-queue-test.el --- 行列の実行順を検証する -*- lexical-binding: t; -*-

(require 'deskmate-background-test-support)
(require 'deskmate-core)

(defmacro deskmate-bg-test--with-queue (&rest body)
  `(deskmate-bg-test--with-clock
    (let* ((queue (deskmate--make-queue))
           (seen nil)
           (run (lambda (entry) (push (deskmate--entry-name entry) seen)))
           (add (lambda (name priority) (deskmate--queue-add queue name priority run)))
           (finish (lambda ()
                     (deskmate--queue-finish queue (deskmate--queue-current queue))
                     (deskmate-bg-test--advance 0))))
      ,@body)))

(ert-deftest deskmate-q1-higher-number-runs-first ()
  (deskmate-bg-test--with-queue
   (funcall add 'one 1)
   (funcall add 'eight 8)
   (funcall add 'seven 7)
   (deskmate-bg-test--advance 0)
   (funcall finish)
   (funcall finish)
   (should (equal (reverse seen) '(eight seven one)))))

(ert-deftest deskmate-q2-equal-priorities-run-in-arrival-order ()
  (deskmate-bg-test--with-queue
   (funcall add 'first 5)
   (funcall add 'second 5)
   (deskmate-bg-test--advance 0)
   (funcall finish)
   (should (equal (reverse seen) '(first second)))))

(ert-deftest deskmate-q3-only-one-job-runs-at-a-time ()
  (deskmate-bg-test--with-queue
   (funcall add 'first 5)
   (funcall add 'second 4)
   (deskmate-bg-test--advance 120)
   (should (equal seen '(first)))
   (funcall finish)
   (should (equal seen '(second first)))))

(ert-deftest deskmate-q4-higher-priority-does-not-interrupt ()
  (deskmate-bg-test--with-queue
   (funcall add 'first 1)
   (deskmate-bg-test--advance 0)
   (funcall add 'high 9)
   (deskmate-bg-test--advance 10)
   (should (equal seen '(first)))
   (funcall finish)
   (should (equal seen '(high first)))))

(ert-deftest deskmate-q5-long-waits-do-not-change-priority ()
  (deskmate-bg-test--with-queue
   (funcall add 'running 5)
   (deskmate-bg-test--advance 0)
   (funcall add 'old 1)
   (deskmate-bg-test--advance 86400)
   (funcall add 'new 8)
   (funcall finish)
   (funcall finish)
   (should (equal (reverse seen) '(running new old)))))

(ert-deftest deskmate-q6-counts-duplicates-in-queue-and-in-flight ()
  (deskmate-bg-test--with-queue
   (funcall add 'same 5)
   (funcall add 'same 5)
   (deskmate-bg-test--advance 0)
   (funcall add 'same 5)
   (funcall finish)
   (should (equal seen '(same)))
   (should (= 2 (gethash 'same (deskmate--queue-skipped queue))))))

(ert-deftest deskmate-q7-plugin-priority-is-clamped-and-warned-once ()
  (let ((deskmate--priority-warnings (make-hash-table :test #'equal))
        (warnings 0))
    (deskmate-bg-test--with-clock
     (cl-letf (((symbol-function 'display-warning) (lambda (&rest _) (cl-incf warnings)))
               ((symbol-function 'current-idle-time) (lambda () 2))
               ((symbol-function 'input-pending-p) (lambda (&rest _) nil)))
       (deskmate-test--with nil
         (deskmate-react 'first 'happy "9" :priority 9)
         (deskmate-react 'test 'happy "12" :priority 12 :cooldown 0)
         (deskmate-react 'zero 'happy "0" :priority 0)
         (deskmate-react 'test 'happy "-2" :priority -2 :cooldown 0)
         (deskmate-bg-test--advance 0)
         (should (equal (reverse deskmate-test--speech) '("9" "12" "0" "-2")))
         (should (= 1 warnings)))))))

(ert-deftest deskmate-q8-zero-runs-only-when-other-work-is-done ()
  (deskmate-bg-test--with-queue
   (funcall add 'zero 0)
   (funcall add 'first 3)
   (deskmate-bg-test--advance 0)
   (funcall add 'second 1)
   (deskmate-bg-test--advance 0)
   (should (equal seen '(first)))
   (funcall finish)
   (funcall finish)
   (should (equal (reverse seen) '(first second zero)))))

(ert-deftest deskmate-q9-idle-enters-the-queue-every-sixty-seconds ()
  (deskmate-bg-test--with-queue
   (deskmate--queue-start-idle queue run)
   (deskmate-bg-test--advance 59)
   (should-not seen)
   (deskmate-bg-test--advance 1)
   (should (equal seen '(idle)))
   (should (zerop (deskmate--entry-priority (deskmate--queue-current queue))))
   (funcall finish)
   (deskmate-bg-test--advance 60)
   (should (equal seen '(idle idle)))
   (deskmate--queue-clear queue)
   (should-not deskmate-bg-test--timers)))
