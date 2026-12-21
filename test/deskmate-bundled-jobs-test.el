;;; deskmate-bundled-jobs-test.el --- 同梱ジョブを仮のファイルで検証する -*- lexical-binding: t; -*-

(require 'deskmate-background-test-support)
(require 'deskmate-jobs)

(defvar deskmate-jobs nil)
(defvar deskmate-system-hwmon-directory)
(defvar deskmate-system-thermal-directory)
(defvar deskmate-system-meminfo-file)
(defvar deskmate-system-stat-file)

(defun deskmate-bundled-test--write (file text)
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert text)))

(defmacro deskmate-bundled-test--with-files (&rest body)
  `(deskmate-bg-test--with-clock
    (deskmate-bg-test--with-definitions
     (let* ((fixture (make-temp-file "pet-bundled-test-" t))
            (user-emacs-directory (expand-file-name "emacs/" fixture)))
       (unwind-protect
           (progn ,@body)
         (delete-directory fixture t))))))

(defmacro deskmate-bundled-test--with-system (&rest body)
  `(deskmate-bundled-test--with-files
    (let ((deskmate-jobs '(system))
          (deskmate-system-hwmon-directory (expand-file-name "hwmon/" fixture))
          (deskmate-system-thermal-directory (expand-file-name "thermal/" fixture))
          (deskmate-system-meminfo-file (expand-file-name "meminfo" fixture))
          (deskmate-system-stat-file (expand-file-name "stat" fixture)))
      ,@body)))

(defun deskmate-bundled-test--values (job)
  (alist-get job (plist-get (deskmate-status) :values)))

(ert-deftest deskmate-y1-reports-three-rounded-system-values ()
  (deskmate-bundled-test--with-system
   (deskmate-bundled-test--write deskmate-system-meminfo-file
                              "MemTotal: 1000 kB\nMemAvailable: 236 kB\n")
   (deskmate-bundled-test--write deskmate-system-stat-file "cpu 100 0 0 200 0\n")
   (deskmate-bundled-test--write (expand-file-name "hwmon0/name" deskmate-system-hwmon-directory)
                              "coretemp\n")
   (deskmate-bundled-test--write (expand-file-name "hwmon0/temp1_input" deskmate-system-hwmon-directory)
                              "42700\n")
   (deskmate-test--with '(jobs)
     (deskmate-bg-test--advance 10)
     (should-not (assq 'cpu-percent (deskmate-bundled-test--values 'system)))
     (deskmate-bundled-test--write deskmate-system-stat-file "cpu 104 0 0 203 0\n")
     (deskmate-bg-test--advance 59)
     (should-not (assq 'cpu-percent (deskmate-bundled-test--values 'system)))
     (deskmate-bg-test--advance 1)
     (should (equal (deskmate-bundled-test--values 'system)
                    '((temp . 43) (mem-free-percent . 24) (cpu-percent . 57)))))))

(ert-deftest deskmate-y2-uses-only-cpu-sensors-and-falls-back-to-package-temperature ()
  (deskmate-bundled-test--with-system
   (deskmate-bundled-test--write deskmate-system-meminfo-file
                              "MemTotal: 1000 kB\nMemAvailable: 220 kB\n")
   (cl-loop for (name reading) in '(("coretemp" "61000") ("k10temp" "75000")
                                     ("zenpower" "82000") ("nvme" "99000"))
            for i from 0
            do (let ((dir (expand-file-name (format "hwmon%d/" i) deskmate-system-hwmon-directory)))
                 (deskmate-bundled-test--write (expand-file-name "name" dir) name)
                 (deskmate-bundled-test--write (expand-file-name "temp1_input" dir) reading)))
   (deskmate-bundled-test--write (expand-file-name "hwmon2/temp3_input" deskmate-system-hwmon-directory)
                              "83000")
   (deskmate-bundled-test--write (expand-file-name "thermal_zone0/type" deskmate-system-thermal-directory)
                              "x86_pkg_temp")
   (deskmate-bundled-test--write (expand-file-name "thermal_zone0/temp" deskmate-system-thermal-directory)
                              "91000")
   (deskmate-bundled-test--write (expand-file-name "thermal_zone1/type" deskmate-system-thermal-directory)
                              "acpitz")
   (deskmate-bundled-test--write (expand-file-name "thermal_zone1/temp" deskmate-system-thermal-directory)
                              "99000")
   (deskmate-test--with '(jobs)
     (deskmate-bg-test--advance 10)
     (should (= 83 (alist-get 'temp (deskmate-bundled-test--values 'system))))
     (delete-directory deskmate-system-hwmon-directory t)
     (deskmate-bg-test--advance 60)
     (should (= 91 (alist-get 'temp (deskmate-bundled-test--values 'system))))
     (delete-file (expand-file-name "thermal_zone0/temp" deskmate-system-thermal-directory))
     (deskmate-bg-test--advance 60)
     (should (equal '((mem-free-percent . 22)) (deskmate-bundled-test--values 'system))))))

(ert-deftest deskmate-y3-mem-available-is-used-instead-of-mem-free ()
  (deskmate-bundled-test--with-system
   (deskmate-bundled-test--write deskmate-system-meminfo-file
                              "MemTotal: 1000 kB\nMemFree: 10 kB\nMemAvailable: 361 kB\n")
   (deskmate-test--with '(jobs)
     (deskmate-bg-test--advance 10)
     (should (equal '((mem-free-percent . 36)) (deskmate-bundled-test--values 'system))))))

(ert-deftest deskmate-y4-cpu-uses-deltas-and-counts-iowait-as-idle ()
  (deskmate-bundled-test--with-system
   (deskmate-bundled-test--write deskmate-system-stat-file
                              "cpu 100 0 0 100 20 0 0 0 0 0\ncpu0 999 0 0 1\n")
   (deskmate-test--with '(jobs)
     (deskmate-bg-test--advance 10)
     (should-not (deskmate-bundled-test--values 'system))
     (should-not (gethash 'system deskmate--watchdog-job-failures))
     (deskmate-bundled-test--write deskmate-system-stat-file
                                "cpu 130 0 0 110 80 0 0 0 20 0\ncpu0 999 0 0 2\n")
     (deskmate-bg-test--advance 60)
     (should (equal '((cpu-percent . 30)) (deskmate-bundled-test--values 'system))))))

(ert-deftest deskmate-y5-partial-read-still-reports-and-total-failure-counts ()
  (deskmate-bundled-test--with-system
   (make-directory deskmate-system-stat-file)
   (deskmate-bundled-test--write deskmate-system-meminfo-file
                              "MemTotal: 1000 kB\nMemAvailable: 190 kB\n")
   (deskmate-test--with '(jobs)
     (deskmate-bg-test--advance 10)
     (should (equal '((mem-free-percent . 19)) (deskmate-bundled-test--values 'system)))
     (should-not (gethash 'system deskmate--watchdog-job-failures))
     (delete-file deskmate-system-meminfo-file)
     (deskmate-bg-test--advance 60)
     (should (= 1 (car (gethash 'system deskmate--watchdog-job-failures))))
     (should (equal '((mem-free-percent . 19)) (deskmate-bundled-test--values 'system))))))

(ert-deftest deskmate-y6-system-without-proc-files-is-not-scheduled ()
  (deskmate-bundled-test--with-system
   (deskmate-test--with '(jobs)
     (deskmate-bg-test--advance 150)
     (should-not (assq 'system (plist-get (deskmate-status) :values)))
     (should-not (gethash 'system deskmate--watchdog-job-failures))
     (should (= 0 (deskmate--job-runs (gethash 'system deskmate--jobs)))))))

(defvar deskmate-disk-path)

(ert-deftest deskmate-d1-uses-space-available-to-a-non-superuser ()
  (deskmate-bundled-test--with-files
   (let ((deskmate-jobs '(disk))
         (deskmate-disk-path fixture)
         (stats '(1000 300 98))
         (reads 0))
     (cl-letf (((symbol-function 'file-system-info)
                (lambda (file)
                  (should (equal file fixture))
                  (cl-incf reads)
                  stats)))
       (deskmate-test--with '(jobs)
         (deskmate-bg-test--advance 10)
         (should (equal '((free-percent . 9)) (deskmate-bundled-test--values 'disk)))
         (setq stats nil)
         (deskmate-bg-test--advance 599)
         (should (= 1 reads))
         (deskmate-bg-test--advance 1)
         (should (= 2 reads))
         (should (= 1 (car (gethash 'disk deskmate--watchdog-job-failures))))
         (should (equal '((free-percent . 9)) (deskmate-bundled-test--values 'disk))))))))

(defvar deskmate-reboot-osrelease-file)
(defvar deskmate-reboot-modules-directory)
(defvar deskmate-reboot-arch-release-file)

(defmacro deskmate-bundled-test--with-reboot (&rest body)
  `(deskmate-bundled-test--with-files
    (let ((deskmate-jobs '(reboot))
          (deskmate-reboot-osrelease-file (expand-file-name "osrelease" fixture))
          (deskmate-reboot-modules-directory (expand-file-name "modules/" fixture))
          (deskmate-reboot-arch-release-file (expand-file-name "arch-release" fixture)))
      ,@body)))

(ert-deftest deskmate-b1-needs-reboot-when-running-kernel-directory-is-missing ()
  (deskmate-bundled-test--with-reboot
   (deskmate-bundled-test--write deskmate-reboot-arch-release-file "")
   (deskmate-bundled-test--write deskmate-reboot-osrelease-file "7.3.8-arch1-1\n")
   (make-directory (expand-file-name "7.3.9-arch1-1" deskmate-reboot-modules-directory) t)
   (deskmate-test--with '(jobs)
     (deskmate-bg-test--advance 10)
     (should (equal '((needed . 1)) (deskmate-bundled-test--values 'reboot)))
     (make-directory (expand-file-name "7.3.8-arch1-1" deskmate-reboot-modules-directory))
     (deskmate-bg-test--advance 3599)
     (should (equal '((needed . 1)) (deskmate-bundled-test--values 'reboot)))
     (deskmate-bg-test--advance 1)
     (should (equal '((needed . 0)) (deskmate-bundled-test--values 'reboot))))))

(ert-deftest deskmate-b2-skips-wsl-and-non-arch-hosts ()
  (deskmate-bundled-test--with-reboot
   (deskmate-bundled-test--write deskmate-reboot-osrelease-file "6.6.0-Microsoft-standard-WSL2\n")
   (deskmate-bundled-test--write deskmate-reboot-arch-release-file "")
   (deskmate-test--with '(jobs)
     (deskmate-bg-test--advance 10)
     (should-not (deskmate-bundled-test--values 'reboot))
     (should (= 0 (deskmate--job-runs (gethash 'reboot deskmate--jobs)))))
   (deskmate-bundled-test--write deskmate-reboot-osrelease-file "7.3.8-arch1-1\n")
   (delete-file deskmate-reboot-arch-release-file)
   (deskmate-test--with '(jobs)
     (deskmate-bg-test--advance 10)
     (should-not (deskmate-bundled-test--values 'reboot))
     (should (= 0 (deskmate--job-runs (gethash 'reboot deskmate--jobs)))))))

(defvar deskmate-pacman-command)
(defvar deskmate-pacman-route-file)

(defconst deskmate-bundled-test--route-header
  "Iface\tDestination\tGateway\tFlags\tRefCnt\tUse\tMetric\tMask\n")
(defconst deskmate-bundled-test--default-route
  "eth0\t00000000\t0100000A\t0003\t0\t0\t100\t00000000\n")

(defmacro deskmate-bundled-test--with-pacman (&rest body)
  `(deskmate-bundled-test--with-files
    (let ((deskmate-jobs '(pacman))
          (deskmate-pacman-command (expand-file-name "fake-checkupdates" fixture))
          (deskmate-pacman-route-file (expand-file-name "route" fixture)))
      ,@body)))

(defun deskmate-bundled-test--add-checkupdates ()
  (deskmate-bundled-test--write deskmate-pacman-command "")
  (set-file-modes deskmate-pacman-command #o700))

(defun deskmate-bundled-test--default-route ()
  (deskmate-bundled-test--write deskmate-pacman-route-file
                             (concat deskmate-bundled-test--route-header
                                     deskmate-bundled-test--default-route)))

(ert-deftest deskmate-m1-counts-nonblank-update-lines-on-schedule ()
  (deskmate-bundled-test--with-pacman
   (deskmate-bundled-test--add-checkupdates)
   (deskmate-bundled-test--default-route)
   (let ((calls 0))
     (cl-letf (((symbol-function 'deskmate-job-process)
                (lambda (_ callback)
                  (cl-incf calls)
                  (funcall callback 0 "\n    \t\nfoo 1 -> 2\nbar 1 -> 2\r\n\n" ""))))
       (deskmate-test--with '(jobs)
         (deskmate-bg-test--advance 299)
         (should (= 0 calls))
         (deskmate-bg-test--advance 1)
         (should (equal '((count . 2)) (deskmate-bundled-test--values 'pacman)))
         (deskmate-bg-test--advance 21599)
         (should (= 1 calls))
         (deskmate-bg-test--advance 1)
         (should (= 2 calls)))))))

(ert-deftest deskmate-m2-distinguishes-no-updates-errors-and-timeout ()
  (deskmate-bundled-test--with-pacman
   (deskmate-bundled-test--add-checkupdates)
   (deskmate-bundled-test--default-route)
   (let ((exit 2) late)
     (cl-letf (((symbol-function 'deskmate-job-process)
                (lambda (_ callback)
                  (if exit (funcall callback exit "数えない\n" "") (setq late callback)))))
       (deskmate-test--with '(jobs)
         (deskmate-bg-test--advance 300)
         (should (equal '((count . 0)) (deskmate-bundled-test--values 'pacman)))
         (should-not (gethash 'pacman deskmate--watchdog-job-failures))
         (setq exit 1)
         (deskmate-bg-test--advance 21600)
         (should (= 1 (car (gethash 'pacman deskmate--watchdog-job-failures))))
         (setq exit nil)
         (deskmate-bg-test--advance (+ 21600 59))
         (should (= 1 (car (gethash 'pacman deskmate--watchdog-job-failures))))
         (deskmate-bg-test--advance 1)
         (should (= 2 (car (gethash 'pacman deskmate--watchdog-job-failures))))
         (funcall late 0 "遅れた更新\n" "")
         (should (equal '((count . 0)) (deskmate-bundled-test--values 'pacman))))))))

(ert-deftest deskmate-m3-missing-checkupdates-is-not-scheduled ()
  (deskmate-bundled-test--with-pacman
   (deskmate-bundled-test--default-route)
   (cl-letf (((symbol-function 'deskmate-job-process)
              (lambda (&rest _) (ert-fail "checkupdatesが無いのに外部コマンドを起動した"))))
     (deskmate-test--with '(jobs)
       (deskmate-bg-test--advance 300)
       (should-not (deskmate-bundled-test--values 'pacman))
       (should (= 0 (deskmate--job-runs (gethash 'pacman deskmate--jobs))))))))

(ert-deftest deskmate-m4-offline-skips-command-and-retains-last-value ()
  (deskmate-bundled-test--with-pacman
   (deskmate-bundled-test--add-checkupdates)
   (deskmate-bundled-test--default-route)
   (let ((calls 0))
     (cl-letf (((symbol-function 'deskmate-job-process)
                (lambda (_ callback)
                  (cl-incf calls)
                  (funcall callback 0 "foo 1 -> 2\n" ""))))
       (deskmate-test--with '(jobs)
         (deskmate-bg-test--advance 300)
         (should (equal '((count . 1)) (deskmate-bundled-test--values 'pacman)))
         (deskmate-bundled-test--write
          deskmate-pacman-route-file
          (concat deskmate-bundled-test--route-header
                  "eth0\t00000000\t00000000\t0001\t0\t0\t0\t000000FF\n"
                  "eth0\t00000000\t0100000A\t0002\t0\t0\t0\t00000000\n"))
         (deskmate-bg-test--advance 21600)
         (should (= 1 calls))
         (should-not (gethash 'pacman deskmate--watchdog-job-failures))
         (should (equal '((count . 1)) (deskmate-bundled-test--values 'pacman))))))))

(ert-deftest deskmate-m5-checkupdates-handles-sync-without-downloading-packages ()
  (deskmate-bundled-test--with-pacman
   (deskmate-bundled-test--add-checkupdates)
   (deskmate-bundled-test--default-route)
   (let (commands)
     (cl-letf (((symbol-function 'deskmate-job-process)
                (lambda (argv callback)
                  (push argv commands)
                  (funcall callback 2 "" ""))))
       (deskmate-test--with '(jobs)
         (deskmate-bg-test--advance 300)
         (should (equal (list (list deskmate-pacman-command "--nocolor"))
                        commands)))))))

(ert-deftest deskmate-pacman-counts-stdout-lines-only ()
  (deskmate-bundled-test--with-pacman
   (deskmate-bundled-test--write
    deskmate-pacman-command
    "#!/bin/sh\nprintf 'foo 1 -> 2\\nbar 1 -> 2\\n'\nprintf 'warning\\n' >&2\n")
   (set-file-modes deskmate-pacman-command #o700)
   (deskmate-bundled-test--default-route)
   (deskmate-test--with '(jobs)
     (deskmate-bg-test--advance 300)
     (let ((deadline (time-add (current-time) 2)))
       (while (and deskmate--current-run
                   (time-less-p (current-time) deadline))
         (accept-process-output nil 0.02)))
     (should (equal '((count . 2)) (deskmate-bundled-test--values 'pacman))))))

(defvar deskmate-rules nil)

(defmacro deskmate-bundled-test--with-config (&rest body)
  `(let ((deskmate-jobs '(system disk reboot pacman))
         (deskmate-rules
          '((temp-danger (system temp >= 95) notify
                         :state error :say "あつすぎる…！(%s℃)" :recover "ふぅ")
            (temp-high (system temp >= 85 :for 60) notify
                       :state error :say "あつい…(%s℃)" :recover "ふぅ")
            (mem-low (system mem-free-percent < 10 :for 60) notify
                     :state error :say "もう持てない…(空き%s%%)" :recover "軽くなった")
            (cpu-busy (system cpu-percent >= 90 :for 180) notify
                      :state working :say "ずっと全力…(CPU %s%%)")
            (disk-low (disk free-percent < 10) notify
                      :state error :say "部屋がせまい…(空き%s%%)" :recover "広くなった")
            (reboot (reboot needed = 1) notify
                    :state waiting :say "再起動してほしいな")
            (pacman-many (pacman count >= 30) notify
                         :state waiting :say "更新が%s個たまってるよ"))))
     ,@body))

(ert-deftest deskmate-e1-configured-job-list-and-all-rules-load ()
  (deskmate-bundled-test--with-config
   (should (equal deskmate-jobs '(system disk reboot pacman)))
   (let ((deskmate--rules-source nil)
         (deskmate--parsed-rules nil)
         (deskmate--rule-since (make-hash-table :test #'equal))
         (deskmate--rule-error-functions
          (list (lambda (row reason) (ert-fail (list row reason))))))
     (deskmate--rules-reload)
     (should (equal (mapcar #'deskmate--rule-name deskmate--parsed-rules)
                    '(temp-danger temp-high mem-low cpu-busy disk-low reboot pacman-many))))))

(defmacro deskmate-bundled-test--with-temp-rules (&rest body)
  `(deskmate-bundled-test--with-config
    (deskmate-bundled-test--with-system
     (deskmate-bg-test--with-input
      (let ((sensor (expand-file-name "hwmon0/temp1_input" deskmate-system-hwmon-directory)))
        (deskmate-bundled-test--write (expand-file-name "hwmon0/name" deskmate-system-hwmon-directory)
                                   "coretemp")
        (deskmate-bundled-test--write deskmate-system-meminfo-file
                                   "MemTotal: 1000 kB\nMemAvailable: 500 kB\n")
        (deskmate-test--with '(jobs)
          (let ((deskmate-speech-gap 10))
            ,@body)))))))

(ert-deftest deskmate-e2-sustained-ninety-speaks-high-then-ninety-seven-speaks-danger ()
  (deskmate-bundled-test--with-temp-rules
   (deskmate-bundled-test--write sensor "90000")
   (deskmate-bg-test--advance 69)
   (should-not deskmate-test--speech)
   (deskmate-bg-test--advance 1)
   (should (equal '(temp-high) (plist-get (deskmate-status) :alerts)))
   (should (equal '("あつい…(90℃)") deskmate-test--speech))
   (deskmate-bundled-test--write sensor "97000")
   (deskmate-bg-test--advance 60)
   (should (equal '(temp-danger) (plist-get (deskmate-status) :alerts)))
   (should (equal '("あつすぎる…！(97℃)" "あつい…(90℃)") deskmate-test--speech))))

(ert-deftest deskmate-e3-cooling-switches-to-high-and-recovers-once ()
  (deskmate-bundled-test--with-temp-rules
   (deskmate-bundled-test--write sensor "97000")
   (deskmate-bg-test--advance 70)
   (should (equal '("あつすぎる…！(97℃)") deskmate-test--speech))
   (deskmate-bundled-test--write sensor "90000")
   (deskmate-bg-test--advance 60)
   (should (equal '(temp-high) (plist-get (deskmate-status) :alerts)))
   (should (equal '("あつい…(90℃)" "あつすぎる…！(97℃)") deskmate-test--speech))
   (deskmate-bundled-test--write sensor "60000")
   (deskmate-bg-test--advance 180)
   (should-not (plist-get (deskmate-status) :alerts))
   (should (equal '("ふぅ" "あつい…(90℃)" "あつすぎる…！(97℃)") deskmate-test--speech))))
