;;; deskmate-job-system.el --- CPU温度、メモリの空きとCPU使用率 -*- lexical-binding: t; -*-

(require 'subr-x)
(require 'seq)
(require 'deskmate-jobs)

(defcustom deskmate-system-hwmon-directory "/sys/class/hwmon"
  "System hwmon directory used by this job."
  :group 'deskmate :type 'directory)
(defcustom deskmate-system-thermal-directory "/sys/class/thermal"
  "System thermal directory used by this job."
  :group 'deskmate :type 'directory)
(defcustom deskmate-system-meminfo-file "/proc/meminfo"
  "System meminfo file used by this job."
  :group 'deskmate :type 'file)
(defcustom deskmate-system-stat-file "/proc/stat"
  "System stat file used by this job."
  :group 'deskmate :type 'file)

(defun deskmate-system-read (file)
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string))
    (file-error nil)))

(defun deskmate-system-files (directory pattern)
  (condition-case nil
      (directory-files directory t pattern t)
    (file-error nil)))

(defun deskmate-system-sensor-max (drivers name-file names pattern)
  (let (highest)
    (dolist (driver drivers highest)
      (when-let* ((name (deskmate-system-read (expand-file-name name-file driver)))
                  ((member (string-trim name) names)))
        (dolist (file (deskmate-system-files driver pattern))
          (when-let* ((text (deskmate-system-read file))
                      (value (string-trim text))
                      ((string-match-p "\\`-?[0-9]+\\'" value)))
            (let ((millidegrees (string-to-number value)))
              (setq highest (if highest (max highest millidegrees) millidegrees)))))))))

(defun deskmate-system-temp ()
  (when-let* ((millidegrees
               (or (deskmate-system-sensor-max
                    (deskmate-system-files deskmate-system-hwmon-directory "\\`hwmon[0-9]+\\'")
                    "name" '("coretemp" "k10temp" "zenpower") "\\`temp[0-9]+_input\\'")
                   (deskmate-system-sensor-max
                    (deskmate-system-files deskmate-system-thermal-directory "\\`thermal_zone[0-9]+\\'")
                    "type" '("x86_pkg_temp") "\\`temp\\'"))))
    (round millidegrees 1000)))

(defun deskmate-system-mem-free ()
  (when-let* ((text (deskmate-system-read deskmate-system-meminfo-file))
              ((string-match "^MemTotal:[ \t]+\\([0-9]+\\)" text))
              (total (string-to-number (match-string 1 text)))
              ((> total 0))
              ((string-match "^MemAvailable:[ \t]+\\([0-9]+\\)" text)))
    (round (* 100 (string-to-number (match-string 1 text))) total)))

(defun deskmate-system-cpu-sample ()
  (when-let* ((text (deskmate-system-read deskmate-system-stat-file))
              (line (car (split-string text "\n")))
              (fields (split-string line "[ \t]+" t))
              ((equal (car fields) "cpu"))
              (counters (seq-take (cdr fields) 8))
              ((>= (length counters) 4))
              ((cl-every (lambda (field) (string-match-p "\\`[0-9]+\\'" field)) counters)))
    ;; guestとguest_niceはuserとniceにも含まれる。
    (let ((ticks (mapcar #'string-to-number counters)))
      (cons (apply #'+ ticks) (+ (nth 3 ticks) (or (nth 4 ticks) 0))))))

(defun deskmate-system-cpu-percent (previous current)
  (when (and previous current)
    (let ((total (- (car current) (car previous)))
          (idle (- (cdr current) (cdr previous))))
      (when (and (> total 0) (<= 0 idle total))
        (round (* 100 (- total idle)) total)))))

(defun deskmate-system-available ()
  (or (file-exists-p deskmate-system-stat-file)
      (file-exists-p deskmate-system-meminfo-file)))

(let (previous)
  (deskmate-define-job
   'system :priority 8 :every 60 :available #'deskmate-system-available
   :run (lambda (done)
          (let* ((temp (deskmate-system-temp))
                 (mem (deskmate-system-mem-free))
                 (sample (deskmate-system-cpu-sample))
                 (cpu (deskmate-system-cpu-percent previous sample))
                 values)
            (when sample (setq previous sample))
            (when cpu (push (cons 'cpu-percent cpu) values))
            (when mem (push (cons 'mem-free-percent mem) values))
            (when temp (push (cons 'temp temp) values))
            (if (or values sample)
                (funcall done values)
              (funcall done nil "システムの値を読み取れません"))))))

(provide 'deskmate-job-system)
