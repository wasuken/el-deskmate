;;; deskmate-job-reboot.el --- 実行中のカーネルのモジュールを確認する -*- lexical-binding: t; -*-

(require 'subr-x)
(require 'deskmate-jobs)

(defcustom deskmate-reboot-osrelease-file "/proc/sys/kernel/osrelease"
  "Reboot osrelease file used by this job."
  :group 'deskmate :type 'file)
(defcustom deskmate-reboot-modules-directory "/usr/lib/modules"
  "Reboot modules directory used by this job."
  :group 'deskmate :type 'directory)
(defcustom deskmate-reboot-arch-release-file "/etc/arch-release"
  "Reboot arch release file used by this job."
  :group 'deskmate :type 'file)

(defun deskmate-reboot-release ()
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents deskmate-reboot-osrelease-file)
        (let ((release (string-trim (buffer-string))))
          (when (string-match-p "\\`[[:alnum:]_+.-]+\\'" release)
            release)))
    (file-error nil)))

(defun deskmate-reboot-available ()
  (and (file-exists-p deskmate-reboot-arch-release-file)
       (when-let* ((release (deskmate-reboot-release)))
         (not (string-search "microsoft" (downcase release))))))

(defun deskmate-reboot-run (done)
  (if-let* ((release (deskmate-reboot-release)))
      (funcall done `((needed . ,(if (file-directory-p
                                      (expand-file-name release deskmate-reboot-modules-directory))
                                     0 1))))
    (funcall done nil "実行中のカーネルの版を読み取れません")))

(deskmate-define-job 'reboot :priority 3 :every 3600
                   :available #'deskmate-reboot-available :run #'deskmate-reboot-run)

(provide 'deskmate-job-reboot)
