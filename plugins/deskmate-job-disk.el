;;; deskmate-job-disk.el --- ルートファイルシステムの空き容量 -*- lexical-binding: t; -*-

(require 'deskmate-jobs)

(defcustom deskmate-disk-path "/"
  "Disk path used by this job."
  :group 'deskmate :type 'directory)

(defun deskmate-disk-run (done)
  (pcase (file-system-info deskmate-disk-path)
    (`(,(and total (pred numberp)) ,_ ,(and available (pred numberp)))
     (if (> total 0)
         (funcall done `((free-percent . ,(floor (* 100 available) total))))
       (funcall done nil "ファイルシステムの容量が0です")))
    (_ (funcall done nil "ファイルシステムの空き容量を読み取れません"))))

(deskmate-define-job 'disk :priority 7 :every 600 :run #'deskmate-disk-run)

(provide 'deskmate-job-disk)
