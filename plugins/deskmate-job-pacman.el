;;; deskmate-job-pacman.el --- 利用できる更新の件数を調べる -*- lexical-binding: t; -*-

(require 'deskmate-jobs)

(defcustom deskmate-pacman-command "checkupdates"
  "Pacman command used by this job."
  :group 'deskmate :type 'string)
(defcustom deskmate-pacman-route-file "/proc/net/route"
  "Pacman route file used by this job."
  :group 'deskmate :type 'file)

(defun deskmate-pacman-online-p ()
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents deskmate-pacman-route-file)
        (cl-some (lambda (line)
                   (pcase (split-string line "[ \t]+" t)
                     (`(,_ "00000000" ,_ ,flags ,_ ,_ ,_ "00000000" . ,_)
                      (not (zerop (logand 1 (string-to-number flags 16)))))))
                 (split-string (buffer-string) "\n" t)))
    (file-error nil)))

(defun deskmate-pacman-run (done)
  (if (deskmate-pacman-online-p)
      (deskmate-job-process
       (list deskmate-pacman-command "--nocolor")
       (lambda (code output _stderr)
         (pcase code
           (0 (funcall done `((count . ,(length (split-string output "\n" t "[[:space:]]+"))))))
           (2 (funcall done '((count . 0))))
           (_ (funcall done nil (format "checkupdatesの終了コード: %s" code))))))
    (funcall done (alist-get 'pacman (plist-get (deskmate-status) :values)))))

(deskmate-define-job 'pacman :priority 2 :every (* 6 3600) :delay 300 :timeout 60
                   :available (lambda () (executable-find deskmate-pacman-command))
                   :run #'deskmate-pacman-run)

(provide 'deskmate-job-pacman)
