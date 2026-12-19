;;; deskmate-rules.el --- ジョブの値と通知ルールを照合する -*- lexical-binding: t; -*-

(require 'cl-lib)

(defvar deskmate-rules)

(cl-defstruct (deskmate--rule (:constructor deskmate--make-rule))
  name job key compare target duration action state say recover)

(defvar deskmate--rules-source nil)
(defvar deskmate--parsed-rules nil)
(defvar deskmate--rule-since (make-hash-table :test #'equal))
(defvar deskmate--rule-notifications (make-hash-table :test #'equal))
(defvar deskmate--rule-error-functions nil)
(defvar deskmate--rule-speech-functions nil)

(defun deskmate--rule-parse (row)
  (pcase row
    (`(,(and name (pred symbolp)) ,condition ,action . ,options)
     (pcase condition
       (`(,(and job (pred symbolp)) ,(and key (pred symbolp))
          ,compare ,(and target (pred numberp)) . ,duration-option)
        (unless (and name job key (memq compare '(>= > <= < = /=))
                     (memq action '(notify ignore)))
          (error "名前、比較、または動作が不正です"))
        (let ((duration
               (pcase duration-option
                 ('nil 0)
                 (`(:for ,(and seconds (pred numberp)))
                  (if (>= seconds 0) seconds (error ":for は0以上で指定してください")))
                 (_ (error ":for の書式が不正です"))))
              (state 'error) say recover seen)
          (unless (proper-list-p options)
            (error "オプションの書式が不正です"))
          (while options
            (let ((option (pop options))
                  (value (pop options)))
              (when (memq option seen)
                (error "オプション %s が重複しています" option))
              (push option seen)
              (pcase option
                (:state
                 (unless (memq value '(idle sleeping thinking working waiting success error happy))
                   (error ":state の指定が不正です"))
                 (setq state value))
                (:say
                 (unless (and (stringp value) (> (length value) 0)
                              (string-match-p "\\`\\(?:[^%]\\|%%\\|%s\\)*\\'" value))
                   (error ":say には %%s と %%%% が使えます"))
                 (setq say value))
                (:recover
                 (unless (and (stringp value) (> (length value) 0))
                   (error ":recover は空でない文字列で指定してください"))
                 (setq recover value))
                (_ (error "不明なオプション %S です" option)))))
          (deskmate--make-rule :name name :job job :key key :compare compare :target target
                             :duration duration :action action :state state
                             :say say :recover recover)))
       (_ (error "条件の書式が不正です"))))
    (_ (error "ルールの書式が不正です"))))

(defun deskmate--rules-reload ()
  (let ((source (bound-and-true-p deskmate-rules)))
    (unless (eq source deskmate--rules-source)
      (setq deskmate--rules-source source deskmate--parsed-rules nil)
      (if (proper-list-p source)
          (dolist (row source)
            (condition-case err
                (push (deskmate--rule-parse row) deskmate--parsed-rules)
              (error
               (run-hook-with-args 'deskmate--rule-error-functions row (error-message-string err)))))
        (run-hook-with-args 'deskmate--rule-error-functions source "ルール一覧の書式が不正です"))
      (setq deskmate--parsed-rules (nreverse deskmate--parsed-rules))
      (maphash (lambda (rule _)
                 (unless (member rule deskmate--parsed-rules) (remhash rule deskmate--rule-since)))
               deskmate--rule-since))))

(defun deskmate--rules-forget (&optional job)
  (if job
      (progn
        (maphash (lambda (rule _)
                   (when (eq job (deskmate--rule-job rule)) (remhash rule deskmate--rule-since)))
                 deskmate--rule-since)
        (maphash (lambda (key _)
                   (when (eq job (car key)) (remhash key deskmate--rule-notifications)))
                 deskmate--rule-notifications))
    (clrhash deskmate--rule-since)
    (clrhash deskmate--rule-notifications)))

(defun deskmate--rules-reset ()
  (setq deskmate--rules-source nil deskmate--parsed-rules nil)
  (deskmate--rules-forget))

(defun deskmate--rules-match-p (rule value now)
  (if (and (numberp value)
           (funcall (deskmate--rule-compare rule) value (deskmate--rule-target rule)))
      (let ((since (gethash rule deskmate--rule-since)))
        (unless since
          (setq since now)
          (puthash rule now deskmate--rule-since))
        (>= (- now since) (deskmate--rule-duration rule)))
    (remhash rule deskmate--rule-since)
    nil))

(defun deskmate--rule-format (template value)
  (replace-regexp-in-string "%[%s]"
                            (lambda (match) (if (equal match "%%") "%" (format "%s" value)))
                            template t t))

(defun deskmate--rules-transition (key rule value priority)
  (let ((previous (car (gethash key deskmate--rule-notifications))))
    (unless (equal previous rule)
      (let* ((transition (list rule))
             (source deskmate--rules-source)
             (text (if rule
                       (if-let* ((say (deskmate--rule-say rule)))
                           (deskmate--rule-format say value)
                         (format "%s: %s" (deskmate--rule-name rule) value))
                     (deskmate--rule-recover previous))))
        (puthash key transition deskmate--rule-notifications)
        (when text
          (run-hook-with-args
           'deskmate--rule-speech-functions priority (if rule (deskmate--rule-state rule) 'happy)
           text (lambda ()
                  (and (eq source (bound-and-true-p deskmate-rules))
                       (eq transition (gethash key deskmate--rule-notifications))))))))))

(defun deskmate--rules-evaluate (job values priority)
  (deskmate--rules-reload)
  (let ((now (float-time)) winners keys)
    (dolist (rule deskmate--parsed-rules)
      (when (eq job (deskmate--rule-job rule))
        (let ((key (deskmate--rule-key rule)))
          (cl-pushnew key keys)
          ;; 上の行が当たっていても、下の行の条件が続いた時間は記録する。
          (when (and (deskmate--rules-match-p rule (alist-get key values) now)
                     (not (assq key winners)))
            (push (cons key rule) winners)))))
    (maphash (lambda (key transition)
               (when (and (eq (car key) job) (car transition)) (cl-pushnew (cdr key) keys)))
             deskmate--rule-notifications)
    (dolist (key (nreverse keys))
      (let ((winner (alist-get key winners)))
        (deskmate--rules-transition (cons job key)
                                  (and winner (eq (deskmate--rule-action winner) 'notify) winner)
                                  (alist-get key values) priority)))))

(defun deskmate--rules-alerts ()
  (deskmate--rules-reload)
  (delete-dups
   (delq nil (mapcar (lambda (rule)
                       (when (equal rule (car (gethash (cons (deskmate--rule-job rule)
                                                            (deskmate--rule-key rule))
                                                      deskmate--rule-notifications)))
                         (deskmate--rule-name rule)))
                     deskmate--parsed-rules))))

(provide 'deskmate-rules)
