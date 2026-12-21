;;; deskmate-jobs.el --- バックグラウンドジョブの登録と実行 -*- lexical-binding: t; -*-

(require 'deskmate-core)
(require 'deskmate-rules)

(defvar deskmate-jobs)

(defconst deskmate--bundled-jobs-directory
  (expand-file-name "plugins/" (file-name-directory load-file-name)))

(cl-defstruct (deskmate--job (:constructor deskmate--make-job))
  name (priority 5) every delay timeout available run timer reason quarantine
  (runs 0) (completed 0) (elapsed 0.0))

(cl-defstruct (deskmate--job-run (:constructor deskmate--make-job-run))
  job entry started timeout processes)

(defvar deskmate--job-definitions (make-hash-table :test #'eq))
(defvar deskmate--jobs nil)
(defvar deskmate--job-queue nil)
(defvar deskmate--jobs-mode 'stopped)
(defvar deskmate--jobs-stop-reason nil)
(defvar deskmate--current-run nil)
(defvar deskmate--process-context nil)
(defvar deskmate--job-values nil)
(defvar deskmate--job-busy-spans nil)
(defvar deskmate--job-result-functions nil)

(cl-defun deskmate-define-job (name &key (priority 5) every (delay 10) (timeout 30)
                                 available run)
  "NAMEのジョブを登録する。
初回のDELAY秒後からEVERY秒ごとに、優先度PRIORITYで並ぶ。
AVAILABLEがあれば、起動時に引数なしで呼び、非nilなら有効にする。
RUNはDONEを受け取り、値のalistかnilと失敗理由を渡す。
外部コマンドには `deskmate-job-process' を使う。TIMEOUTは実行の制限秒数。"
  (unless (and name (symbolp name) (not (eq name 'idle))
               (equal (symbol-name name) (file-name-nondirectory (symbol-name name)))
               (numberp every) (> every 0) (numberp delay) (>= delay 0)
               (numberp timeout) (> timeout 0)
               (or (null available) (functionp available)) (functionp run))
    (error "ペットのジョブ %S の定義が不正です" name))
  (puthash name (deskmate--make-job :name name :priority (deskmate--priority 'job name priority)
                                  :every every :delay delay :timeout timeout
                                  :available available :run run)
           deskmate--job-definitions))

(defun deskmate--job-load (name)
  (unless (and name (symbolp name)
               (equal (symbol-name name) (file-name-nondirectory (symbol-name name))))
    (error "ペットのジョブ名が不正です: %S" name))
  (let* ((filename (format "deskmate-job-%s.el" name))
         (local (and deskmate-job-directory (expand-file-name filename deskmate-job-directory)))
         (bundled (expand-file-name filename deskmate--bundled-jobs-directory))
         (file (cond ((and local (file-exists-p local)) local)
                     ((file-exists-p bundled) bundled))))
    (let ((deskmate--job-definitions (if file (make-hash-table :test #'eq)
                                    deskmate--job-definitions)))
      (when file (load file nil t t))
      (if-let* ((job (gethash name deskmate--job-definitions)))
          (copy-deskmate--job job)
        (error "ペットのジョブ %s の定義が見つかりません" name)))))

(defun deskmate--job-release-process (process stdout stderr-process stderr)
  (dolist (child (list process stderr-process))
    (when (and child (process-live-p child))
      (set-process-sentinel child #'ignore)
      (delete-process child)))
  (dolist (buffer (list stdout stderr))
    (when (buffer-live-p buffer)
      (kill-buffer buffer))))

(defun deskmate--job-cleanup-run (run)
  (when-let* ((timer (deskmate--job-run-timeout run)))
    (cancel-timer timer))
  (dolist (resource (deskmate--job-run-processes run))
    (apply #'deskmate--job-release-process resource))
  (setf (deskmate--job-run-processes run) nil))

(defun deskmate--job-record-time (run)
  (let* ((job (deskmate--job-run-job run))
         (start (deskmate--job-run-started run))
         (end (float-time)))
    (cl-incf (deskmate--job-completed job))
    (cl-incf (deskmate--job-elapsed job) (max 0 (- end start)))
    (unless (eq (deskmate--job-name job) 'idle)
      (when (> end start)
        (push (cons start end) deskmate--job-busy-spans))
      (setq deskmate--job-busy-spans
            (cl-delete-if (lambda (span) (<= (cdr span) (- end 3600)))
                          deskmate--job-busy-spans)))))

(defun deskmate--jobs-busy-percent (now)
  (let* ((since (- now 3600))
         (run deskmate--current-run)
         (busy (if (and run (not (eq (deskmate--job-name (deskmate--job-run-job run)) 'idle)))
                   (max 0 (- now (max since (deskmate--job-run-started run))))
                 0)))
    (dolist (span deskmate--job-busy-spans)
      (cl-incf busy (max 0 (- (min now (cdr span)) (max since (car span))))))
    (* 100.0 (/ (min 3600 busy) 3600.0))))

(defun deskmate--job-done (run values &optional reason)
  (when (eq run deskmate--current-run)
    ;; 片付け中にセンチネルが呼ばれても、この実行の結果は受け取らない。
    (setq deskmate--current-run nil)
    (let ((queue deskmate--job-queue))
      (unwind-protect
          (progn
            (deskmate--job-record-time run)
            (deskmate--job-cleanup-run run)
            (let* ((job (deskmate--job-run-job run))
                   (name (deskmate--job-name job)))
              (unless (eq name 'idle)
                (unless (or reason (and (proper-list-p values)
                                        (cl-every (lambda (value)
                                                    (and (consp value) (symbolp (car value))))
                                                  values)))
                  (setq reason "結果がalistではありません"))
                (unless reason
                  (setf (alist-get name deskmate--job-values) values)
                  (deskmate--rules-evaluate name values (deskmate--job-priority job)))
                (deskmate--watchdog-result name reason)
              (run-hook-with-args 'deskmate--job-result-functions job values reason))))
        (deskmate--queue-finish queue (deskmate--job-run-entry run))))))

(defun deskmate--job-execute (job entry)
  (let* ((run (deskmate--make-job-run :job job :entry entry :started (float-time)))
         (deskmate--process-context run))
    (setq deskmate--current-run run)
    (cl-incf (deskmate--job-runs job))
    (setf (deskmate--job-run-timeout run)
          (run-at-time (deskmate--job-timeout job) nil #'deskmate--job-done
                       run nil "時間切れ"))
    (condition-case err
        (funcall (deskmate--job-run job) (apply-partially #'deskmate--job-done run))
      (error (deskmate--job-done run nil (error-message-string err))))))

(defun deskmate--job-process-sentinel (run callback process _event)
  (when (and (eq run deskmate--current-run) (not (process-live-p process)))
    (when-let* ((resource (assq process (deskmate--job-run-processes run))))
      (let* ((stdout (nth 1 resource))
             (stderr-process (nth 2 resource))
             (stderr (nth 3 resource))
             (deskmate--process-context run))
        ;; stderr は別のパイプなので、終了時に未読の出力を取り込む。
        (while (accept-process-output stderr-process 0 nil 1))
        (let ((output (if (buffer-live-p stdout)
                          (with-current-buffer stdout (buffer-string))
                        ""))
              (errors (if (buffer-live-p stderr)
                          (with-current-buffer stderr (buffer-string))
                        "")))
          (setf (deskmate--job-run-processes run) (delq resource (deskmate--job-run-processes run)))
          (apply #'deskmate--job-release-process resource)
          (condition-case err
              (funcall callback (process-exit-status process) output errors)
            (error (deskmate--job-done run nil (error-message-string err)))))))))

(defun deskmate-job-process (argv callback)
  "ジョブの実行関数かコールバックからARGVを非同期で起動する。
CALLBACKに終了コード、標準出力、標準エラー出力の3引数を渡す。"
  (let ((run deskmate--process-context))
    (unless (and run (eq run deskmate--current-run))
      (user-error "ペットのジョブの実行中に使ってください"))
    (let ((stdout (generate-new-buffer " *pet job output*"))
          (stderr (generate-new-buffer " *pet job stderr*"))
          stderr-process process)
      (unwind-protect
          (progn
            (setq stderr-process
                  (make-pipe-process :name "deskmate-job-stderr" :buffer stderr
                                     :noquery t :sentinel #'ignore))
            (setq process
                  (make-process :name "deskmate-job" :buffer stdout :command argv
                                :stderr stderr-process
                                :connection-type 'pipe :noquery t
                                :sentinel (apply-partially #'deskmate--job-process-sentinel
                                                          run callback)))
            (push (list process stdout stderr-process stderr) (deskmate--job-run-processes run))
            process)
        (unless process
          (deskmate--job-release-process process stdout stderr-process stderr))))))

(defun deskmate--job-enqueue (job)
  (when (and (eq deskmate--jobs-mode 'ok)
             (not (or (deskmate--job-reason job) (deskmate--job-quarantine job))))
    (deskmate--queue-add deskmate--job-queue
                         (deskmate--job-name job) (deskmate--job-priority job)
                         (apply-partially #'deskmate--job-execute job))))

(defun deskmate--job-schedule (job)
  (setf (deskmate--job-timer job)
        (run-at-time (deskmate--job-delay job) (deskmate--job-every job)
                     #'deskmate--job-enqueue job)))

(defun deskmate--job-unschedule (job)
  (when-let* ((timer (deskmate--job-timer job)))
    (cancel-timer timer)
    (setf (deskmate--job-timer job) nil)))

(defun deskmate--quarantine-job (name reason)
  (let ((job (gethash name deskmate--jobs)))
    (setf (deskmate--job-quarantine job) reason)
    (deskmate--job-unschedule job)
    (deskmate--rules-forget name)))

(defun deskmate--jobs-on ()
  (deskmate--rules-reset)
  (deskmate--rules-reload)
  (setq deskmate--job-queue (deskmate--make-queue)
        deskmate--jobs (make-hash-table :test #'eq)
        deskmate--job-values nil
        deskmate--job-busy-spans nil)
  (puthash 'idle (deskmate--make-job :name 'idle :priority 0 :delay 60 :every 60 :timeout 30
                                   :run (lambda (done) (funcall done nil)))
           deskmate--jobs)
  (dolist (name (delete-dups (copy-sequence (bound-and-true-p deskmate-jobs))))
    (unless (eq name 'idle)
      (let (job)
        (condition-case err
            (progn
              (setq job (deskmate--job-load name))
              (when (and (deskmate--job-available job)
                         (not (funcall (deskmate--job-available job))))
                (setf (deskmate--job-reason job) "この環境では利用できません")))
          (error
           (unless job (setq job (deskmate--make-job :name name)))
           (setf (deskmate--job-reason job) (error-message-string err))
           (deskmate--watchdog-problem (format "ジョブ %s" name) (deskmate--job-reason job))))
        (puthash name job deskmate--jobs))))
  (deskmate-start-jobs))

(defun deskmate--jobs-halt (mode reason)
  (setq deskmate--jobs-mode mode deskmate--jobs-stop-reason reason)
  (when deskmate--jobs
    (maphash (lambda (_ job) (deskmate--job-unschedule job)) deskmate--jobs))
  (when deskmate--job-queue
    (deskmate--queue-clear deskmate--job-queue))
  (when-let* ((run deskmate--current-run))
    (setq deskmate--current-run nil)
    (deskmate--job-record-time run)
    (deskmate--job-cleanup-run run))
  (deskmate--rules-forget))

(defun deskmate--jobs-off ()
  (deskmate--jobs-halt 'stopped "ペットが停止しています")
  (deskmate--rules-reset)
  (deskmate--watchdog-reset)
  (setq deskmate--jobs nil deskmate--job-queue nil deskmate--job-values nil
        deskmate--job-busy-spans nil))

(defun deskmate-stop-jobs ()
  "実行中および待機中のジョブをすべて止める。"
  (interactive)
  (deskmate--jobs-halt 'stopped "手動で停止"))

(defun deskmate-start-jobs ()
  "ジョブを再開し、失敗回数をリセットする。"
  (interactive)
  (unless deskmate--jobs
    (user-error "ペットの jobs プラグインが動いていません"))
  (deskmate--watchdog-reset)
  (setq deskmate--jobs-mode 'ok deskmate--jobs-stop-reason nil)
  (maphash
   (lambda (name job)
     (setf (deskmate--job-quarantine job) nil)
     (cond
      ((eq name 'idle)
       (deskmate--queue-start-idle deskmate--job-queue (apply-partially #'deskmate--job-execute job)))
      ((not (or (deskmate--job-reason job) (deskmate--job-timer job)))
       (deskmate--job-schedule job))))
   deskmate--jobs))

(defun deskmate--report-rule-error (row reason)
  (deskmate--watchdog-problem (format "ルール %s" (or (car-safe row) row)) reason))

(defun deskmate--jobs-waiting ()
  (if deskmate--job-queue
      (cl-count-if (lambda (entry) (> (deskmate--entry-priority entry) 0))
                   (deskmate--queue-waiting deskmate--job-queue))
    0))

(defun deskmate-status ()
  "ジョブの状態、待ち件数、通知中のルール名、最後の値を返す。"
  (list :mode deskmate--jobs-mode :waiting (deskmate--jobs-waiting)
        :alerts (and deskmate--jobs (deskmate--rules-alerts)) :values (copy-tree deskmate--job-values)))

(add-hook 'deskmate--rule-error-functions #'deskmate--report-rule-error)
(add-hook 'deskmate--rule-speech-functions #'deskmate--speech-enqueue)

(deskmate-define-plugin 'jobs :on #'deskmate--jobs-on :off #'deskmate--jobs-off)

(provide 'deskmate-jobs)
