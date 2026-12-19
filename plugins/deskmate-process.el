;;; deskmate-process.el --- 子プロセスをペットに伝える -*- lexical-binding: t; -*-

(require 'seq)
(require 'deskmate-core)

(defcustom deskmate-process-interval 0.5
  "プロセスを見に行く間隔(秒)。"
  :group 'deskmate
  :type 'number)

(defcustom deskmate-process-min-seconds 3
  "この秒数以上続いたプロセスにだけ反応する。"
  :group 'deskmate
  :type 'number)

(defcustom deskmate-process-watch-names '("\\`git\\'" "\\`git<")
  "裏方扱いでも必ず反応するプロセス名の正規表現。"
  :group 'deskmate
  :type '(repeat regexp))

(defcustom deskmate-process-ignored-names
  '("lsp" "language-server" "eglot" "jsonrpc" "copilot" "mozc"
    "ispell" "aspell" "hunspell" "flymake" "flycheck")
  "無視するプロセス名の正規表現。"
  :group 'deskmate
  :type '(repeat regexp))

(defcustom deskmate-process-ignored-modes
  '(comint-mode term-mode eat-mode vterm-mode ghostel-mode)
  "このモードのバッファに付いたプロセス(シェルやREPL)は無視する。
`async-shell-command' の出力バッファは例外で、反応する。"
  :group 'deskmate
  :type '(repeat symbol))

(defun deskmate-process-match-p (name regexps)
  "NAMEがREGEXPSのどれかに当たれば非nil。"
  (seq-some (lambda (regexp) (string-match-p regexp name)) regexps))

(defun deskmate-process-watch-p (process)
  "PROCESSに反応すべきなら非nil。"
  (let* ((name (process-name process))
         (buffer (process-buffer process))
         (mode (and (buffer-live-p buffer)
                    (buffer-local-value 'major-mode buffer))))
    (and (eq (process-type process) 'real)
         ;; compile/grepはdeskmate本体の担当
         (not (and mode (provided-mode-derived-p mode 'compilation-mode)))
         (or (deskmate-process-match-p name deskmate-process-watch-names)
             (and
              ;; 終了時に確認しないプロセスは、ほぼパッケージの裏方
              (process-query-on-exit-flag process)
              (not (deskmate-process-match-p name deskmate-process-ignored-names))
              (or (null mode)
                  (provided-mode-derived-p mode 'shell-command-mode)
                  (not (apply #'provided-mode-derived-p mode
                              deskmate-process-ignored-modes))))))))

(cl-defstruct (deskmate-process-job (:constructor deskmate-process-make-job))
  start sentinel end result id)

(defvar deskmate-process-timer nil)
(defvar deskmate-process-source nil)
(defvar deskmate-process-jobs (make-hash-table :test #'eq))
(defvar deskmate-process-failures nil)

(defconst deskmate-process-constructors '(make-process start-process start-file-process))

(defun deskmate-process-result (process)
  (cond ((not (eq (process-status process) 'exit)) 'cancelled)
        ((zerop (process-exit-status process)) 'finished)
        (t 'failed)))

(defun deskmate-process-sentinel (process event)
  (let ((job (gethash process deskmate-process-jobs)))
    (when (and job (not (deskmate-process-job-end job)) (not (process-live-p process)))
      (setf (deskmate-process-job-end job) (float-time)
            (deskmate-process-job-result job) (deskmate-process-result process)))
    (when-let* ((sentinel (and job (deskmate-process-job-sentinel job))))
      (funcall sentinel process event))))

(defun deskmate-process-set-sentinel (original process sentinel)
  (let ((job (and (processp process) (gethash process deskmate-process-jobs)))
        (installed (funcall original process sentinel)))
    ;; nilで標準のセンチネルに戻す場合も、呼び出し側から見える値を保つ。
    (when job
      (setf (deskmate-process-job-sentinel job) installed)
      (funcall original process #'deskmate-process-sentinel))
    installed))

(defun deskmate-process-get-sentinel (original process)
  (let ((job (and (processp process) (gethash process deskmate-process-jobs))))
    (if job (deskmate-process-job-sentinel job) (funcall original process))))

(defun deskmate-process-track (process)
  (when (and (processp process)
             (eq (process-type process) 'real)
             (process-live-p process)
             (not (gethash process deskmate-process-jobs)))
    (let ((job (deskmate-process-make-job :start (float-time)
                                         :sentinel (process-sentinel process))))
      (set-process-sentinel process #'deskmate-process-sentinel)
      (puthash process job deskmate-process-jobs)))
  process)

(defun deskmate-process-forget (process job)
  (remhash process deskmate-process-jobs)
  (set-process-sentinel process (deskmate-process-job-sentinel job)))

(defun deskmate-process-tick ()
  (let ((now (float-time))
        working)
    (maphash
     (lambda (process job)
       (let* ((end (deskmate-process-job-end job))
              (id (deskmate-process-job-id job))
              (long-enough (>= (- (or end now) (deskmate-process-job-start job))
                               deskmate-process-min-seconds)))
         (when (and (not id) long-enough (deskmate-process-watch-p process))
           (setq id (symbol-name (gensym "process-")))
           (setf (deskmate-process-job-id job) id)
           (deskmate-emit-source deskmate-process-source 'started id))
         (cond
          (end
           (deskmate-process-forget process job)
           (when id
             (let ((result (deskmate-process-job-result job)))
               ;; deskmateは作業中より失敗を優先するので、全件が終わってから失敗を伝える。
               (if (eq result 'failed)
                   (push id deskmate-process-failures)
                 (deskmate-emit-source deskmate-process-source result id)))))
          (id (setq working t))
          (long-enough (deskmate-process-forget process job)))))
     deskmate-process-jobs)
    (unless working
      (dolist (id (nreverse deskmate-process-failures))
        (deskmate-emit-source deskmate-process-source 'failed id))
      (setq deskmate-process-failures nil))))

(defun deskmate-process-on ()
  (setq deskmate-process-source (deskmate-open-source "process"))
  ;; 作成時刻と終了通知を記録して、ポーリングの間だけで終わった仕事も拾う。
  (advice-add 'set-process-sentinel :around #'deskmate-process-set-sentinel)
  (advice-add 'process-sentinel :around #'deskmate-process-get-sentinel)
  (dolist (command deskmate-process-constructors)
    (advice-add command :filter-return #'deskmate-process-track))
  (setq deskmate-process-timer
        (run-at-time deskmate-process-interval deskmate-process-interval
                     #'deskmate-process-tick)))

(defun deskmate-process-off ()
  (when deskmate-process-timer
    (cancel-timer deskmate-process-timer)
    (setq deskmate-process-timer nil))
  (dolist (command deskmate-process-constructors)
    (advice-remove command #'deskmate-process-track))
  (maphash #'deskmate-process-forget deskmate-process-jobs)
  (advice-remove 'set-process-sentinel #'deskmate-process-set-sentinel)
  (advice-remove 'process-sentinel #'deskmate-process-get-sentinel)
  (setq deskmate-process-failures nil)
  (deskmate-close-source deskmate-process-source)
  (setq deskmate-process-source nil))

(deskmate-define-plugin 'process :on #'deskmate-process-on :off #'deskmate-process-off)

(provide 'deskmate-process)
