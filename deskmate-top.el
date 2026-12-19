;;; deskmate-top.el --- ペットのジョブと発話を一覧にする -*- lexical-binding: t; -*-

(require 'subr-x)
(require 'tabulated-list)
(require 'deskmate-jobs)

(defconst deskmate--top-buffer "*Pet Jobs*")
(defvar-local deskmate--top-timer nil)

(defun deskmate--top-line (text)
  (replace-regexp-in-string "[\r\n]+" " / " text))

(defun deskmate--top-stop-timer ()
  (when deskmate--top-timer
    (cancel-timer deskmate--top-timer)
    (setq deskmate--top-timer nil)))

(defun deskmate--top-auto-refresh (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (get-buffer-window buffer t)
          (deskmate--top-refresh)
        (deskmate--top-stop-timer)))))

(defun deskmate--top-start-timer ()
  (unless deskmate--top-timer
    (setq deskmate--top-timer
          (run-at-time 2 2 #'deskmate--top-auto-refresh (current-buffer)))))

(defun deskmate--top-sync (active)
  (when-let* ((buffer (get-buffer deskmate--top-buffer)))
    (with-current-buffer buffer
      (when (derived-mode-p 'deskmate--top-mode)
        (deskmate--top-refresh)
        (if (and active (get-buffer-window buffer t))
            (deskmate--top-start-timer)
          (deskmate--top-stop-timer))))))

(defun deskmate--top-reason (job)
  (or (deskmate--job-reason job)
      (deskmate--job-quarantine job)
      deskmate--jobs-stop-reason))

(defun deskmate--top-row (job now running waiting)
  (let* ((name (deskmate--job-name job))
         (priority (deskmate--job-priority job))
         (reason (deskmate--top-reason job))
         (entry (cl-find name waiting :key #'deskmate--entry-name))
         (wait (and entry (max 0 (- now (deskmate--entry-queued entry)))))
         (late (and wait (> priority 0) (> wait (deskmate--job-every job))))
         (completed (deskmate--job-completed job))
         (failures (car (gethash name deskmate--watchdog-job-failures)))
         (value (assq name deskmate--job-values)))
    (list name
          (vector (if late (propertize (format "⚠ %s" name) 'face 'warning) (format "%s" name))
                  (number-to-string priority)
                  (cond (reason "停止") ((eq name running) "実行中") (entry "待ち") (t "定期待機"))
                  (if wait (format "%.1f秒" wait) "—")
                  (number-to-string (deskmate--job-runs job))
                  (number-to-string (gethash name (deskmate--queue-skipped deskmate--job-queue) 0))
                  (number-to-string (or failures 0))
                  (if (> completed 0) (format "%.1f秒" (/ (deskmate--job-elapsed job) completed)) "—")
                  (if value
                      (let ((print-escape-newlines t) (print-circle t))
                        (prin1-to-string (cdr value)))
                    "—")
                  (if reason (deskmate--top-line reason) "")))))

(defun deskmate--top-refresh ()
  "ジョブと発話の一覧を更新する。"
  (interactive)
  (let* ((history (text-property-any (point-min) (point-max) 'deskmate--top-history t))
         (history-line (and history (>= (point) history) (count-lines history (line-beginning-position))))
         (column (current-column))
         (now (float-time))
         (active (and deskmate--job-queue (deskmate--queue-current deskmate--job-queue)))
         (running (and active (deskmate--entry-name active)))
         (waiting (and deskmate--job-queue (deskmate--queue-waiting deskmate--job-queue)))
         (jobs (and deskmate--jobs (hash-table-values deskmate--jobs))))
    (setq jobs
          (sort jobs (lambda (a b)
                       (let ((pa (deskmate--job-priority a)) (pb (deskmate--job-priority b)))
                         (if (= pa pb)
                             (string-lessp (format "%s" (deskmate--job-name a))
                                           (format "%s" (deskmate--job-name b)))
                           (> pa pb))))))
    (setq tabulated-list-entries
          (mapcar (lambda (job) (deskmate--top-row job now running waiting)) jobs)
          mode-line-process
          (format "  待ち %d   実行中 %s   直近1時間の稼働率 %.1f%%%%"
                  (deskmate--jobs-waiting) (or running "—") (deskmate--jobs-busy-percent now)))
    (force-mode-line-update)
    (tabulated-list-print t)
    (let ((history-start (point-max)))
      (save-excursion
        (let ((inhibit-read-only t))
          (goto-char history-start)
          (insert "\n" (propertize "最近の発話" 'face 'bold) "\n")
          (dolist (spoken deskmate--speech-history)
            (pcase-let ((`(,time ,priority ,_state ,text) spoken))
              (insert (format "%s  %2d  %s\n" (format-time-string "%H:%M:%S" time)
                              priority (deskmate--top-line text)))))
          (put-text-property history-start (point) 'deskmate--top-history t)))
      (when history-line
        (goto-char history-start)
        (forward-line history-line)
        (move-to-column column)))
    (set-buffer-modified-p nil)))

(defun deskmate--top-run-at-point ()
  "行のジョブをすぐに行列へ入れる。"
  (interactive)
  (let* ((name (tabulated-list-get-id))
         (job (and name deskmate--jobs (gethash name deskmate--jobs))))
    (unless job (user-error "ジョブの行を選んでください"))
    (when-let* ((reason (deskmate--top-reason job)))
      (user-error "%s: %s" name reason))
    (deskmate--job-enqueue job)
    (deskmate--top-refresh)))

(defun deskmate--top-quit ()
  "一覧を閉じて更新タイマーを止める。"
  (interactive)
  (quit-window t))

(defvar-keymap deskmate--top-mode-map
  :parent tabulated-list-mode-map
  "g" #'deskmate--top-refresh
  "q" #'deskmate--top-quit
  "r" #'deskmate--top-run-at-point)

(define-derived-mode deskmate--top-mode tabulated-list-mode "ペットジョブ"
  "ペットのバックグラウンドジョブを表示する。"
  (setq tabulated-list-format
        [("ジョブ" 16 nil) ("優先度" 7 nil) ("状態" 9 nil) ("待ち時間" 9 nil)
         ("実行" 6 nil) ("飛ばし" 7 nil) ("失敗" 6 nil) ("平均時間" 9 nil)
         ("最後の値" 20 nil) ("停止理由" 20 nil)]
        truncate-lines t
        revert-buffer-function (lambda (&rest _) (deskmate--top-refresh)))
  (buffer-disable-undo)
  (tabulated-list-init-header)
  (add-hook 'kill-buffer-hook #'deskmate--top-stop-timer nil t)
  (add-hook 'change-major-mode-hook #'deskmate--top-stop-timer nil t))

(defun deskmate-top ()
  "ペットのジョブの一覧を開く。"
  (interactive)
  (pop-to-buffer (get-buffer-create deskmate--top-buffer))
  (unless (derived-mode-p 'deskmate--top-mode)
    (deskmate--top-mode))
  (deskmate--top-refresh)
  (deskmate--top-start-timer))

(add-hook 'deskmate-plugin-state-functions #'deskmate--top-sync)

(provide 'deskmate-top)
