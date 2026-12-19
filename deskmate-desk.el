;;; deskmate-desk.el --- ペットの隣にPCの状態を表示する -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'deskmate-core)
(require 'deskmate-desk-draw)
(require 'deskmate-jobs)

(declare-function deskmate-system-cpu-sample "deskmate-job-system")
(declare-function deskmate-system-cpu-percent "deskmate-job-system")
(declare-function deskmate-system-mem-free "deskmate-job-system")
(declare-function deskmate-system-temp "deskmate-job-system")

(let ((deskmate--job-definitions (make-hash-table :test #'eq)))
  (require 'deskmate-job-system))

(cl-defstruct (deskmate--desk-model (:constructor deskmate--desk-make-model))
  (speed 0) (frame-base 0) motion-at candidate candidate-at
  heat-at (sweat 0) sweat-at alert-at
  (count 0) (papers 0) lower-level lower-at full-at drop-at
  next animated)

(defun deskmate--desk-speed (cpu)
  (cond ((>= cpu 80) 100) ((>= cpu 50) 150) ((>= cpu 20) 250) (t 0)))

(defun deskmate--desk-motion (model now cpu)
  (let ((speed (deskmate--desk-speed cpu))
        (previous (deskmate--desk-model-speed model)))
    (unless (deskmate--desk-model-motion-at model)
      (setf (deskmate--desk-model-motion-at model) now))
    (cond
     ((= speed previous)
      (setf (deskmate--desk-model-candidate-at model) nil))
     ((or (not (deskmate--desk-model-candidate-at model))
          (/= speed (deskmate--desk-model-candidate model)))
      (setf (deskmate--desk-model-candidate model) speed
            (deskmate--desk-model-candidate-at model) now))
     ((>= (- now (deskmate--desk-model-candidate-at model)) 5000)
      (setf (deskmate--desk-model-frame-base model)
            (if (and (> previous 0) (> speed 0))
                (mod (+ (deskmate--desk-model-frame-base model)
                        (/ (- now (deskmate--desk-model-motion-at model)) previous)) 4)
              0)
            (deskmate--desk-model-speed model) speed
            (deskmate--desk-model-motion-at model) now
            (deskmate--desk-model-candidate-at model) nil)))))

(defun deskmate--desk-paper-level (count)
  (cond ((>= count 10) 4) ((>= count 6) 3) ((>= count 3) 2) ((> count 0) 1) (t 0)))

(defun deskmate--desk-update-papers (model now count)
  (let ((level (deskmate--desk-paper-level count))
        (shown (deskmate--desk-model-papers model)))
    (when (> count (deskmate--desk-model-count model))
      (setf (deskmate--desk-model-drop-at model) now))
    (setf (deskmate--desk-model-count model) count)
    (cond
     ((>= level shown)
      (setf (deskmate--desk-model-papers model) level
            (deskmate--desk-model-lower-at model) nil))
     ((or (not (deskmate--desk-model-lower-at model))
          (/= level (deskmate--desk-model-lower-level model)))
      (setf (deskmate--desk-model-lower-level model) level
            (deskmate--desk-model-lower-at model) now))
     ((>= (- now (deskmate--desk-model-lower-at model)) 10000)
      (setf (deskmate--desk-model-papers model) level
            (deskmate--desk-model-lower-at model) nil)))
    (setf (deskmate--desk-model-full-at model)
          (when (= 4 (deskmate--desk-model-papers model))
            (or (deskmate--desk-model-full-at model) (+ now 6000))))))

(defun deskmate--desk-phase (now start step frames &optional repeat)
  ;; 値はコマと次の更新時刻。周期の途中に動かない区間があれば、次の周期まで待つ。
  (when start
    (if (< now start)
        (cons nil start)
      (let* ((cycle (if repeat (+ start (* (/ (- now start) repeat) repeat)) start))
             (index (/ (- now cycle) step)))
        (cond
         ((< index frames) (cons index (+ cycle (* (1+ index) step))))
         (repeat (cons nil (+ cycle repeat))))))))

(defun deskmate--desk-state (model now values)
  "ミリ秒の時刻NOWと測定値VALUESから、MODELを更新して描画用の状態を返す。"
  (let* ((cpu (or (plist-get values :cpu) 0))
         (temp (plist-get values :temp))
         (mem-free (plist-get values :mem-free))
         (mode (or (plist-get values :mode) 'ok))
         (count (+ (or (plist-get values :waiting) 0) (length (plist-get values :alerts)))))
    (deskmate--desk-motion model now cpu)
    (deskmate--desk-update-papers model now count)
    (setf (deskmate--desk-model-heat-at model)
          (when temp
            (if (deskmate--desk-model-heat-at model)
                (and (>= temp 77) (deskmate--desk-model-heat-at model))
              (and (>= temp 80) now)))
          (deskmate--desk-model-alert-at model)
          (and (eq mode 'alert) (or (deskmate--desk-model-alert-at model) now)))
    (let* ((speed (deskmate--desk-model-speed model))
           (running (> speed 0))
           (motion-at (deskmate--desk-model-motion-at model))
           (sweat (cond ((and running (>= cpu 80)) 3) ((and running (>= cpu 60)) 1) (t 0))))
      (unless (= sweat (deskmate--desk-model-sweat model))
        (setf (deskmate--desk-model-sweat model) sweat
              (deskmate--desk-model-sweat-at model) (and (> sweat 0) now)))
      (let* ((wheel (and running (deskmate--desk-phase now motion-at speed 4 (* speed 4))))
             (zzz (and (not running) (deskmate--desk-phase now (+ motion-at 10000) 400 5 10000)))
             (drops (deskmate--desk-phase now (deskmate--desk-model-sweat-at model) 200 5 1000))
             (heat (deskmate--desk-phase now (deskmate--desk-model-heat-at model) 200 8 1600))
             (blink (deskmate--desk-phase now (deskmate--desk-model-alert-at model) 800 2 1600))
             (drop (deskmate--desk-phase now (deskmate--desk-model-drop-at model) 100 6))
             (tilt (deskmate--desk-phase now (deskmate--desk-model-full-at model) 250 3 6000))
             (phases (list wheel zzz drops heat blink drop tilt))
             (candidate (deskmate--desk-model-candidate-at model))
             (lower (deskmate--desk-model-lower-at model))
             (deadlines (delq nil (append (mapcar #'cdr phases)
                                          (list (and candidate (+ candidate 5000))
                                                (and lower (+ lower 10000)))))))
        (setf (deskmate--desk-model-next model) (and deadlines (apply #'min deadlines))
              (deskmate--desk-model-animated model) (cl-some #'car phases))
        (list :mode mode :blink (eq (car blink) 1)
              :running running :frame (mod (+ (deskmate--desk-model-frame-base model)
                                             (or (car wheel) 0)) 4)
              :zzz (if (car zzz) (min 3 (1+ (car zzz))) 0)
              :sweat sweat :sweat-step (or (car drops) 0)
              :memory (and mem-free (- 100 mem-free)) :heat (car heat)
              :papers (deskmate--desk-model-papers model)
              :tilt (if (car tilt) (aref [4 -3 1] (car tilt)) 0) :drop (car drop))))))

(defvar deskmate--desk-sample nil)
(defvar deskmate--desk-sample-due nil)
(defvar deskmate--desk-previous-cpu nil)

(defun deskmate--desk-measure (now)
  (when (or (not deskmate--desk-sample-due) (>= now deskmate--desk-sample-due))
    (let ((sample (deskmate-system-cpu-sample))
          (due (or deskmate--desk-sample-due now)))
      (setq deskmate--desk-sample
            (list :cpu (deskmate-system-cpu-percent deskmate--desk-previous-cpu sample)
                  :mem-free (deskmate-system-mem-free) :temp (deskmate-system-temp))
            deskmate--desk-sample-due (+ due (* 3000 (1+ (/ (- now due) 3000)))))
      (when sample (setq deskmate--desk-previous-cpu sample))))
  deskmate--desk-sample)

(declare-function deskmate-top "deskmate-top")
(autoload 'deskmate-top "deskmate-top" nil t)

(defvar deskmate--desk-active nil)
(defvar deskmate--desk-enabled t)
(defvar deskmate--desk-timer nil)
(defvar deskmate--desk-frame nil)
(defvar deskmate--desk-buffer nil)
(defvar deskmate--desk-position nil)
(defvar deskmate--desk-model nil)
(defvar deskmate--desk-drawn-state nil)

(defconst deskmate--desk-padding
  '((internal-border-width . 0) (child-frame-border-width . 0) (scroll-bar-width . 0)
    (right-divider-width . 0) (bottom-divider-width . 0)
    (left-fringe . 0) (right-fringe . 0)))

(defconst deskmate--desk-frame-parameters
  (append deskmate--desk-padding
          '((minibuffer . nil) (undecorated . t) (no-accept-focus . t)
            (no-focus-on-map . t) (no-other-frame . t) (skip-taskbar . t)
            (desktop-dont-save . t) (visibility . nil) (border-width . 0)
            (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
            (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
            (min-width . 1) (min-height . 1))))

(defun deskmate-desk-clean-frame ()
  "Restore the desk frame padding."
  (when (frame-live-p deskmate--desk-frame)
    (modify-frame-parameters deskmate--desk-frame deskmate--desk-padding)))

(defun deskmate--desk-pet-frame ()
  (cl-find-if
   (lambda (frame)
     (when-let* ((parent (frame-parent frame)))
       (and (eq (frame-visible-p parent) t) (eq (frame-visible-p frame) t)
            (eq (buffer-local-value 'major-mode (window-buffer (frame-root-window frame)))
                'deskmate-view-mode))))
   (frame-list)))

(defun deskmate--desk-fit (left top width height parent-width parent-height)
  (let ((y (- (+ top height) deskmate-desk-height))
        (before (- left deskmate-desk-width))
        (after (+ left width)))
    (when (and (>= y 0) (<= (+ y deskmate-desk-height) parent-height))
      (cond ((and (>= before 0) (<= left parent-width)) (cons before y))
            ((and (>= after 0) (<= (+ after deskmate-desk-width) parent-width))
             (cons after y))))))

(defun deskmate--desk-place (pet parent)
  (let ((left (frame-parameter pet 'left)) (top (frame-parameter pet 'top)))
    (when (and (numberp left) (numberp top))
      (deskmate--desk-fit left top (frame-pixel-width pet) (frame-pixel-height pet)
                        (frame-native-width parent) (frame-native-height parent)))))

(defun deskmate--desk-open-top ()
  "机の親フレームでジョブの一覧を開く。"
  (interactive)
  (when-let* (((frame-live-p deskmate--desk-frame))
              (parent (frame-parent deskmate--desk-frame)))
    (select-frame-set-input-focus parent)
	(deskmate-top)
	))

(defvar-keymap deskmate-desk-view-mode-map
  :parent special-mode-map
  "<down-mouse-1>" #'ignore
  "<mouse-1>" #'deskmate--desk-open-top)

(define-derived-mode deskmate-desk-view-mode special-mode "机"
  "PCの状態を描いた画像を表示する。"
  (setq-local mode-line-format nil
              header-line-format nil
              tab-line-format nil
              cursor-type nil
              cursor-in-non-selected-windows nil
              truncate-lines t
              line-spacing 0
              show-trailing-whitespace nil
              global-hl-line-mode nil)
  (display-line-numbers-mode -1)
  (buffer-disable-undo))

(defun deskmate--desk-new-frame (parent buffer)
  (let ((frame-resize-pixelwise t))
    (save-selected-window
      (let ((frame (make-frame `((parent-frame . ,parent)
                                 (terminal . ,(frame-terminal parent))
                                 ,@deskmate--desk-frame-parameters)))
            ready)
        (unwind-protect
            (let ((window (frame-root-window frame)))
              (modify-frame-parameters frame deskmate--desk-padding)
              (set-window-buffer window buffer)
              (set-window-fringes window 0 0 nil t)
              (set-window-margins window 0 0)
              (set-window-parameter window 'no-other-window t)
              (set-window-parameter window 'no-delete-other-windows t)
              (set-window-dedicated-p window t)
              (set-frame-size frame deskmate-desk-width deskmate-desk-height t)
              (setq ready t)
              frame)
          (unless ready (delete-frame frame)))))))

(defun deskmate--desk-delete-view ()
  (when (frame-live-p deskmate--desk-frame)
    (delete-frame deskmate--desk-frame))
  (when (buffer-live-p deskmate--desk-buffer)
    (kill-buffer deskmate--desk-buffer))
  (setq deskmate--desk-frame nil deskmate--desk-buffer nil
        deskmate--desk-drawn-state nil deskmate--desk-position nil))

(defun deskmate--desk-ensure-view (parent)
  (unless (and (frame-live-p deskmate--desk-frame) (buffer-live-p deskmate--desk-buffer)
               (eq parent (frame-parent deskmate--desk-frame)))
    (deskmate--desk-delete-view)
    (setq deskmate--desk-buffer (generate-new-buffer " *Pet Desk*"))
    (with-current-buffer deskmate--desk-buffer
      (deskmate-desk-view-mode))
    (setq deskmate--desk-frame (deskmate--desk-new-frame parent deskmate--desk-buffer))))

(defun deskmate--desk-render (state)
  (if (equal state deskmate--desk-drawn-state)
      t
    (when-let* ((image (deskmate-desk-draw state)))
      (with-current-buffer deskmate--desk-buffer
        (let ((inhibit-read-only t)
              (old (get-text-property (point-min) 'display)))
          (erase-buffer)
          (insert (propertize " " 'display image))
		  (goto-char (point-min))
          (when old (image-flush old deskmate--desk-frame))))
	  (when (frame-live-p deskmate--desk-frame)
		(let ((window (frame-root-window deskmate--desk-frame)))
		  (set-window-point window (point-min))
		  (set-window-hscroll window 0)))
      (setq deskmate--desk-drawn-state state)
      t)))

(defun deskmate--desk-show (position)
  (unless (equal position deskmate--desk-position)
    (set-frame-position deskmate--desk-frame (car position) (cdr position))
    (setq deskmate--desk-position position))
  (unless (eq (frame-visible-p deskmate--desk-frame) t)
    (save-selected-window (make-frame-visible deskmate--desk-frame))))

(defun deskmate--desk-hide ()
  (when (and (frame-live-p deskmate--desk-frame) (frame-visible-p deskmate--desk-frame))
    (make-frame-invisible deskmate--desk-frame t))
  (setq deskmate--desk-model nil deskmate--desk-sample nil
        deskmate--desk-sample-due nil deskmate--desk-previous-cpu nil))

(defun deskmate--desk-delay (now)
  (let* ((step (deskmate--desk-model-next deskmate--desk-model))
         (deadline (min (+ now 1000) deskmate--desk-sample-due (or step (+ now 1000)))))
    (if (deskmate--desk-model-animated deskmate--desk-model)
        (max 1 (- deadline now))
      1000)))

(defun deskmate--desk-tick ()
  (setq deskmate--desk-timer nil)
  (when (and deskmate--desk-active deskmate--desk-enabled)
    (let ((delay 1000))
      (condition-case nil
          (if-let* ((pet (deskmate--desk-pet-frame))
                    (parent (frame-parent pet))
                    (position (deskmate--desk-place pet parent)))
              (progn
                (deskmate--desk-ensure-view parent)
                (unless deskmate--desk-model
                  (setq deskmate--desk-model (deskmate--desk-make-model)))
                (let* ((now (round (* 1000 (float-time))))
                       (values (append (deskmate--desk-measure now) (deskmate-status)))
                       (state (deskmate--desk-state deskmate--desk-model now values)))
                  (if (deskmate--desk-render state)
                      (progn
                        (deskmate--desk-show position)
                        (setq delay (deskmate--desk-delay now)))
                    (setq delay nil)
                    (deskmate--desk-stop))))
            (deskmate--desk-hide))
        (error (setq delay nil) (deskmate--desk-stop)))
      (when (and delay deskmate--desk-active deskmate--desk-enabled)
        (setq deskmate--desk-timer (run-at-time (/ delay 1000.0) nil #'deskmate--desk-tick))))))

(defun deskmate--desk-start ()
  (when (and deskmate--desk-active deskmate--desk-enabled (not deskmate--desk-timer)
             (deskmate-desk-available-p))
    (deskmate--desk-tick)))

(defun deskmate--desk-stop ()
  (when deskmate--desk-timer
    (cancel-timer deskmate--desk-timer)
    (setq deskmate--desk-timer nil))
  (deskmate--desk-hide)
  (deskmate--desk-delete-view))

(defun deskmate--desk-on ()
  (setq deskmate--desk-active t)
  (deskmate--desk-start))

(defun deskmate--desk-off ()
  (setq deskmate--desk-active nil)
  (deskmate--desk-stop))

(defun deskmate-desk ()
  "ペットの隣にある机の表示を切り替える。"
  (interactive)
  (setq deskmate--desk-enabled (not deskmate--desk-enabled))
  (if deskmate--desk-enabled (deskmate--desk-start) (deskmate--desk-stop)))

(deskmate-define-plugin 'desk :on #'deskmate--desk-on :off #'deskmate--desk-off)

(provide 'deskmate-desk)
