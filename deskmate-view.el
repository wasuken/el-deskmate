;;; deskmate-view.el --- Companion display and animations -*- lexical-binding: t; -*-

;; Portions derived from elpet (MIT), https://github.com/vritser/elpet

(require 'cl-lib)
(require 'image)
(require 'compile)
(require 'svg)
(require 'subr-x)
(require 'seq)
(require 'json)
(require 'deskmate-core)
(require 'deskmate-assets)
(require 'deskmate-render)
(require 'deskmate-bubble)
(require 'deskmate-persist)
(require 'deskmate-compilation)
(declare-function image-size "image" (spec &optional pixels frame))
(declare-function deskmate-mode "deskmate" (&optional arg))
(defvar deskmate--last-display-error nil)

;; Update the existing map as well when reloading the package.
(let ((map deskmate-view-mode-map))
  (define-key map (kbd "q") #'deskmate-stop)
  (define-key map (kbd "SPC") #'deskmate-pet)
  (define-key map (kbd "a") #'deskmate-play)
  (define-key map (kbd "n") #'deskmate-random-action)
  (define-key map (kbd "h") #'deskmate-history)
  (define-key map (kbd "r") #'deskmate-reset-position)
  (dolist (event '(down-mouse-1 double-down-mouse-1 triple-down-mouse-1))
    (define-key map (vector event) #'deskmate-drag))
  (define-key map [drag-mouse-1] #'ignore)
  (define-key map [mouse-1] #'deskmate-pet)
  (define-key map [double-mouse-1] #'deskmate-random-action)
  (define-key map [triple-mouse-1] #'deskmate-random-action)
  (define-key map [mouse-3] #'deskmate-menu)
  map)

(define-derived-mode deskmate-view-mode special-mode "Pet"
  "Pet buffer: click or SPC to pet; double-click or n for a new action."
  (setq-local cursor-type nil
              mode-line-format nil
              header-line-format nil
              truncate-lines t
              line-spacing 0
              display-line-numbers nil
              show-trailing-whitespace nil
              left-fringe-width 0
              right-fringe-width 0)
  (add-hook 'kill-buffer-hook #'deskmate-stop nil t))

(defun deskmate--asset (name)
  "Return the current pack's file for animation NAME."
  (or (and deskmate--pack
           (when-let* ((action (gethash name (deskmate-pack-index deskmate--pack))))
             (plist-get action :file)))
      (and deskmate--pack (equal name "__fallback__")
           (deskmate-pack-fallback deskmate--pack))
      (expand-file-name (concat name ".gif") deskmate-assets-directory)))

(defun deskmate--choose (state)
  "Choose a weighted available STATE action, avoiding immediate repetition."
  (if deskmate--pack
      (let ((choice (deskmate--weighted-choice
                     (deskmate--pack-actions deskmate--pack state)
                     deskmate--animation)))
        (if choice (plist-get choice :name) "__fallback__"))
    (let* ((pool (cl-remove-if-not
                  (lambda (name) (file-readable-p (deskmate--asset name)))
                  (or (cdr (assq state deskmate--animations))
                      (cdr (assq 'idle deskmate--animations)))))
           (choices (or (remove deskmate--animation pool) pool)))
      (unless choices
        (user-error "No GIF for %s in %s" state deskmate-assets-directory))
      (nth (random (length choices)) choices))))

(defun deskmate--stop-image ()
  "Cancel the current animation timer and release its image."
  (when deskmate--image
    (let ((timer (image-animate-timer deskmate--image)))
      (when timer (cancel-timer timer)))
    (setq deskmate--image nil)))

(defun deskmate--pause-animation ()
  "Pause the current image without discarding its frame."
  (when deskmate--image
    (when-let* ((timer (image-animate-timer deskmate--image))) (cancel-timer timer))))

(defun deskmate--animation-loop-p ()
  "Return the current action's loop rule, defaulting to looping."
  (if-let* ((pack deskmate--pack)
            (action (gethash deskmate--animation (deskmate-pack-index pack))))
      (plist-get action :loop)
    t))

(defun deskmate--animation-ended-p ()
  "Return non-nil after the last frame of a non-looping action."
  (and deskmate--image (not (deskmate--animation-loop-p))
       (eq (plist-get (cdr deskmate--image) :type) 'gif)
       (not (image-animate-timer deskmate--image))
       (when-let* ((multi (image-multi-frame-p deskmate--image)))
         (>= (image-current-frame deskmate--image) (1- (car multi))))))

(defun deskmate--resume-animation ()
  "Resume a visible GIF unless reduced motion is enabled."
  (when (and deskmate--image (not deskmate-reduced-motion)
             (eq (plist-get (cdr deskmate--image) :type) 'gif)
             (not (image-animate-timer deskmate--image))
             (not (deskmate--animation-ended-p)))
    (with-current-buffer deskmate--buffer
      (image-animate deskmate--image (or (image-current-frame deskmate--image) 0)
                     (deskmate--animation-loop-p)))))

(defun deskmate--crop (name)
  "Return verified, well-formed crop metadata for NAME, or nil."
  (when deskmate-trim-transparent-margins
    (unless deskmate--crop-data
      (setq deskmate--crop-data
            (deskmate--read-crops
             (if deskmate--pack (deskmate-pack-crops deskmate--pack)
               deskmate-crops-file))))
    (let* ((entry (gethash name deskmate--crop-data))
           (size (and (hash-table-p entry) (gethash "size" entry)))
           (box (and (hash-table-p entry) (gethash "box" entry))))
      (when (and (proper-list-p size) (proper-list-p box)
                 (= (length size) 2) (= (length box) 4)
                 (cl-every (lambda (n) (and (integerp n) (> n 0))) size)
                 (cl-every (lambda (n) (and (integerp n) (>= n 0))) box)
                 (> (nth 2 box) 0) (> (nth 3 box) 0)
                 (<= (+ (nth 0 box) (nth 2 box)) (car size))
                 (<= (+ (nth 1 box) (nth 3 box)) (cadr size))
                 (equal (gethash "sha256" entry)
                        (with-temp-buffer
                          (set-buffer-multibyte nil)
                          (insert-file-contents-literally (deskmate--asset name))
                          (secure-hash 'sha256 (current-buffer)))))
        entry))))

(defun deskmate--resize ()
  "Fit the child frame to the speech bubble and current animation."
  (when (frame-live-p deskmate--frame)
    ;; With no right fringe, redisplay reserves a character column for
    ;; end-of-line/truncation glyphs, even when the cursor is hidden.
    ;; Keep that column outside the image canvas or its right edge is cut.
    (let ((frame-resize-pixelwise t))
      (set-frame-size deskmate--frame
                      (+ (or deskmate--display-width deskmate-width)
                         (frame-char-width deskmate--frame))
                      (+ deskmate--bubble-height
                         (or deskmate--sprite-height
                             (ceiling (cdr (image-size deskmate--image t))))
                         (frame-char-height deskmate--frame)) t))
    (deskmate--position)))

(defun deskmate--play (state &optional name)
  "Display STATE using NAME, with static and missing-asset fallbacks."
  (let* ((name (or name (deskmate--choose state)))
         (message (and (deskmate--resolve nil)
                       (deskmate--best-message deskmate--default-instance (deskmate--now))))
         (text (or (plist-get message :text) (alist-get state deskmate-labels) "陪着你"))
         (file (deskmate--asset name))
         (image (if (equal (downcase (or (file-name-extension file) "")) "gif")
                    (create-image file 'gif nil :width deskmate-width :ascent 'center :scale 1)
                  (create-image file nil nil :width deskmate-width :ascent 'center :scale 1))))
    (unless image (error "Unable to load animation %s" name))
    (deskmate--stop-image)
    (setq deskmate--bubble-format (plist-get message :format))
    (deskmate--layout name text)
    (unless message (deskmate--record-status text))
    (setq deskmate--state state deskmate--animation name deskmate--image image
          deskmate--text text deskmate--bubble-action (plist-get message :action)
          deskmate--dirty nil
          deskmate--next-action (+ (deskmate--now) deskmate-action-duration))
    (deskmate--draw)
    (when (and (not deskmate-reduced-motion)
               (or (null deskmate--default-instance) (deskmate--display-visible-p))
               (eq (plist-get (cdr image) :type) 'gif))
      (deskmate--resume-animation))))

(defcustom deskmate-after-draw-functions nil
  "Functions called with the child frame after each redraw."
  :group 'deskmate :type 'hook)

(defun deskmate--draw ()
  "Redraw the current bubble and image without restarting animation."
  (when (buffer-live-p deskmate--buffer)
    (deskmate--layout deskmate--animation deskmate--text)
    (with-current-buffer deskmate--buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (deskmate--insert-bubble deskmate--text)
        (let ((bubble-end (point))
              (padding (/ (- deskmate--display-width deskmate--sprite-width) 2)))
          (when (> padding 0)
            (insert (propertize " " 'display `(space :width (,padding)))))
          (insert-image deskmate--image deskmate--animation nil deskmate--image-slice)
          (add-text-properties (point-min) (point-max)
                               (list 'keymap deskmate-view-mode-map 'mouse-face nil 'help-echo nil))
          (add-text-properties
           (point-min) bubble-end
           (list 'keymap deskmate-bubble-mode-map
                 'help-echo
                 (format "Scroll to read (lines %d–%d of %d). %s"
                         (1+ deskmate--bubble-offset)
                         (+ deskmate--bubble-offset (length deskmate--bubble-lines))
                         (length deskmate--bubble-all-lines)
                         (if deskmate--bubble-action "Click to run the associated command."
                           "Click to pet.")))))
        (goto-char (point-min))))
    (deskmate--resize))
  (run-hook-with-args 'deskmate-after-draw-functions deskmate--frame))

(defun deskmate--effective-state (now idle-seconds)
  "Resolve the state at NOW given IDLE-SECONDS of user inactivity."
  (if (deskmate--resolve nil)
      (deskmate--reduce deskmate--default-instance now idle-seconds deskmate-sleep-delay)
    ;; Keep the internal helper usable by existing callers and baseline tests.
    (when (and deskmate--override (<= (cdr deskmate--override) now))
      (setq deskmate--override nil))
    (cond (deskmate--override (car deskmate--override))
          ((and deskmate-follow-compilation deskmate--compilations) 'working)
          ((>= idle-seconds deskmate-sleep-delay) 'sleeping) (t 'idle))))

(defun deskmate--position ()
  "Place the pet inside a text area, keeping mode lines unobstructed."
  (when (and (frame-live-p deskmate--frame) (frame-live-p deskmate--parent))
    (let* ((window (deskmate--docking-window))
           (width (frame-pixel-width deskmate--frame))
           (height (frame-pixel-height deskmate--frame))
           (areas (mapcar #'window-inside-pixel-edges (window-list deskmate--parent 'nomini)))
           (restored (and (not deskmate--manual-position) deskmate--position-data
                          (deskmate--restore-position deskmate--position-data areas width height)))
           (position
            (if (or deskmate--manual-position restored)
                (deskmate--nearest-position
                 (or deskmate--manual-position restored) areas width height)
              (deskmate--fit-position (window-inside-pixel-edges window)
                                       width height))))
      (if (not position)
          ;; Do not cover another window's mode line when the pane is tiny.
          (progn (make-frame-invisible deskmate--frame t) (deskmate--pause-animation))
        (set-frame-position deskmate--frame (car position) (cdr position))
        (when (and (not deskmate--hidden) (eq (frame-visible-p deskmate--parent) t)
                   (not (frame-visible-p deskmate--frame)))
          (save-selected-window (make-frame-visible deskmate--frame)))
        (unless deskmate--hidden (deskmate--resume-animation))))))

(defun deskmate--fit-position (edges width height)
  "Fit WIDTH by HEIGHT inside text-area EDGES, or return nil if too small."
  (pcase-let ((`(,left ,top ,right ,bottom) edges))
    (when (and (<= width (- right left)) (<= height (- bottom top)))
      (cons (max left (- right width deskmate-margin))
            (max top (- bottom height deskmate-margin))))))

(defun deskmate--window-size-change (frame)
  "Reposition immediately when the parent FRAME's window layout changes."
  (deskmate--with-default
   (when (and deskmate-mode (eq frame deskmate--parent))
     (deskmate--queue-refresh)
     (when deskmate--position-data (setq deskmate--manual-position nil))
     (deskmate--position))))

(defun deskmate--nearest-position (desired areas width height)
  "Clamp DESIRED to the nearest of text AREAS fitting WIDTH and HEIGHT."
  (let (best distance)
    (dolist (edges areas best)
      (pcase-let ((`(,left ,top ,right ,bottom) edges))
        (when (and (<= width (- right left)) (<= height (- bottom top)))
          (let* ((x (max left (min (car desired) (- right width))))
                 (y (max top (min (cdr desired) (- bottom height))))
                 (d (+ (expt (- x (car desired)) 2)
                       (expt (- y (cdr desired)) 2))))
            (when (or (null distance) (< d distance))
              (setq best (cons x y) distance d))))))))

(defun deskmate-drag (event)
  "Drag the floating pet with mouse EVENT, or handle a stationary click.
Screen pixel coordinates avoid a changing origin as the child moves.
Side-window mode uses normal click bindings and cannot be dragged."
  (interactive "e")
  (deskmate--with-default
   (when (frame-live-p deskmate--frame)
     (let ((start (mouse-absolute-pixel-position))
           (origin (cons (frame-parameter deskmate--frame 'left)
                         (frame-parameter deskmate--frame 'top)))
           (deskmate--dragging t)
           moved done next)
       (when (and (numberp (car start)) (numberp (cdr start)))
         (track-mouse
           (while (not done)
             (setq next (read-event))
             (cond
              ((or (eq (car-safe next) 'mouse-movement)
                   (and (consp next) (eq (event-basic-type next) 'mouse-1)))
               (let ((point (mouse-absolute-pixel-position)))
                 (when (and (numberp (car point)) (numberp (cdr point))
                            (frame-live-p deskmate--frame))
                   (let ((dx (- (car point) (car start)))
                         (dy (- (cdr point) (cdr start))))
                     ;; Small hand movements still count as clicks.
                     (when (or moved (>= (+ (* dx dx) (* dy dy)) 16))
                       (setq moved t
                             deskmate--manual-position
                             (cons (+ (car origin) dx) (+ (cdr origin) dy)))
                       (deskmate--position)))))
               (unless (eq (car-safe next) 'mouse-movement)
                 (setq done t)
                 (unless moved
                   (if (or (memq 'double (event-modifiers event))
                           (memq 'triple (event-modifiers event)))
                       (deskmate-random-action)
                     (funcall (or deskmate--click-action #'deskmate-pet))))))
              ;; Crossing frames must not change the editing window.
              ((eq (car-safe next) 'switch-frame))
              (t
               (setq done t)
               (push next unread-command-events))))))))
   (deskmate--save-position)))

(defun deskmate-reset-position ()
  "Return the pet to automatic docking and forget its saved position."
  (interactive)
  (deskmate--with-default
   (setq deskmate--manual-position nil deskmate--position-data nil)
   (deskmate--position)
   (deskmate--save-preferences)))

(defun deskmate--queue-refresh ()
  "Coalesce view changes into one guarded refresh on the next event-loop turn."
  (setq deskmate--dirty t)
  (when (and deskmate--current-view (deskmate--resolve nil)
             (not deskmate--refresh-timer))
    (let* ((pet deskmate--default-instance)
           (generation (deskmate-instance-generation pet))
           (view deskmate--current-view)
           timer)
      (setq timer
            (run-at-time
             0 nil
             (lambda ()
               (when (and (deskmate-instance-alive pet)
                          (= generation (deskmate-instance-generation pet))
                          (eq pet deskmate--default-instance)
                          (eq view (deskmate-instance-view pet)))
                 (deskmate--with-default
                   (when (eq timer deskmate--refresh-timer)
                     (setq deskmate--refresh-timer nil)
                     (deskmate--tick)))))))
      (setq deskmate--refresh-timer timer))))

(defun deskmate--tick ()
  "Update the display from current facts, without accepting stale callbacks."
  (deskmate--with-default
   (when deskmate-mode
     (condition-case err
         (if (not (and (buffer-live-p deskmate--buffer)
                       (frame-live-p deskmate--parent)
                       (or deskmate--hidden
                           (and (window-live-p deskmate--window)
                                (eq (window-buffer deskmate--window) deskmate--buffer)))))
             (deskmate-stop)
           (when (and deskmate-reduced-motion deskmate--image)
             (when-let* ((timer (image-animate-timer deskmate--image))) (cancel-timer timer)))
           (when (or deskmate--hidden
                     (not (eq (frame-visible-p deskmate--parent) t)))
             (when (deskmate--resolve nil)
               (maphash (lambda (_ request)
                          (when (eq (plist-get request :status) 'playing)
                            (deskmate--transition deskmate--default-instance request 'cancelled)))
                        (deskmate-instance-requests deskmate--default-instance))))
           (deskmate--reconcile-compilations)
           (when (deskmate--animation-ended-p)
             (when-let* ((request (deskmate--current-request)))
               (when (eq (plist-get request :status) 'playing)
                 (deskmate--transition deskmate--default-instance request 'finished))))
           (let* ((idle (current-idle-time))
                  (now (deskmate--now))
                  (state (deskmate--effective-state now (if idle (float-time idle) 0)))
                  (message (and (deskmate--resolve nil)
                                (deskmate--best-message deskmate--default-instance now)))
                  (text (or (plist-get message :text) (alist-get state deskmate-labels)))
                  (visible (and (not deskmate--hidden)
                                (eq (frame-visible-p deskmate--parent) t)))
                  (request (deskmate--current-request))
                  (name (and request (plist-get request :animation))))
             (cond
              ((not visible)
               (deskmate--stop-image)
               (when (frame-live-p deskmate--frame) (make-frame-invisible deskmate--frame t)))
              ((not deskmate--dragging)
               (when (or (not deskmate--image) (not (eq state deskmate--state))
                         (and request (not (plist-get request :rendered)))
                         (and name (not (equal name deskmate--animation)))
                         (and (not deskmate-reduced-motion) (not request)
                              (>= now deskmate--next-action)))
                 (deskmate--play state name)
                 (when request (setf (plist-get request :rendered) t
                                     (plist-get request :actual-animation) deskmate--animation)))
               (when (or deskmate--dirty (not (equal text deskmate--text))
                         (not (eq (plist-get message :action) deskmate--bubble-action))
                         (not (eq (plist-get message :format) deskmate--bubble-format))
                         (not (equal (deskmate--theme-key) deskmate--pending-bubble)))
                 (unless message (deskmate--record-status text))
                 (setq deskmate--text text deskmate--dirty nil
                       deskmate--bubble-action (plist-get message :action)
                       deskmate--bubble-format (plist-get message :format)
                       deskmate--pending-bubble (deskmate--theme-key))
                 (deskmate--draw))
               (deskmate--position)
               (when (and request (deskmate--display-visible-p)
                          (eq (plist-get request :status) 'accepted))
                 (deskmate--transition deskmate--default-instance request 'playing))))))
       (error
        (setq deskmate--last-error (error-message-string err)
              deskmate--last-display-error deskmate--last-error)
        (when (deskmate--resolve nil)
          (maphash (lambda (_ request)
                     (when (memq (plist-get request :status) '(accepted playing))
                       (deskmate--transition deskmate--default-instance request 'failed)))
                   (deskmate-instance-requests deskmate--default-instance)))
        (deskmate-stop)
        (message "deskmate stopped: %s" (error-message-string err)))))))

(defun deskmate--current-request ()
  "Return the newest live playback request for the default instance."
  (when (deskmate--resolve nil)
    (let ((request (deskmate--best-request deskmate--default-instance)))
      (and request (eq (plist-get request :state)
                       (deskmate--effective-state (deskmate--now) 0)) request))))

(defun deskmate--display-visible-p ()
  "Return non-nil when the pet can actually be displayed."
  (and (not deskmate--hidden)
       (if deskmate--frame (eq (frame-visible-p deskmate--frame) t)
         (window-live-p deskmate--window))))

(defun deskmate--theme-key ()
  "Return the current bubble colors, scale and width for cache invalidation."
  (list deskmate-width
        (face-background 'deskmate-bubble deskmate--parent t)
        (face-foreground 'deskmate-bubble deskmate--parent t)
        (face-attribute 'deskmate-bubble :box deskmate--parent t)
        (frame-char-height deskmate--parent)
        (deskmate--bubble-text-width)))

(defun deskmate-pet ()
  "Give the pet some attention."
  (interactive)
  (deskmate-set-state 'happy))

(defun deskmate-random-action ()
  "Play another available idle activity without opening a menu."
  (interactive)
  (deskmate-set-state 'idle))

(defun deskmate--action-names ()
  "Return names of readable actions in the current pack or GIF directory."
  (if deskmate--pack
      (let (names)
        (maphash (lambda (name action)
                   (when (file-readable-p (plist-get action :file))
                     (push name names)))
                 (deskmate-pack-index deskmate--pack))
        (sort (delete-dups names) #'string<))
    (mapcar #'file-name-base (directory-files deskmate-assets-directory nil "\\.gif\\'"))))

(defun deskmate-play (name &optional pet seconds)
  "Request animation NAME in PET for SECONDS and return a playback ID.
Interactively, select an available animation for the default displayed pet."
  (interactive (deskmate--with-default
                (list (completing-read "Animation: " (deskmate--action-names) nil t))))
  (let ((instance (deskmate--resolve pet)))
    (unless (or instance deskmate-mode) (user-error "Enable deskmate-mode first"))
    (deskmate--with-default
     (unless (member name (deskmate--action-names))
       (user-error "Unknown animation: %s" name))
     (if instance
         (let ((id (deskmate--request instance 'happy
                                       (or seconds deskmate-action-duration) name)))
           (when (eq instance deskmate--default-instance) (deskmate--tick))
           id)
       (deskmate--play 'happy name)
       (setq deskmate--override (cons 'happy deskmate--next-action))))))

(defun deskmate-menu (event)
  "Show the pet's context menu at mouse EVENT."
  (interactive "e")
  (let ((choice (x-popup-menu
                 event '("Deskmate" ("Pet" ("摸摸头" . happy)
                                  ("想一想" . thinking)
                                  ("打个盹" . sleeping)
                                  ("关闭宠物" . stop))))))
    (when choice
      (pcase choice
        ('stop (deskmate-stop))
        (_ (deskmate-set-state choice))))))

(defun deskmate--frame-deleted (frame)
  "Clean up when the pet or its parent FRAME is deleted."
  (deskmate--with-default
   (when (memq frame (list deskmate--frame deskmate--parent))
     ;; The frame's deletion is already in progress; do not delete it again.
     (setq deskmate--frame nil)
     (deskmate-stop))))

(defun deskmate--cleanup ()
  "Release all timers, hooks, processes, and display resources."
  (remove-hook 'kill-emacs-hook #'deskmate--save-default-preferences)
  (remove-hook 'compilation-start-hook #'deskmate--compilation-start)
  (remove-hook 'compilation-finish-functions #'deskmate--compilation-finish)
  (remove-hook 'delete-frame-functions #'deskmate--frame-deleted)
  (remove-hook 'window-size-change-functions #'deskmate--window-size-change)
  (when deskmate--unsubscribe (funcall deskmate--unsubscribe))
  (setq deskmate--unsubscribe nil)
  (when (timerp deskmate--timer) (cancel-timer deskmate--timer))
  (setq deskmate--timer nil)
  (when (timerp deskmate--refresh-timer) (cancel-timer deskmate--refresh-timer))
  (setq deskmate--refresh-timer nil)
  (when (process-live-p deskmate--bubble-process) (delete-process deskmate--bubble-process))
  (setq deskmate--bubble-process nil)
  (deskmate--stop-image)
  ;; Clear references before deleting frames; deletion hooks can reenter cleanup.
  (let ((frame deskmate--frame) (window deskmate--window) (buffer deskmate--buffer))
    (setq deskmate--frame nil deskmate--window nil deskmate--buffer nil)
    (when (frame-live-p frame) (delete-frame frame t))
    (when (and (window-live-p window) (window-parameter window 'window-side))
      (delete-window window))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer (remove-hook 'kill-buffer-hook #'deskmate-stop t))
      (kill-buffer buffer)))
  (clrhash deskmate--bubble-images)
  (setq deskmate--parent nil deskmate--state nil deskmate--override nil
        deskmate--animation nil deskmate--compilations nil deskmate--bubble-height 0
        deskmate--bubble-max-width 0
        deskmate--manual-position nil deskmate--image-slice nil
        deskmate--sprite-height nil deskmate--sprite-width nil deskmate--display-width nil))

(defun deskmate--destroy-display (pet)
  "Release the display owned by invalidated PET."
  (when (deskmate-instance-view pet)
    (if (eq deskmate--current-view (deskmate-instance-view pet)) (deskmate--cleanup)
      (deskmate--with-view (deskmate-instance-view pet) (deskmate--cleanup))))
  (when (eq pet deskmate--default-instance) (setq deskmate-mode nil)))

(add-hook 'deskmate--destroy-functions #'deskmate--destroy-display)

(defun deskmate--start ()
  "Create the pet's display and start its timers."
  (unless (and (display-graphic-p) (image-type-available-p 'gif))
    (user-error "The pet needs graphical Emacs with GIF support"))
  (unless (and (> deskmate-width 0) (> deskmate-action-duration 0)
               (>= deskmate-sleep-delay 0) (>= deskmate-margin 0))
    (user-error "Invalid deskmate size, margin or timing settings"))
  (unless (and (integerp deskmate-history-limit) (> deskmate-history-limit 0)
               (integerp deskmate-bubble-max-lines) (> deskmate-bubble-max-lines 0))
    (user-error "Invalid history or bubble line limit"))
  (deskmate--restore-preferences)
  (setq deskmate--pack
        (and deskmate-pack-file
             (or (not (equal (expand-file-name deskmate-pack-file)
                             (expand-file-name "pack.json" deskmate--directory)))
                 (equal (file-truename deskmate-assets-directory)
                        (file-truename (expand-file-name "assets/" deskmate--directory))))
             (deskmate-load-pack deskmate-pack-file)))
  (setf (deskmate-instance-pack deskmate--default-instance) deskmate--pack)
  (deskmate-register-source "compilation" nil deskmate--default-instance)
  (deskmate--choose 'idle)
  (setq deskmate--parent (selected-frame)
        deskmate--buffer (generate-new-buffer " *deskmate*"))
  (with-current-buffer deskmate--buffer (deskmate-view-mode))
  (pcase deskmate-display-type
    ('child-frame
     (setq deskmate--frame
           (condition-case nil
               (make-frame
                `((parent-frame . ,deskmate--parent) (minibuffer . nil)
		  (name . "deskmate") (undecorated . t) (no-accept-focus . t)
		  (no-focus-on-map . t) (no-other-frame . t)
		  (skip-taskbar . t) (desktop-dont-save . t)
		  (visibility . nil) (border-width . 0) (internal-border-width . 0)
		  (left-fringe . 0) (right-fringe . 0) (menu-bar-lines . 0)
		  (tool-bar-lines . 0) (tab-bar-lines . 0)
		  (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
		  (width . 28) (height . 9) (min-width . 1) (min-height . 1)
		  (background-color . ,(face-background 'default deskmate--parent t))))
             (error nil)))
     ;; This symbol is installed by the NS frame-transparency C patch.
     ;; Use a string for detection so loading this file does not intern it.
     (when (and deskmate--frame (eq window-system 'ns) (intern-soft "ns-alpha-glyphs"))
       (modify-frame-parameters
        deskmate--frame
        '((alpha-background . 0) (ns-background-blur . 0)
          (ns-alpha-elements . (ns-alpha-all)))))
     (if deskmate--frame
         (progn
           (setq deskmate--window (frame-root-window deskmate--frame))
           (set-window-buffer deskmate--window deskmate--buffer)
           (set-window-parameter deskmate--window 'mode-line-format 'none)
           (set-window-parameter deskmate--window 'header-line-format 'none)
           (set-window-parameter deskmate--window 'no-other-window t))
       (setq deskmate--window
             (display-buffer-in-side-window
              deskmate--buffer '((side . right) (slot . 0) (window-width . 30))))))
    ('window
     (setq deskmate--window
           (display-buffer-in-side-window
            deskmate--buffer '((side . right) (slot . 0) (window-width . 30)))))
    (_ (user-error "Unknown deskmate-display-type: %s" deskmate-display-type)))
  (set-window-dedicated-p deskmate--window t)
  (deskmate--play 'idle)
  (add-hook 'kill-emacs-hook #'deskmate--save-default-preferences)
  (add-hook 'compilation-start-hook #'deskmate--compilation-start)
  (add-hook 'compilation-finish-functions #'deskmate--compilation-finish)
  (add-hook 'delete-frame-functions #'deskmate--frame-deleted)
  (add-hook 'window-size-change-functions #'deskmate--window-size-change)
  (let* ((pet deskmate--default-instance)
         (generation (deskmate-instance-generation pet))
         (view deskmate--current-view))
    (setq deskmate--unsubscribe
          (deskmate-subscribe
           (lambda (_event)
             (when (and (deskmate-instance-alive pet)
                        (= generation (deskmate-instance-generation pet)))
               (if (eq view deskmate--current-view)
                   (deskmate--queue-refresh)
                 (deskmate--with-view view (deskmate--queue-refresh))))) pet))
    (setq deskmate--timer
          (run-at-time 1 1
                       (lambda ()
                         (when (and (deskmate-instance-alive pet)
                                    (= generation (deskmate-instance-generation pet)))
                           (deskmate--tick)))))))

(defun deskmate-stop ()
  "Disable the pet and release its resources."
  (interactive)
  (deskmate-mode -1))

(defun deskmate--save-position ()
  "Remember the current position as a normalized text-area offset."
  (when (and deskmate-remember-position deskmate--manual-position
             (frame-live-p deskmate--frame) (frame-live-p deskmate--parent))
    (let* ((areas (mapcar #'window-inside-pixel-edges
                          (window-list deskmate--parent 'nomini)))
           (width (frame-pixel-width deskmate--frame))
           (height (frame-pixel-height deskmate--frame))
           (fitted (deskmate--nearest-position deskmate--manual-position areas width height))
           (index (and fitted (cl-position-if
			       (lambda (area)
				 (equal fitted (deskmate--nearest-position fitted (list area) width height)))
			       areas))))
      (when index
        (setq deskmate--position-data
              (append (deskmate--position-record fitted (nth index areas) width height)
                      (list :pane index)))))))

(defun deskmate--save-default-preferences ()
  "Save the default display's preferences before Emacs exits."
  (deskmate--with-default (deskmate--save-preferences)))

(defun deskmate--save-preferences ()
  "Persist display preferences when a real default instance exists."
  (when (and deskmate--default-instance deskmate--parent)
    (deskmate--save-position)
    (deskmate--write-preferences
     (list :schema-version 1 :width deskmate-width
           :reduced-motion (if deskmate-reduced-motion t :false)
           :pack-file deskmate-pack-file
           :position (and deskmate-remember-position deskmate--position-data)))))

(defun deskmate--restore-preferences ()
  "Restore saved position and otherwise uncustomized display defaults."
  (let ((preferences (deskmate--read-preferences)))
    (when preferences
      (setq deskmate--position-data
            (and deskmate-remember-position (plist-get preferences :position)))
      (dolist (entry '((deskmate-width . :width)
                       (deskmate-reduced-motion . :reduced-motion)
                       (deskmate-pack-file . :pack-file)))
        (let* ((symbol (car entry)) (key (cdr entry))
               (value (plist-get preferences key)))
          (when (and (plist-member preferences key)
                     (not (get symbol 'saved-value))
                     (not (get symbol 'customized-value))
                     (equal (symbol-value symbol) (eval (car (get symbol 'standard-value)) t))
                     (pcase key
                       (:width (and (integerp value) (<= 32 value 2000)))
                       (:reduced-motion (memq value '(nil t)))
                       (:pack-file (or (null value) (and (stringp value) (file-readable-p value))))))
            (set symbol value)))))))

(defun deskmate--record-status (text)
  "Record changed status TEXT once, keeping redraws out of history."
  (when (and (deskmate--resolve nil) (not (equal text deskmate--text)))
    (deskmate--remember deskmate--default-instance
                         (list :id (deskmate--new-id deskmate--default-instance "status")
                               :source "status" :text text :time (deskmate--now)))))

(defun deskmate-history (&optional pet)
  "Show PET's full message history in a separate buffer."
  (interactive)
  (let ((instance (or (deskmate--resolve pet) (user-error "Pet is not active"))))
    (with-current-buffer (get-buffer-create "*deskmate history*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (message (reverse (deskmate-instance-history instance)))
          (insert (format "[%s] %s\n%s\n\n"
                          (format-time-string "%H:%M:%S" (seconds-to-time (plist-get message :time)))
                          (plist-get message :source) (plist-get message :text))))
        (special-mode)
        (goto-char (point-max)))
      (display-buffer (current-buffer)))))

(defun deskmate-hide ()
  "Hide or show the companion without discarding active tasks."
  (interactive)
  (unless deskmate-mode (user-error "Pet is not active"))
  (deskmate--with-default
   (setq deskmate--hidden (not deskmate--hidden))
   (if (and deskmate--hidden (not deskmate--frame))
       (when (window-live-p deskmate--window)
         (delete-window deskmate--window)
         (setq deskmate--window nil))
     (when (and (not deskmate--hidden) (not deskmate--frame)
                (not (window-live-p deskmate--window)))
       (setq deskmate--window
             (display-buffer-in-side-window deskmate--buffer
                                            '((side . right) (slot . 0) (window-width . 30))))))
   (deskmate--tick)))

(defun deskmate-capabilities (&optional pet)
  "Return display capabilities and fallback reasons for PET."
  (let* ((instance (deskmate--resolve pet))
         (view (and instance (deskmate-instance-view instance)))
         (graphical (display-graphic-p (and view (deskmate-view-parent view)))))
    (list :graphical graphical :gif (and graphical (image-type-available-p 'gif))
          :svg (and graphical (image-type-available-p 'svg))
          :png (and graphical (image-type-available-p 'png))
          :converter (executable-find "rsvg-convert")
          :background-transparency (and (eq window-system 'ns) (intern-soft "ns-alpha-glyphs") t)
          :mouse-click-through 'unverified
          :backend (cond ((null view) 'none)
                         ((deskmate-view-frame view) 'child-frame) (t 'window))
          :fallback-reason (cond ((not graphical) "A graphical session is required")
                                 ((not (image-type-available-p 'svg)) "Text bubbles: SVG unavailable")
                                 ((and view (not (deskmate-view-frame view))) "Regular side window")))))

(defun deskmate-doctor ()
  "Display capability and resource diagnostics for the default instance."
  (interactive)
  (with-help-window "*deskmate diagnostics*"
    (princ (format "deskmate %s\nEmacs %s\nExecutable: %s\nWindow system: %s\n\n"
                   deskmate-version
                   emacs-version (expand-file-name invocation-name invocation-directory) window-system))
    (princ (format "%S\n\nLast display error: %s\n" (deskmate-capabilities)
                   (or deskmate--last-display-error "none")))
    (when-let* ((pet (deskmate--resolve nil)) (view (deskmate-instance-view pet)))
      (princ (format "Instance: %s (generation %d)\nSources: %d; subscribers: %d\nTimer: %s; converter: %s\nLast error: %s\n"
                     (deskmate-instance-id pet) (deskmate-instance-generation pet)
                     (hash-table-count (deskmate-instance-sources pet))
                     (length (deskmate-instance-subscribers pet))
                     (timerp (deskmate-view-timer view))
                     (and (process-live-p (deskmate-view-bubble-process view)) t)
                     (or (deskmate-view-last-error view) "none"))))))


(add-hook 'deskmate-refresh-functions #'deskmate--tick)

(provide 'deskmate-view)
;;; deskmate-view.el ends here
