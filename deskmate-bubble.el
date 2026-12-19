;;; deskmate-bubble.el --- Speech bubble layout and rendering -*- lexical-binding: t; -*-

;; Portions derived from elpet (MIT), https://github.com/vritser/elpet

(require 'cl-lib)
(require 'svg)
(require 'image)
(require 'seq)
(require 'subr-x)
(require 'deskmate-custom)
(require 'deskmate-render)
(require 'deskmate-state)
(declare-function deskmate--queue-refresh "deskmate-view")
(declare-function deskmate--draw "deskmate-view")
(declare-function deskmate--crop "deskmate-view" (name))
(declare-function deskmate-drag "deskmate-view" (event))
(declare-function deskmate-pet "deskmate-view" ())
(declare-function image-size "image" (spec &optional pixels frame))
(defvar deskmate--click-action nil)

(defun deskmate--bubble-click ()
  "Run the current bubble's associated command or perform a pet click."
  (interactive)
  (deskmate--with-default
    (call-interactively (or deskmate--bubble-action #'deskmate-pet))))

(defun deskmate--bubble-drag (event)
  "Drag the bubble with EVENT.
On a stationary click, run its associated command."
  (interactive "e")
  (let ((deskmate--click-action #'deskmate--bubble-click))
    (deskmate-drag event)))

(defvar deskmate-bubble-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map deskmate-view-mode-map)
    (define-key map [down-mouse-1] #'deskmate--bubble-drag)
    (define-key map [mouse-1] #'deskmate--bubble-click)
    (dolist (key '([wheel-down] [mouse-5]))
      (define-key map key #'deskmate-bubble-next-lines))
    (dolist (key '([wheel-up] [mouse-4]))
      (define-key map key #'deskmate-bubble-previous-lines))
    map))

(defun deskmate--scroll-bubble (lines)
  "Scroll the current bubble by LINES without selecting its window."
  (deskmate--with-default
    (when (and (buffer-live-p deskmate--buffer) deskmate--text)
      (deskmate--wrap-text deskmate--text)
      (let ((offset (max 0 (min (+ deskmate--bubble-offset lines)
                                (- (length deskmate--bubble-all-lines)
                                   (deskmate--bubble-line-limit))))))
        (setq deskmate--bubble-follow
              (>= offset (- (length deskmate--bubble-all-lines)
                            (deskmate--bubble-line-limit))))
        (unless (= offset deskmate--bubble-offset)
          (setq deskmate--bubble-offset offset)
          ;; Give the reader time to inspect the message without adding history.
          (when-let* ((pet (deskmate--resolve nil))
                      (message (deskmate--best-message pet (deskmate--now))))
            (setf (plist-get message :expires)
                  (max (plist-get message :expires) (+ (deskmate--now) 20))))
          (deskmate--draw))))))

(defun deskmate-bubble-next-lines (&optional lines)
  "Show the next LINES of the speech bubble, defaulting to one."
  (interactive "p")
  (deskmate--scroll-bubble (or lines 1)))

(defun deskmate-bubble-previous-lines (&optional lines)
  "Show the previous LINES of the speech bubble, defaulting to one."
  (interactive "p")
  (deskmate--scroll-bubble (- (or lines 1))))

(defun deskmate--text-pixels (text)
  "Measure TEXT at the bubble's base font size."
  (if (not (display-graphic-p deskmate--parent))
      (* 7 (string-width text))
    (let ((styled (copy-sequence text)))
      (add-face-text-property 0 (length styled) '(:height 140) nil styled)
      (string-pixel-width styled))))

(defun deskmate--docking-window ()
  "Return the editing window containing or docking the pet."
  (let ((windows (cl-remove deskmate--window (window-list deskmate--parent 'nomini))))
    (or (and deskmate--manual-position
             (cl-find-if (lambda (window)
                           (pcase-let ((`(,left ,top ,right ,bottom)
                                        (window-inside-pixel-edges window)))
                             (and (<= left (car deskmate--manual-position) right)
                                  (<= top (cdr deskmate--manual-position) bottom)))) windows))
        (car (sort windows (lambda (a b)
                             (let ((a (window-pixel-edges a)) (b (window-pixel-edges b)))
                               (if (= (nth 2 a) (nth 2 b))
                                   (> (nth 3 a) (nth 3 b))
                                 (> (nth 2 a) (nth 2 b))))))))))

(defun deskmate--bubble-line-limit ()
  "Return the number of bubble lines that fit comfortably in the parent."
  (if (not (and (frame-live-p deskmate--parent)
                (display-graphic-p deskmate--parent)))
      deskmate-bubble-max-lines
    (let* ((window (deskmate--docking-window))
           (height (if window (window-body-height window t)
                     (frame-pixel-height deskmate--parent)))
           (scale (/ deskmate-width 220.0))
           (sprite (or deskmate--sprite-height (ceiling (* 124 scale))))
           (available (min (* height 0.45)
                           (- height sprite (* 2 deskmate-margin)
                              (frame-char-height deskmate--parent)))))
      (max 1 (min deskmate-bubble-max-lines
                  (1+ (floor (/ (- available (* 46 scale)) (* 22 scale)))))))))

(defun deskmate--bubble-text-width ()
  "Return the bubble's base text width, capped by its available window space."
  (if (not (and (frame-live-p deskmate--parent) (display-graphic-p deskmate--parent)))
      260
    (let* ((window (if (and (not (frame-live-p deskmate--frame))
                            (window-live-p deskmate--window))
                       deskmate--window
                     (deskmate--docking-window)))
           (available (if window (window-body-width window t)
                        (frame-pixel-width deskmate--parent)))
           (scale (/ deskmate-width 220.0)))
      ;; Reserve bubble padding, margins and the child-frame truncation column.
      (max 1 (min 260 (floor (- (/ (- available (* 2 deskmate-margin)
                                      (frame-char-width deskmate--parent)) scale)
                                 32)))))))

(defun deskmate--text-lines (text &optional width)
  "Wrap all of TEXT to WIDTH, defaulting to the available bubble text width."
  (let ((lines nil) (line "") (width (or width (deskmate--bubble-text-width))) break)
    (dotimes (index (length text))
      (let* ((character (aref text index))
             (piece (substring text index (1+ index)))
             (next (concat line piece)))
        (cond ((eq character ?\n) (push (string-trim-right line) lines) (setq line "" break nil))
              ((and (> (length line) 0) (> (deskmate--text-pixels next) width))
               (cond
                ((memq character '(?\s ?\t))
                 (push (string-trim-right line) lines) (setq line ""))
                ((and break (> break 0))
                 (push (string-trim-right (substring line 0 break)) lines)
                 (setq line (string-trim-left (substring next (1+ break)))))
                (t (push (string-trim-right line) lines)
                   (setq line piece))))
              (t (setq line next)))
        (setq break (cl-position-if (lambda (c) (memq c '(?\s ?\t))) line :from-end t))))
    (push line lines)
    (nreverse lines)))

(defun deskmate--wrap-text (text)
  "Return the visible, scrollable slice of TEXT's wrapped lines."
  (let* ((width (deskmate--bubble-text-width))
         (key (list text deskmate-width
                   (and (frame-live-p deskmate--parent)
                        (frame-parameter deskmate--parent 'font)) deskmate--bubble-format width)))
    (unless (equal key deskmate--bubble-wrap-key)
      (let ((appended (and deskmate--bubble-wrap-key
                           (not (equal (car deskmate--bubble-wrap-key) text))
                           (string-prefix-p (car deskmate--bubble-wrap-key) text))))
        (unless (or appended
                    (equal (car deskmate--bubble-wrap-key) text))
          (setq deskmate--bubble-offset 0 deskmate--bubble-follow t))
        (setq deskmate--bubble-wrap-key key
              deskmate--bubble-all-lines
              (deskmate--text-lines text width)
              deskmate--bubble-max-width
              (apply #'max 0 (mapcar #'deskmate--text-pixels
                                     deskmate--bubble-all-lines)))
        ;; Follow appended text unless the reader has scrolled away from it.
        (when (and appended deskmate--bubble-follow)
          (setq deskmate--bubble-offset
                (max 0 (- (length deskmate--bubble-all-lines)
                          (deskmate--bubble-line-limit))))))))
  (let ((limit (deskmate--bubble-line-limit))
        (width (deskmate--bubble-text-width)))
    (setq deskmate--bubble-offset
          (max 0 (min deskmate--bubble-offset
                      (- (length deskmate--bubble-all-lines) limit))))
    (let ((lines (seq-take (nthcdr deskmate--bubble-offset deskmate--bubble-all-lines)
                           limit)))
      (when (< (+ deskmate--bubble-offset (length lines))
               (length deskmate--bubble-all-lines))
        (let ((last (car (last lines))))
          (while (and (> (length last) 0)
                      (> (deskmate--text-pixels (concat last "…")) width))
            (setq last (if (string-match "[ \t]+[^ \t]+\\'" last)
                           (substring last 0 (match-beginning 0))
                         (substring last 0 -1))))
          (setcar (last lines) (concat last "…"))))
      lines)))

(defun deskmate--layout (name text)
  "Compute compact image and multiline bubble dimensions for NAME and TEXT."
  (setq deskmate--image-slice nil deskmate--sprite-height nil
        deskmate--sprite-width deskmate-width
        deskmate--display-width deskmate-width)
  (when-let* ((crop (deskmate--crop name)))
    (pcase-let* ((`(,width ,height) (gethash "size" crop))
                 (`(,x ,y ,w ,h) (gethash "box" crop))
                 (scale (/ (float deskmate-width) width)))
      (setq deskmate--image-slice
            (list (/ (float x) width) (/ (float y) height)
                  (/ (float w) width) (/ (float h) height))
            deskmate--sprite-width (ceiling (* w scale))
            deskmate--sprite-height (ceiling (* h scale)))))
  (setq deskmate--bubble-lines (deskmate--wrap-text text))
  (setq deskmate--display-width
        (max deskmate--sprite-width
             (ceiling (* (+ 4 (max 88 (+ 28 deskmate--bubble-max-width)))
                         (/ deskmate-width 220.0))))))

(defun deskmate--bubble-svg (text)
  "Build a rounded multiline speech bubble containing a preview of TEXT."
  (let* ((lines (or deskmate--bubble-lines (deskmate--wrap-text text)))
         (body (+ 32 (* 22 (1- (length lines)))))
         (height (ceiling (* (+ body 14) (/ deskmate-width 220.0))))
         (canvas (or deskmate--display-width deskmate-width))
         (view-width (* canvas (/ 220.0 deskmate-width)))
         (center (/ view-width 2))
         (svg (svg-create canvas height
                          :viewBox (format "0 0 %s %s" view-width (+ body 14))))
         (width (min (- view-width 4)
                     (max 88 (+ 28 deskmate--bubble-max-width))))
         (left (/ (- view-width width) 2.0))
         (right (+ left width))
         (outline
          (format
           (concat "M %s 2 H %s Q %s 2 %s 13 V %s Q %s %s %s %s "
                   "H %s C %s %s %s %s %s %s Q %s %s %s %s "
                   "C %s %s %s %s %s %s H %s Q %s %s %s %s V 13 Q %s 2 %s 2 Z")
           (+ left 11) (- right 11) right right (- body 11)
           right body (- right 11) body
           (+ center 7) (+ center 5) body (+ center 3) (+ body 4)
           (+ center 1) (+ body 6) center (+ body 7) (- center 1) (+ body 6)
           (- center 3) (+ body 4) (- center 5) body (- center 7) body
           (+ left 11) left body left (- body 11) left (+ left 11)))
         (background (face-background 'deskmate-bubble deskmate--parent t))
         (foreground (face-foreground 'deskmate-bubble deskmate--parent t))
         (border (plist-get (face-attribute 'deskmate-bubble :box deskmate--parent t) :color)))
    (svg-node svg 'path :d outline :transform "translate(0 2)"
              :fill "#101322" :opacity 0.06 :stroke "#101322" :stroke-width 1)
    (svg-node svg 'path :d outline :transform "translate(0 1)" :fill "#101322" :opacity 0.08)
    (svg-node svg 'path :d outline :fill background :stroke border
              :stroke-opacity 0.72 :stroke-width 0.8)
    (cl-loop for line in lines for index from 0 do
             (let ((node (svg-node svg 'text :x (+ left 14) :y (+ 22 (* index 22))
                                   :text-anchor "start" :font-size 14 :fill foreground
                                   :xml:space "preserve"
                                   :font-family "PingFang SC, Microsoft YaHei, Noto Sans CJK SC, sans-serif"))
                   (start 0))
               (while (< start (length line))
                 (let* ((end (next-single-property-change start 'face line (length line)))
                        (face (get-text-property start 'face line)))
                   ;; Reuse svg-text's XML escaping, then make this run a span.
                   (svg-text node (substring line start end)
                             :font-weight (if (eq (plist-get face :weight) 'bold) 700 400)
                             :font-style (if (eq (plist-get face :slant) 'italic) "italic" "normal")
                             :text-decoration (if (plist-get face :underline) "underline" "none")
                             :font-family (or (plist-get face :family) "inherit"))
                   (setcar (car (last node)) 'tspan)
                   (setq start end)))))
    (when (> (length deskmate--bubble-all-lines) (length lines))
      (let* ((track (- body 20))
             (thumb (max 6 (* track (/ (float (length lines))
                                      (length deskmate--bubble-all-lines)))))
             (top (+ 11 (* (- track thumb)
                           (/ (float deskmate--bubble-offset)
                              (- (length deskmate--bubble-all-lines) (length lines)))))))
        (svg-rectangle svg (- right 6) 11 2 track :rx 1 :fill foreground :opacity 0.15)
        (svg-rectangle svg (- right 6) top 2 thumb :rx 1 :fill foreground :opacity 0.6)))
    svg))

(defun deskmate--bubble-image (text)
  "Render TEXT, asynchronously upgrading SVG to PNG when possible."
  (let* ((svg (deskmate--bubble-svg text))
         (source (with-temp-buffer (svg-print svg) (buffer-string)))
         (converter (and (eq window-system 'ns) (image-type-available-p 'png)
                         (executable-find "rsvg-convert")))
         (key (cons converter source))
         (cached (gethash key deskmate--bubble-images)))
    (or cached
        (let ((image (svg-image svg :ascent 100 :scale 1 :mask 'heuristic)))
          (when (>= (hash-table-count deskmate--bubble-images) 32)
            (clrhash deskmate--bubble-images))
          (puthash key image deskmate--bubble-images)
          (when (and converter deskmate--current-view deskmate--default-instance)
            (deskmate--convert-bubble converter source key))
          image))))

(defun deskmate--convert-bubble (converter source key)
  "Convert SOURCE with CONVERTER asynchronously, caching the result under KEY."
  (when (process-live-p deskmate--bubble-process)
    (delete-process deskmate--bubble-process))
  (let* ((pet deskmate--default-instance)
         (generation (deskmate-instance-generation pet))
         (view deskmate--current-view)
         (width (or deskmate--display-width deskmate-width))
         (output (generate-new-buffer " *deskmate-png*"))
         (errors (generate-new-buffer " *deskmate-png-errors*")))
    (with-current-buffer output (set-buffer-multibyte nil))
    (condition-case err
        (progn
          (setq deskmate--bubble-process
                (make-process
                 :name "deskmate-bubble" :buffer output :stderr errors
                 :command (list converter "--format=png" "--zoom=2")
                 :connection-type 'pipe :coding '(binary . utf-8-unix) :noquery t
                 :sentinel
                 (lambda (process _event)
                   (when (memq (process-status process) '(exit signal))
                     (unwind-protect
                         (when (and (deskmate-instance-alive pet)
                                    (= generation (deskmate-instance-generation pet))
                                    (eq process (if (eq view deskmate--current-view) deskmate--bubble-process
                                                  (deskmate-view-bubble-process view)))
                                    (zerop (process-exit-status process)))
                           (condition-case failure
                               (let ((image (create-image
                                             (with-current-buffer output (buffer-string))
                                             'png t :width width :ascent 100 :scale 1)))
                                 (puthash key image (deskmate-view-bubble-images view))
                                 (if (eq view deskmate--current-view)
                                     (deskmate--queue-refresh)
                                   (deskmate--with-view view (deskmate--queue-refresh))))
                             (error (setf (deskmate-view-last-error view)
                                          (error-message-string failure)))))
                       (when (buffer-live-p output) (kill-buffer output))
                       (when (buffer-live-p errors) (kill-buffer errors)))))))
          (process-send-string deskmate--bubble-process source)
          (process-send-eof deskmate--bubble-process))
      (error
       (setq deskmate--last-error (error-message-string err))
       (when (buffer-live-p output) (kill-buffer output))
       (when (buffer-live-p errors) (kill-buffer errors))))))

(defun deskmate--insert-bubble (text)
  "Insert the preview of TEXT and record its pixel height."
  (setq deskmate--bubble-lines (or deskmate--bubble-lines (deskmate--wrap-text text)))
  (if (image-type-available-p 'svg)
      (progn
        (setq deskmate--bubble-height
              (ceiling (* (+ 46 (* 22 (1- (length deskmate--bubble-lines))))
                          (/ deskmate-width 220.0))))
        (insert-image (deskmate--bubble-image text) text)
        (insert "\n"))
    (let* ((columns (max 1 (/ (or deskmate--display-width deskmate-width)
                              (frame-char-width))))
           (padding (max 0 (/ (- columns 2 (apply #'max
                                                  (mapcar #'string-width deskmate--bubble-all-lines)))
                              2))))
      (dolist (line deskmate--bubble-lines)
        (let ((styled (concat " " line " ")))
          (add-face-text-property 0 (length styled) 'deskmate-bubble t styled)
          (insert (make-string padding ?\s) styled "\n")))
      (insert (make-string (max 0 (/ (1- columns) 2)) ?\s) "▾\n")
      (setq deskmate--bubble-height
            (* (1+ (length deskmate--bubble-lines)) (frame-char-height))))))

(provide 'deskmate-bubble)
;;; deskmate-bubble.el ends here
