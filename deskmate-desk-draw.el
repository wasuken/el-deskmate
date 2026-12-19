;;; deskmate-desk-draw.el --- 机の絵を描く -*- lexical-binding: t; -*-

;;; Commentary:
;; 状態を受け取って、机のSVG画像を返すだけの部品。
;; 値を集めること、タイマー、小窓の管理はここではしない。
;;
;; 使い方: (deskmate-desk-draw STATE) => 画像
;; STATE のキーは `deskmate-desk-draw' の説明を見ること。

;;; Code:

(require 'cl-lib)
(require 'deskmate-custom)

(defcustom deskmate-desk-directory nil
  "机の部品(PNG)を置くフォルダ。"
  :group 'deskmate :type '(choice (const nil) directory))

(defconst deskmate-desk-width 166 "机の小窓の横幅(px)。")
(defconst deskmate-desk-height 118 "机の小窓の高さ(px)。")

(defvar deskmate--desk-parts (make-hash-table :test #'equal)
  "部品名からbase64文字列への対応。毎回ファイルを読まないため。")

(defconst deskmate--desk-outline
  "stroke='#1b1b1f' stroke-width='1.8' stroke-linejoin='round'")

(defun deskmate-desk-reload ()
  "部品の画像を読み直す。"
  (interactive)
  (clrhash deskmate--desk-parts))

(defun deskmate-desk-available-p ()
  "机を描ける環境なら非nil。"
  (and deskmate-desk-directory (display-graphic-p)
       (image-type-available-p 'svg)
       (cl-every (lambda (name)
                   (file-readable-p
                    (expand-file-name (concat name ".png") deskmate-desk-directory)))
                 '("desk" "wheel" "sleep" "run1" "run2" "run3" "run4"
                   "paper1" "paper2" "paper3" "paper4"))))

(defun deskmate--desk-data (name)
  (or (gethash name deskmate--desk-parts)
      (puthash name
               (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally
                  (expand-file-name (concat name ".png") deskmate-desk-directory))
                 (base64-encode-region (point-min) (point-max) t)
                 (buffer-string))
               deskmate--desk-parts)))

(defun deskmate--desk-image (name x bottom width height &optional transform)
  "部品NAMEを、左端X、下端BOTTOM(画面の下からの高さ)に置く。"
  (format "<image x='%.1f' y='%.1f' width='%.1f' height='%.1f' %s preserveAspectRatio='none' xlink:href='data:image/png;base64,%s'/>"
          x (- deskmate-desk-height bottom height) width height
          (if transform (format "transform='%s'" transform) "")
          (deskmate--desk-data name)))

(defun deskmate--desk-hamster (running frame)
  (if running
      (pcase-let ((`(,name ,w ,h)
                   (nth (mod frame 4) '(("run1" 38.0 22.2) ("run2" 33.0 23.3)
                                        ("run3" 32.6 23.0) ("run4" 34.8 22.9)))))
        (deskmate--desk-image name (- 36.5 (/ w 2)) 67.4 w h))
    (deskmate--desk-image "sleep" 24 67.4 25 21.8)))

(defun deskmate--desk-sleep-mark (step)
  "寝ている印。STEPは0から3で、出ている文字の数。"
  (cl-loop for (x y size text) in '((41 35 11 "Z") (49 27 9 "z") (55 20 8 "z"))
           repeat step
           for attributes = (format "x='%d' y='%d' font-size='%d' font-family='sans-serif' font-weight='900'"
                                    x y size)
           ;; 明るい背景でも読めるように、太い縁取りを先に描く
           concat (format "<text %s fill='#1b2230' stroke='#1b2230' stroke-width='2.6' stroke-linejoin='round'>%s</text><text %s fill='#cfe3ff'>%s</text>"
                          attributes text attributes text)))

(defun deskmate--desk-sweat (count step)
  "汗をCOUNT滴描く。STEPは0から4で、飛んだ距離。"
  (cl-loop for (x y) in '((30 30) (24 34) (27 25))
           for index from 0
           repeat count
           for s = (mod (+ step (* index 2)) 5)
           concat (format "<path transform='translate(%d %d) scale(1.5)' d='M0 0q3 4 0 5q-3-1 0-5' fill='#8fd3ff' stroke='#1b2230' stroke-width='.7' opacity='%.1f'/>"
                          (- x s) (+ y s) (- 1 (* s 0.18)))))

(defun deskmate--desk-pie (percent)
  (let* ((value (max 0 (min 100 percent)))
         (color (cond ((>= value 90) "#e05a4f") ((>= value 70) "#e0b341") (t "#4fb477")))
         (angle (* value 3.6 (/ float-pi 180))))
    (concat "<circle r='12' fill='#22282c'/>"
            (if (>= value 100)
                (format "<circle r='12' fill='%s'/>" color)
              (format "<path d='M0 0V-12A12 12 0 %d 1 %.2f %.2fZ' fill='%s'/>"
                      (if (> value 50) 1 0) (* 12 (sin angle)) (* -12 (cos angle)) color))
            "<circle r='12' fill='none' stroke='#f2f2f2'/>")))

(defun deskmate--desk-monitor (mode memory blink)
  (let ((line deskmate--desk-outline))
    (concat
     "<g transform='translate(57 12.5)'>"
     "<path d='M26 37h8v10h-8z' fill='#77757a' " line "/>"
     "<path d='M17 46h26l2 3.5H15z' fill='#8b898e' " line "/>"
     "<rect x='1.5' y='1.5' width='57' height='36' rx='2.5' fill='#8b898e' " line "/>"
     (format "<rect x='5' y='5' width='50' height='29' rx='1' stroke='#1b1b1f' fill='%s'/>"
             (pcase mode
               ('alert (if blink "#5a1512" "#e0443a"))
               ('stopped "#0b0d0f")
               (_ "#4b4d50")))
     "<path d='M8 50.5h44l2.5 4H5.5z' fill='#a3a1a6' " line "/>"
     "<path d='M10.5 52.5h39' stroke='#6f6d72' stroke-width='1.2' stroke-dasharray='3 1.2'/>"
     (pcase mode
       ('alert "<path d='M30 9L41 30H19Z' fill='#ffe08a' stroke='#1b1b1f' stroke-width='1.6' stroke-linejoin='round'/><path d='M30 16v7M30 26v1.5' stroke='#1b1b1f' stroke-width='2.4' stroke-linecap='round'/>")
       ('stopped "")
       (_ (if memory
              (concat "<g transform='translate(30 19.5)'>" (deskmate--desk-pie memory) "</g>")
            "")))
     "</g>")))

(defun deskmate--desk-tower (on heat)
  "PC本体。HEATは排熱の進み(0から7)かnil。"
  (let ((line deskmate--desk-outline))
    (concat
     "<g transform='translate(28 80)'>"
     "<rect x='1' y='1' width='18' height='36' rx='1.5' fill='#55565b' " line "/>"
     (format "<circle cx='10' cy='7' r='2' fill='%s' stroke='#1b1b1f'/>"
             (if on "#8fd3ff" "#2a2b2e"))
     "<path d='M5 25h10M5 30h10' stroke='#1b1b1f' stroke-width='1.6' stroke-linecap='round'/></g>"
     (when heat
       (cl-loop for x in '(32 38 44)
                for phase from 0 by 3
                for s = (mod (+ heat phase) 8)
                for path = (format "transform='translate(%d %.1f)' d='M0 0q-3-3 0-6t0-6' fill='none' stroke-linecap='round' opacity='%.2f'"
                                   x (- 82 s) (if (< s 3) (/ (1+ s) 3.0) (/ (- 8 s) 5.0)))
                concat (concat "<path " path " stroke='#7a1d10' stroke-width='3.4'/>"
                               "<path " path " stroke='#ffe9c7' stroke-width='2'/>"))))))

(defun deskmate--desk-papers (level tilt drop)
  (pcase-let ((`(,w ,h) (nth level '((0 0) (34 7.9) (33 12.2) (32 27.6) (35 40.8)))))
    (concat
     (when (> level 0)
       (deskmate--desk-image (format "paper%d" level) 120 54 w h
                           (unless (zerop tilt)
                             (format "rotate(%s %.1f %d)" tilt (+ 120 (/ w 2.0))
                                     (- deskmate-desk-height 54)))))
     (when drop
       (let ((up (* (- 5 drop) 4.5)))
         (format "<path transform='translate(%.1f %.1f) rotate(%.1f 17 4)' d='M8 1H33L26 7H1Z' fill='#fff' stroke='#1b1b1f' stroke-width='1.2'/>"
                 (+ 119 (/ up 3)) (- deskmate-desk-height 54 h up 3) (/ up 1.6)))))))

(defun deskmate-desk-svg (state)
  "STATEを描いたSVGの文字列を返す。キーの説明は `deskmate-desk-draw'。"
  (let* ((mode (or (plist-get state :mode) 'ok))
         (running (plist-get state :running))
         (w deskmate-desk-width) (h deskmate-desk-height))
    (concat
     (format "<svg xmlns='http://www.w3.org/2000/svg' xmlns:xlink='http://www.w3.org/1999/xlink' width='%d' height='%d' viewBox='0 0 %d %d'>"
             w h w h)
     (deskmate--desk-image "desk" 2 0 162 60)
     (deskmate--desk-tower (not (eq mode 'stopped)) (plist-get state :heat))
     (deskmate--desk-image "wheel" 10 54 51 56.5)
     (deskmate--desk-hamster running (or (plist-get state :frame) 0))
     (deskmate--desk-monitor mode (plist-get state :memory) (plist-get state :blink))
     (deskmate--desk-papers (or (plist-get state :papers) 0)
                          (or (plist-get state :tilt) 0)
                          (plist-get state :drop))
     (unless running (deskmate--desk-sleep-mark (or (plist-get state :zzz) 0)))
     (when running
       (deskmate--desk-sweat (or (plist-get state :sweat) 0)
                           (or (plist-get state :sweat-step) 0)))
     "</svg>")))

(defun deskmate-desk-draw (state)
  "STATEを描いた画像を返す。STATEは次のキーを持つplist。どれも省略できる。

:mode       `ok' `stopped'(画面が真っ暗) `alert'(赤い警告)
:blink      非nilなら、alertの画面を暗い方の赤にする
:running    非nilならハムスターが走る。nilなら寝る
:frame      走りのコマ。1ずつ増やす
:zzz        Zzzの文字数(0から3)
:sweat      汗の数(0、1、3)
:sweat-step 汗の進み(0から4)
:memory     メモリの使用率(0から100)。nilなら円グラフを出さない
:heat       排熱の進み(0から7)。nilなら出さない
:papers     紙の段階(0から4)
:tilt       紙の傾き(度)
:drop       落ちてくる紙の進み(0から5)。nilなら出さない"
  (create-image (deskmate-desk-svg state) 'svg t :scale 1.0 :ascent 100))

(provide 'deskmate-desk-draw)
;;; deskmate-desk-draw.el ends here
