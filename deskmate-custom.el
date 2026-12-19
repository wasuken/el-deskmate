;;; deskmate-custom.el --- Companion customization -*- lexical-binding: t; -*-

;; Portions derived from elpet (MIT), https://github.com/vritser/elpet

(defconst deskmate-version "0.1.0"
  "Version of the loaded deskmate package.")

(defvar deskmate--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing the package files.")

(defgroup deskmate nil
  "An animated companion for Emacs."
  :group 'games :prefix "deskmate-")

(defface deskmate-bubble
  '((((background dark))
     (:foreground "#F3F1FA" :background "#30354C"
		  :box (:line-width 1 :color "#8589AC")))
    (t (:foreground "#403B55" :background "#FFF9F2"
		    :box (:line-width 1 :color "#B9ADC9"))))
  "Colors for the speech bubble above the pet."
  :group 'deskmate)

(defcustom deskmate-assets-directory
  (expand-file-name "assets/" deskmate--directory)
  "Directory containing the original GIF animations."
  :type 'directory)

(defcustom deskmate-crops-file (expand-file-name "crops.json" deskmate--directory)
  "Optional crop metadata file for a legacy GIF directory."
  :type '(choice (const nil) file))

(defcustom deskmate-display-type 'child-frame
  "Where to display the pet.  Use `window' if child frames are unavailable."
  :type '(choice (const child-frame) (const window)))

(defcustom deskmate-width 220
  "Image width in pixels.  Re-enable the mode after changing this."
  :type 'natnum)

(defcustom deskmate-trim-transparent-margins t
  "Trim measured transparent margins without changing the pet's scale.
Unknown or modified GIFs are displayed in full to avoid clipping artwork."
  :type 'boolean)

(defcustom deskmate-margin 16
  "Distance in pixels from the parent's bottom right corner."
  :type 'natnum)

(defcustom deskmate-sleep-delay 60
  "Seconds of inactivity before the pet sleeps."
  :type 'number)

(defcustom deskmate-action-duration 10
  "Seconds between animation choices and duration of temporary reactions."
  :type 'number)

(defcustom deskmate-follow-compilation t
  "Whether compilation processes drive the pet's working and result states."
  :type 'boolean)

(defcustom deskmate-labels
  '((idle . "陪你摸鱼") (sleeping . "打个盹…") (thinking . "让我想想…")
    (working . "一起加油！") (waiting . "等你回来") (success . "完成啦！")
    (error . "再试一次吧") (happy . "摸摸头～"))
  "Labels displayed for each companion state."
  :type '(alist :key-type symbol :value-type string))

(defvar deskmate-mode nil)


(defcustom deskmate-pack-file
  (let ((file (expand-file-name "pack.json" deskmate--directory)))
    (and (file-readable-p file) file))
  "Data-only character pack manifest.  Set to nil for a legacy GIF directory."
  :type '(choice (const nil) file))

(defcustom deskmate-reduced-motion nil
  "Show still frames and change actions only when the state changes."
  :type 'boolean)

(defcustom deskmate-remember-position t
  "Restore the pet's normalized text-area position across mode toggles."
  :type 'boolean)

(defcustom deskmate-state-file
  (locate-user-emacs-file "deskmate/state.json")
  "JSON preference file, or nil to disable disk persistence."
  :type '(choice (const nil) file))

(defcustom deskmate-history-limit 100
  "Maximum number of complete messages retained for the current instance."
  :type '(integer 1 10000))

(defcustom deskmate-bubble-max-lines 8
  "Maximum bubble lines before scrolling, further limited by window space.
Short messages use only the height they need."
  :type '(integer 1 20))


(defcustom deskmate-jobs nil
  "Jobs enabled by the jobs plugin."
  :type '(repeat symbol))

(defcustom deskmate-rules nil
  "Rules evaluated against job results."
  :type 'sexp)

(defcustom deskmate-job-directory nil
  "Optional directory containing user-defined job files."
  :type '(choice (const nil) directory))

(provide 'deskmate-custom)
;;; deskmate-custom.el ends here
