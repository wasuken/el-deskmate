;;; deskmate-persist.el --- Portable display preferences -*- lexical-binding: t; -*-

;; Portions derived from elpet (MIT), https://github.com/vritser/elpet

;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; SPDX-License-Identifier: MIT

;; MIT License
;;
;; Copyright (c) 2026 PC2005-cloud
;;
;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:
;;
;; The above copyright notice and this permission notice shall be included in all
;; copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

;;; Commentary:

;; Persist a small JSON preference record, never live resources or task facts.

;;; Code:
(require 'json)
(require 'cl-lib)

(defvar deskmate-state-file)

(defun deskmate--position-record (position area width height)
  "Normalize POSITION within text AREA for a pet of WIDTH and HEIGHT."
  (when (and position area)
    (pcase-let ((`(,left ,top ,right ,bottom) area))
      (list :anchor "text-area" :x (max 0.0 (min 1.0 (/ (float (- (car position) left))
							(max 1 (- right left width)))))
            :y (max 0.0 (min 1.0 (/ (float (- (cdr position) top))
                                    (max 1 (- bottom top height)))))))))

(defun deskmate--restore-position (record areas width height)
  "Restore normalized RECORD in AREAS, clamping for WIDTH and HEIGHT."
  (when record
    (let* ((pane (plist-get record :pane))
           (area (or (and (integerp pane) (nth pane areas)) (car areas))))
      (when area
        (pcase-let ((`(,left ,top ,right ,bottom) area))
          (cons (+ left (round (* (plist-get record :x) (max 0 (- right left width)))))
                (+ top (round (* (plist-get record :y) (max 0 (- bottom top height)))))))))))

(defun deskmate--read-preferences ()
  "Read validated preferences, ignoring missing or damaged files."
  (condition-case nil
      (when (and deskmate-state-file (file-readable-p deskmate-state-file))
        (let* ((data (with-temp-buffer
                       (insert-file-contents deskmate-state-file)
                       (json-parse-buffer :object-type 'plist :array-type 'list
                                          :false-object nil :null-object nil)))
               (position (plist-get data :position)))
          (when (and (eq (plist-get data :schema-version) 1)
                     (or (null position)
                         (and (equal (plist-get position :anchor) "text-area")
                              (cl-every (lambda (key)
                                          (let ((n (plist-get position key)))
                                            (and (numberp n) (<= 0 n 1)))) '(:x :y))
                              (natnump (plist-get position :pane)))))
            data)))
    (error nil)))

(defun deskmate--write-preferences (preferences)
  "Atomically save PREFERENCES, or report a nonfatal write failure."
  (when deskmate-state-file
    (let* ((target (expand-file-name deskmate-state-file))
           (directory (file-name-directory target)) temporary)
      (condition-case err
          (progn
            (make-directory directory t)
            (setq temporary (make-temp-file (expand-file-name ".pet-" directory)))
            (with-temp-file temporary
              (insert (json-serialize preferences :null-object nil :false-object :false)))
            (rename-file temporary target t))
        (error (message "deskmate preferences: %s" (error-message-string err))))
      (when (and temporary (file-exists-p temporary)) (delete-file temporary)))))

(provide 'deskmate-persist)
;;; deskmate-persist.el ends here
