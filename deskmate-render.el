;;; deskmate-render.el --- Instance-owned display context -*- lexical-binding: t; -*-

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

;; Bind the existing renderer to instance-owned resources.  Bindings are local
;; to one entry point, so nested commands share a view and cleanup is saved.

;;; Code:
(require 'deskmate-model)

(defvar deskmate-view-mode-map (make-sparse-keymap)
  "Keymap for direct interactions with the pet.")

(cl-defstruct (deskmate-view (:constructor deskmate--make-view))
	      buffer frame parent window timer refresh-timer image (bubble-height 0)
	      (bubble-max-width 0)
	      (bubble-images (make-hash-table :test #'equal))
	      animation state override (next-action 0) compilations manual-position
	      dragging crop-data image-slice sprite-height sprite-width display-width
	      pack text bubble-action bubble-format (dirty t) hidden bubble-process pending-bubble
	      (bubble-lines nil) (bubble-offset 0) (bubble-follow t) bubble-wrap-key bubble-all-lines
              position-data (sequence 0) unsubscribe last-error)

(defconst deskmate--view-fields
  '(buffer frame parent window timer refresh-timer image bubble-height bubble-max-width bubble-images
	   animation state override next-action compilations manual-position
	   dragging crop-data image-slice sprite-height sprite-width display-width
	   pack text bubble-action bubble-format dirty hidden bubble-process pending-bubble bubble-lines
           bubble-offset bubble-follow bubble-wrap-key bubble-all-lines position-data
	   sequence unsubscribe last-error))

;; These special variables form a dynamically bound renderer context only.
;; Runtime ownership lives in `deskmate-view', not in global values.
(defvar deskmate--buffer nil)
(defvar deskmate--frame nil)
(defvar deskmate--parent nil)
(defvar deskmate--window nil)
(defvar deskmate--timer nil)
(defvar deskmate--refresh-timer nil)
(defvar deskmate--image nil)
(defvar deskmate--bubble-height 0)
(defvar deskmate--bubble-max-width 0)
(defvar deskmate--bubble-images (make-hash-table :test #'equal))
(defvar deskmate--animation nil)
(defvar deskmate--state nil)
(defvar deskmate--override nil)
(defvar deskmate--next-action 0)
(defvar deskmate--compilations nil)
(defvar deskmate--manual-position nil)
(defvar deskmate--dragging nil)
(defvar deskmate--crop-data nil)
(defvar deskmate--image-slice nil)
(defvar deskmate--sprite-height nil)
(defvar deskmate--sprite-width nil)
(defvar deskmate--display-width nil)
(defvar deskmate--pack nil)
(defvar deskmate--text nil)
(defvar deskmate--bubble-action nil)
(defvar deskmate--bubble-format nil)
(defvar deskmate--dirty t)
(defvar deskmate--hidden nil)
(defvar deskmate--bubble-process nil)
(defvar deskmate--pending-bubble nil)
(defvar deskmate--bubble-lines nil)
(defvar deskmate--bubble-offset 0)
(defvar deskmate--bubble-follow t)
(defvar deskmate--bubble-wrap-key nil)
(defvar deskmate--bubble-all-lines nil)
(defvar deskmate--position-data nil)
(defvar deskmate--sequence 0)
(defvar deskmate--unsubscribe nil)
(defvar deskmate--last-error nil)
(defvar deskmate--current-view nil)

(defmacro deskmate--with-view (view &rest body)
  "Evaluate BODY with VIEW's renderer resources, saving changes on exit."
  (declare (indent 1) (debug t))
  (let ((handle (gensym "view")))
    `(let* ((,handle ,view)
            (deskmate--current-view ,handle)
            ,@(mapcar (lambda (field)
                        `(,(intern (format "deskmate--%s" field))
                          (,(intern (format "deskmate-view-%s" field)) ,handle)))
                      deskmate--view-fields))
       (unwind-protect (progn ,@body)
         ,@(mapcar (lambda (field)
                     `(setf (,(intern (format "deskmate-view-%s" field)) ,handle)
                            ,(intern (format "deskmate--%s" field))))
                   deskmate--view-fields)))))

(defmacro deskmate--with-default (&rest body)
  "Evaluate BODY in the default display context, reusing nested bindings."
  (declare (indent 0) (debug t))
  `(if (or deskmate--current-view
           (null deskmate--default-instance)
           (null (deskmate-instance-view deskmate--default-instance)))
       (progn ,@body)
     (deskmate--with-view (deskmate-instance-view deskmate--default-instance)
			   ,@body)))

(provide 'deskmate-render)
;;; deskmate-render.el ends here
