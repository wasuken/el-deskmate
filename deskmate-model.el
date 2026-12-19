;;; deskmate-model.el --- Companion instances -*- lexical-binding: t; -*-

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

;; Instance-local facts and lifecycle.  This module does not create windows.

;;; Code:

(require 'cl-lib)

(cl-defstruct (deskmate-instance (:constructor deskmate--make-instance))
	      id (generation 0) (alive t) (revision 0) view pack
	      (sources (make-hash-table :test #'equal))
	      (epochs (make-hash-table :test #'equal))
	      (activities (make-hash-table :test #'equal))
	      (requests (make-hash-table :test #'equal))
	      messages history subscribers (serial 0))

(defvar deskmate--instances (make-hash-table :test #'equal))
(defvar deskmate--default-instance nil)
(defvar deskmate--destroy-functions nil
  "Functions called with an invalidated instance to release its resources.")
(defvar deskmate--clock #'float-time
  "Function returning the current time in seconds; replaceable in tests.")

(defun deskmate--now ()
  "Return the current time through the configurable clock."
  (funcall deskmate--clock))

(defun deskmate--resolve (pet)
  "Resolve PET, an instance, ID, or nil for the default, to a live instance."
  (let ((instance (cond ((deskmate-instance-p pet) pet)
                        ((null pet) deskmate--default-instance)
                        (t (gethash pet deskmate--instances)))))
    (and instance (deskmate-instance-alive instance) instance)))

(defun deskmate-default-instance ()
  "Return the live default instance, or nil."
  (deskmate--resolve nil))

(defun deskmate-create (&optional id)
  "Create a model instance named ID and return its handle.
This does not open a window.  `deskmate-mode' attaches the default display.
An omitted ID generates a unique name; duplicate live IDs are rejected."
  (setq id (or id (symbol-name (gensym "pet-"))))
  (unless (and (stringp id) (> (length id) 0))
    (user-error "Pet ID must be a nonempty string"))
  (when (deskmate--resolve id) (user-error "Pet already exists: %s" id))
  (let ((pet (deskmate--make-instance :id (copy-sequence id))))
    (puthash (deskmate-instance-id pet) pet deskmate--instances)
    pet))

(defun deskmate-destroy (&optional pet)
  "Invalidate PET and release its resources.  Repeated calls are harmless."
  (when-let* ((instance (deskmate--resolve pet)))
    ;; Invalidate before cleanup so late callbacks cannot revive the instance.
    (setf (deskmate-instance-alive instance) nil)
    (cl-incf (deskmate-instance-generation instance))
    (remhash (deskmate-instance-id instance) deskmate--instances)
    (run-hook-with-args 'deskmate--destroy-functions instance)
    (clrhash (deskmate-instance-sources instance))
    (clrhash (deskmate-instance-epochs instance))
    (clrhash (deskmate-instance-activities instance))
    (clrhash (deskmate-instance-requests instance))
    (setf (deskmate-instance-subscribers instance) nil
          (deskmate-instance-messages instance) nil)
    (when (eq instance deskmate--default-instance)
      (setq deskmate--default-instance nil))
    t))

(defun deskmate--new-id (pet prefix)
  "Return a unique request ID for PET using PREFIX."
  (format "%s-%s-%d" (deskmate-instance-id pet) prefix
          (cl-incf (deskmate-instance-serial pet))))

(defun deskmate--copy-data (value)
  "Copy data VALUE, including mutable strings, for API boundaries."
  (cond ((consp value) (cons (deskmate--copy-data (car value))
                             (deskmate--copy-data (cdr value))))
        ((stringp value) (copy-sequence value))
        ((vectorp value) (vconcat (mapcar #'deskmate--copy-data value)))
        (t value)))

(defun deskmate--publish (pet event)
  "Notify PET's subscribers of EVENT, isolating errors and mutable data."
  (cl-incf (deskmate-instance-revision pet))
  (dolist (callback (copy-sequence (deskmate-instance-subscribers pet)))
    (condition-case err
        (funcall callback (deskmate--copy-data event))
      (error (message "deskmate subscriber: %s" (error-message-string err))))))

(defun deskmate-subscribe (callback &optional pet)
  "Subscribe CALLBACK to PET's changes; return an unsubscribe function."
  (let ((instance (or (deskmate--resolve pet) (user-error "Pet is not active"))))
    (unless (functionp callback) (user-error "Subscriber must be a function"))
    (push callback (deskmate-instance-subscribers instance))
    (lambda ()
      (setf (deskmate-instance-subscribers instance)
            (remq callback (deskmate-instance-subscribers instance))))))

(provide 'deskmate-model)
;;; deskmate-model.el ends here
