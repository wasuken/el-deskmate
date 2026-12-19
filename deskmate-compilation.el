;;; deskmate-compilation.el --- Local activity adapter -*- lexical-binding: t; -*-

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

;; Compilation is a registered source, independent of future host adapters.

;;; Code:
(require 'compile)
(require 'deskmate-events)
(require 'deskmate-render)
(defvar deskmate-mode)
(defvar deskmate-follow-compilation)
(declare-function deskmate--tick "deskmate-view")
(declare-function deskmate-set-state "deskmate-core" (state &optional seconds))

(defun deskmate--compilation-event (kind process)
  "Submit KIND for tracked compilation PROCESS in the default instance."
  (when (deskmate--resolve nil)
    (let ((id (process-get process 'deskmate-activity)))
      (when id
        (cl-incf deskmate--sequence)
        (deskmate-emit
         (list :schema-version 1 :pet-id (deskmate-instance-id deskmate--default-instance)
               :source-id "compilation" :source-epoch (process-get process 'deskmate-epoch) :sequence deskmate--sequence
               :event-id (format "compilation-%d" deskmate--sequence)
               :activity-id id :kind kind)
         deskmate--default-instance)))))

(defun deskmate--compilation-start (process)
  "Record compilation PROCESS as an independent activity."
  (deskmate--with-default
   (when (and deskmate-mode deskmate-follow-compilation)
     (unless (memq process deskmate--compilations)
       (push process deskmate--compilations)
       (when (deskmate--resolve nil)
         (unless (gethash "compilation" (deskmate-instance-sources deskmate--default-instance))
           (deskmate-register-source "compilation"))
         (process-put process 'deskmate-epoch
                      (plist-get (gethash "compilation"
                                          (deskmate-instance-sources deskmate--default-instance)) :epoch))
         (process-put process 'deskmate-activity
                      (deskmate--new-id deskmate--default-instance "compile"))
         (deskmate--compilation-event 'started process)))
     (deskmate--tick))))

(defun deskmate--compilation-finish (buffer status)
  "End only the activity associated with compilation BUFFER and STATUS."
  (deskmate--with-default
   (when (and deskmate-mode deskmate-follow-compilation)
     (let ((tracked (cl-find buffer deskmate--compilations :key #'process-buffer)))
       (when tracked
         (setq deskmate--compilations (delq tracked deskmate--compilations))
         (if (deskmate--resolve nil)
             (progn
               (deskmate--compilation-event
                (cond ((string-match-p "\\`finished" status) 'finished)
                      ((string-match-p "\\`\\(?:interrupt\\|killed\\|terminated\\)" status) 'cancelled)
                      (t 'failed)) tracked)
               (deskmate--tick))
           (unless deskmate--compilations
             (deskmate-set-state (if (string-match-p "\\`finished" status) 'success 'error)))))))))

(defun deskmate--reconcile-compilations ()
  "Clear vanished compilation processes and honor a disabled adapter."
  (when (deskmate--resolve nil)
    (if (not deskmate-follow-compilation)
        (when (gethash "compilation" (deskmate-instance-sources deskmate--default-instance))
          (deskmate-unregister-source "compilation")
          (setq deskmate--compilations nil))
      (dolist (process (copy-sequence deskmate--compilations))
        (unless (process-live-p process)
          (deskmate--compilation-event 'cancelled process)
          (setq deskmate--compilations (delq process deskmate--compilations)))))))

(provide 'deskmate-compilation)
;;; deskmate-compilation.el ends here
