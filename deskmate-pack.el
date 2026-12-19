;;; deskmate-pack.el --- Character-pack installation -*- lexical-binding: t; -*-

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

;; Install a character pack from a local archive or directory.
;; The full pack is deliberately not tracked in git: this module only
;; touches a local archive or directory, and never downloads anything.

;;; Code:

(require 'tar-mode)
(require 'deskmate)

(declare-function deskmate--save-preferences "deskmate-view" ())

(defconst deskmate--pack-official-sha256
  "337babf472082d4b187fdb24876df0a6d1abcf67833dd76e54d5df11fdb60f25"
  "SHA-256 of the original full character pack archive.")

(defcustom deskmate-pack-install-directory
  (locate-user-emacs-file "deskmate/packs/")
  "Directory where installed character packs are unpacked."
  :type 'directory :group 'deskmate)

(defun deskmate--pack-sha256 (file)
  "Return the SHA-256 of FILE as a lowercase hex string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun deskmate--pack-safe-entry-p (name)
  "Return non-nil when archive entry NAME stays inside the extraction root."
  (and (stringp name)
       (> (length name) 0)
       (not (file-name-absolute-p name))
       (not (string-match-p "\\`[~/]" name))
       (not (string-match-p "\\\\" name))
       (not (member ".." (split-string name "/")))))

(defun deskmate--pack-extract (archive destination)
  "Validate and extract ARCHIVE into DESTINATION.
The caller is responsible for the checksum; this function refuses entries
that could escape DESTINATION."
  (make-directory destination t)
  (with-temp-buffer
    (condition-case err
        (insert-file-contents archive)
      (error (user-error "Cannot read pack archive: %s"
                         (error-message-string err))))
    (tar-mode)
    (dolist (entry tar-parse-info)
      (let ((name (tar-header-name entry)))
        (unless (deskmate--pack-safe-entry-p name)
          (user-error "Unsafe path in pack archive: %s" name))))
    (let ((default-directory (file-name-as-directory destination)))
      (tar-untar-buffer))))

(defun deskmate--pack-manifest (directory)
  "Return the single pack.json below DIRECTORY."
  (let ((files (directory-files-recursively directory "\\`pack\\.json\\'")))
    (cond ((null files) (user-error "No pack.json in the installed files"))
          ((cdr files) (user-error "Multiple pack.json files in the installed files"))
          (t (car files)))))

(defun deskmate--pack-copy-contents (root target)
  "Copy the contents of pack ROOT into TARGET."
  (make-directory target t)
  (copy-directory (file-name-as-directory root) target nil t t))

;;;###autoload
(defun deskmate-install-pack (source)
  "Install the character pack at SOURCE and return its manifest path.
SOURCE is a local pack directory or a .tar.gz archive.
The original full pack checksum is verified; a different
archive requires confirmation.  The command extracts into
`deskmate-pack-install-directory', points `deskmate-pack-file' at the installed
manifest, and restarts `deskmate-mode' when it is active."
  (interactive "fCharacter pack archive or directory: ")
  (let* ((source (expand-file-name source))
         (archive (not (file-directory-p source))))
    (unless (file-exists-p source)
      (user-error "Character pack not found: %s" source))
    (when (and archive
               (file-regular-p source)
               (not (equal (deskmate--pack-sha256 source)
                           deskmate--pack-official-sha256))
               (not (yes-or-no-p
                     "Archive checksum differs from the official full pack; install anyway? ")))
      (user-error "Character pack installation cancelled"))
    (let ((temporary (and archive (make-temp-file "deskmate-pack-extract-" t))))
      (unwind-protect
          (let* ((root (if archive
                           (progn
                             (deskmate--pack-extract source temporary)
                             temporary)
                         source))
                 (manifest (deskmate--pack-manifest root))
                 (pack (deskmate-load-pack manifest))
                 (id (deskmate-pack-id pack))
                 (target (expand-file-name id deskmate-pack-install-directory))
                 (installed-manifest (expand-file-name "pack.json" target))
                 (active (and (boundp 'deskmate-mode) deskmate-mode)))
            (unless (string-match-p "\\`[a-zA-Z0-9_-]+\\'" id)
              (user-error "Invalid pack id: %s" id))
            (when (file-in-directory-p (file-name-directory manifest) target)
              (user-error "Pack is already installed at %s" target))
            (when (file-exists-p target)
              (unless (yes-or-no-p (format "Replace installed pack %s? " target))
                (user-error "Character pack installation cancelled"))
              (delete-directory target t))
            (deskmate--pack-copy-contents (file-name-directory manifest) target)
            (when active (deskmate-mode -1))
            (setq deskmate-pack-file installed-manifest)
            (when active
              (deskmate-mode 1)
              (deskmate--save-preferences))
            (message "Installed %s; character pack is now %s" id installed-manifest)
            installed-manifest)
        (when (and temporary (file-exists-p temporary))
          (delete-directory temporary t))))))

(provide 'deskmate-pack)
;;; deskmate-pack.el ends here
