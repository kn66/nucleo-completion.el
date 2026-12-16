;;; nucleo-completion-install.el --- Install the Nucleo module  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Download and verify the module selected by nucleo-completion.

;;; Code:

(defvar nucleo-completion-module-release-repository)

(declare-function nucleo-completion--configured-module-release-tag "nucleo-completion")
(declare-function nucleo-completion--current-installed-module-file "nucleo-completion")
(declare-function nucleo-completion--dynamic-modules-supported-p "nucleo-completion")
(declare-function nucleo-completion--load-module "nucleo-completion")
(declare-function nucleo-completion--loaded-installed-module-stale-p "nucleo-completion")
(declare-function nucleo-completion--module-file-for-digest "nucleo-completion")
(declare-function nucleo-completion--module-file-in-directory "nucleo-completion")
(declare-function nucleo-completion--module-install-directory "nucleo-completion")
(declare-function nucleo-completion--module-install-triple "nucleo-completion")
(declare-function nucleo-completion--module-latest-release-p "nucleo-completion")
(declare-function nucleo-completion--module-ready-p "nucleo-completion")
(declare-function nucleo-completion--rust-library-name "nucleo-completion")

(declare-function mm-destroy-parts "mm-decode")
(declare-function mm-dissect-buffer "mm-decode")
(declare-function mm-save-part-to-file "mm-decode")
(declare-function url-retrieve-synchronously "url")
(defvar mm-attachment-file-modes)
(defvar url-http-codes)
(defvar url-http-response-status)

(defun nucleo-completion--module-asset-extension ()
  "Return the filename extension for the current platform module asset."
  (file-name-extension (nucleo-completion--rust-library-name)))

(defun nucleo-completion--module-asset-name (triple)
  "Return the GitHub Release asset name for TRIPLE."
  (format "nucleo-completion-module-%s.%s"
          triple
          (nucleo-completion--module-asset-extension)))

(defun nucleo-completion--module-release-base-url ()
  "Return the GitHub Release download base URL."
  (format "https://github.com/%s/releases/%s"
          nucleo-completion-module-release-repository
          (if (nucleo-completion--module-latest-release-p)
              "latest/download"
            (concat "download/"
                    (nucleo-completion--configured-module-release-tag)))))

(defun nucleo-completion--module-asset-url (triple &optional checksum)
  "Return the GitHub Release URL for TRIPLE.
When CHECKSUM is non-nil, return the SHA256 checksum asset URL."
  (concat (nucleo-completion--module-release-base-url)
          "/"
          (nucleo-completion--module-asset-name triple)
          (when checksum ".sha256")))

(defun nucleo-completion--download-file (url file)
  "Download URL to FILE, replacing FILE if it exists."
  (require 'url)
  (require 'mm-decode)
  (let ((buffer (url-retrieve-synchronously url t t)))
    (unless buffer
      (error "Failed to download %s" url))
    (unwind-protect
        (with-current-buffer buffer
          (let ((status (and (boundp 'url-http-response-status)
                             url-http-response-status)))
            (unless (or (not status)
                        (and (>= status 200) (< status 300))
                        (= status 304))
              (let ((desc (and (boundp 'url-http-codes)
                               (nth 2 (assq status url-http-codes)))))
                (error "Failed to download %s: HTTP %s%s"
                       url status (if desc (format " %s" desc) "")))))
          (let ((handle (mm-dissect-buffer t))
                (mm-attachment-file-modes (default-file-modes)))
            (unwind-protect
                (mm-save-part-to-file handle file)
              (mm-destroy-parts handle))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun nucleo-completion--sha256-from-file (file)
  "Return the first SHA256 digest found in FILE."
  (save-match-data
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (unless (re-search-forward "\\b[0-9a-fA-F]\\{64\\}\\b" nil t)
        (error "No SHA256 digest found in %s" file))
      (downcase (match-string 0)))))

(defun nucleo-completion--file-sha256 (file)
  "Return the SHA256 digest of FILE contents."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun nucleo-completion--verify-sha256 (file checksum-file)
  "Return FILE's digest, signaling if it differs from CHECKSUM-FILE."
  (let ((expected (nucleo-completion--sha256-from-file checksum-file))
        (actual (nucleo-completion--file-sha256 file)))
    (unless (string= expected actual)
      (error "SHA256 mismatch for %s: expected %s, got %s"
             file expected actual))
    actual))

(defun nucleo-completion--activate-installed-module
    (module-temp directory library digest)
  "Select verified MODULE-TEMP in DIRECTORY for LIBRARY and DIGEST.
Store binaries under immutable digest-qualified names, preserving loaded
DLLs and allowing identical downloads to reuse an existing file.  Commit
the small current selector only after the binary is ready.  Both renames
stay inside DIRECTORY so they cannot fall back to cross-filesystem copies.
Old binaries remain because another Emacs process may still use them."
  (let ((destination (nucleo-completion--module-file-for-digest
                      directory library digest))
        (selector-temp (make-temp-file
                        (expand-file-name ".nucleo-current-" directory))))
    (unwind-protect
        (progn
          (if (file-exists-p destination)
              (unless (string= digest
                               (nucleo-completion--file-sha256 destination))
                (error "Installed module checksum mismatch: %s" destination))
            ;; Never replace an existing binary, including one held open by
            ;; Windows.  A concurrent installer may have published it first.
            (condition-case err
                (rename-file module-temp destination nil)
              (file-already-exists
               (unless (string= digest
                                (nucleo-completion--file-sha256 destination))
                 (signal (car err) (cdr err))))))
          (with-temp-file selector-temp
            (insert digest "\n"))
          (rename-file selector-temp (expand-file-name "current" directory) t)
          destination)
      (when (file-exists-p selector-temp)
        (delete-file selector-temp)))))

;;;###autoload
(defun nucleo-completion-install-module (&optional force no-confirm)
  "Download and install the Rust dynamic module for this platform.
The module is downloaded from GitHub Releases only after
confirmation, unless NO-CONFIRM is non-nil.  The default release
matches `nucleo-completion-required-module-version'.  With prefix
argument FORCE, reinstall an existing module.  Different contents are
stored in a new file so a loaded Windows DLL is never overwritten."
  (interactive "P")
  (require 'nucleo-completion)
  (unless (nucleo-completion--dynamic-modules-supported-p)
    (user-error "This Emacs was built without dynamic module support"))
  (let* ((module-loaded (or (featurep 'nucleo-completion-module)
                            (nucleo-completion--module-ready-p)))
         (triple (or (nucleo-completion--module-install-triple)
                     (user-error
                      "No prebuilt module is published for %s"
                      system-configuration)))
         (library (nucleo-completion--rust-library-name))
         (directory (nucleo-completion--module-install-directory triple))
         (destination (nucleo-completion--module-file-in-directory
                       directory library))
         (asset-url (nucleo-completion--module-asset-url triple))
         (checksum-url (nucleo-completion--module-asset-url triple t)))
    (when (and (file-exists-p destination)
               (not force)
               (not no-confirm))
      (unless (yes-or-no-p
               (format "Replace existing nucleo-completion module at %s? "
                       destination))
        (user-error "Module installation cancelled")))
    (when (and (file-exists-p destination)
               (not force)
               no-confirm)
      (user-error "Module already exists at %s" destination))
    (unless no-confirm
      (unless (yes-or-no-p
               (format
                "Download nucleo-completion module for %s from %s to %s? "
                triple asset-url destination))
        (user-error "Module installation cancelled")))
    (make-directory directory t)
    (let (module-temp checksum-temp)
      (unwind-protect
          (progn
            (setq module-temp
                  (make-temp-file
                   (expand-file-name ".nucleo-module-" directory))
                  checksum-temp
                  (make-temp-file "nucleo-completion-module-sha256-"))
            (nucleo-completion--download-file checksum-url checksum-temp)
            (nucleo-completion--download-file asset-url module-temp)
            (let ((digest (nucleo-completion--verify-sha256
                           module-temp checksum-temp)))
              (setq destination
                    (nucleo-completion--activate-installed-module
                     module-temp directory library digest)))
            (if module-loaded
                (message
                 "nucleo-completion: installed %s; restart Emacs to use it"
                 destination)
              (nucleo-completion--load-module)
              (if (nucleo-completion--module-ready-p)
                  (message "nucleo-completion: installed and loaded %s"
                           destination)
                (display-warning
                 'nucleo-completion
                 (format
                  "Installed %s, but it could not be loaded. Check load errors."
                  destination)
                 :warning)))
            destination)
        (when (and module-temp (file-exists-p module-temp))
          (delete-file module-temp))
        (when (and checksum-temp (file-exists-p checksum-temp))
          (delete-file checksum-temp))))))

;;;###autoload
(defun nucleo-completion-ensure-module (&optional force no-confirm)
  "Ensure the Rust dynamic module is installed and loaded.
If the module API is already available from the configured release,
do nothing.  Otherwise, try loading a module from the normal
search paths.  If that still does not make the module API
available, or only an older installed release could be loaded,
download and install a prebuilt module for the current platform.

When called interactively, ask before downloading or replacing a
module.  With prefix argument FORCE, replace an existing installed
module.  Lisp calls install without confirmation because calling
this function is an explicit opt-in; NO-CONFIRM non-nil also skips
confirmation for wrapper commands.

Return non-nil when the module API is available after the attempt."
  (interactive "P")
  (require 'nucleo-completion)
  (let ((interactive (called-interactively-p 'interactive)))
    (unless (nucleo-completion--module-ready-p)
      (unless (nucleo-completion--dynamic-modules-supported-p)
        (user-error "This Emacs was built without dynamic module support"))
      (nucleo-completion--load-module))
    (when (or (not (nucleo-completion--module-ready-p))
              force
              (nucleo-completion--loaded-installed-module-stale-p))
      (let* ((destination (nucleo-completion--current-installed-module-file))
             (skip-confirm (or no-confirm (not interactive)))
             (replace-existing
              (and skip-confirm destination (file-exists-p destination))))
        (nucleo-completion-install-module
         (or force replace-existing)
         skip-confirm))))
  (nucleo-completion--module-ready-p))

(provide 'nucleo-completion-install)
;;; nucleo-completion-install.el ends here
