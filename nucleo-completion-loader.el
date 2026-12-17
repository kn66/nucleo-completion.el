;;; nucleo-completion-loader.el --- Load the Nucleo module  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Locate the Rust module and check its compatibility with nucleo-completion.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst nucleo-completion--directory
  (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name))
  "Package directory used for bundled and development module paths.")

(declare-function nucleo-completion-module-version
                  "ext:nucleo-completion-module")

(defcustom nucleo-completion-module-file nil
  "Rust dynamic module file to load instead of searching automatically.
Set this before loading `nucleo-completion'.  When non-nil, Emacs
tries only this file, reports failures and skips installation prompts.
Restart Emacs to switch an already loaded module."
  :type '(choice (const :tag "Search automatically" nil) file)
  :group 'nucleo-completion)

(defcustom nucleo-completion-report-module-load-errors nil
  "Whether to report automatic module search failures with `message'.
Load failures are always saved in
`nucleo-completion-module-load-errors'."
  :type 'boolean
  :group 'nucleo-completion)

(defcustom nucleo-completion-module-directory
  (locate-user-emacs-file "nucleo-completion/modules/")
  "Directory where `nucleo-completion-install-module' stores modules."
  :type 'directory
  :group 'nucleo-completion)

(defcustom nucleo-completion-module-release-repository
  "kn66/nucleo-completion.el"
  "GitHub OWNER/REPO used by `nucleo-completion-install-module'."
  :type 'string
  :group 'nucleo-completion)

(defconst nucleo-completion-required-module-version "0.1.21"
  "Version of the prebuilt Rust module expected by this package.")

(defcustom nucleo-completion-module-release-tag nil
  "GitHub Release tag used by `nucleo-completion-install-module'.
When nil, the installer downloads the release matching
`nucleo-completion-required-module-version'.  The value `latest'
uses GitHub's latest release URL."
  :type '(choice (const :tag "Package-matched release" nil)
                 (const :tag "Latest release" latest)
                 (string :tag "Release tag"))
  :group 'nucleo-completion)

(defcustom nucleo-completion-module-install-policy 'manual
  "How to handle a missing Rust dynamic module.
The value `manual' never prompts automatically; users can run
`nucleo-completion-install-module' explicitly.  The value `prompt'
asks once in interactive sessions when no module is available.  Nil
never prompts."
  :type '(choice (const :tag "Manual command only" manual)
                 (const :tag "Ask once when loaded interactively" prompt)
                 (const :tag "Never ask" nil))
  :group 'nucleo-completion)

(defvar nucleo-completion-module-load-errors nil
  "Dynamic module load failures from the last load attempt.
Each entry has the form (FILE . MESSAGE).")

;; The compiler cannot see the definitions inside the load-history guard.
(eval-when-compile
  (defvar nucleo-completion--loaded-module-file)
  (defvar nucleo-completion--native-pattern-groups)
  (defvar nucleo-completion--native-cache-scan))

;; Emacs keeps the native module resident when Lisp is unloaded.  Keep
;; its path and capabilities out of the loader's `load-history' entry.
(let ((current-load-list nil))
  (defvar nucleo-completion--loaded-module-file nil
    "File name of the dynamic module loaded by `nucleo-completion--load-module'.")

  (defvar nucleo-completion--native-cache-scan nil
    "Set by modules that build a candidate snapshot during scoring.")

  (defvar nucleo-completion--native-pattern-groups nil
    "Set by modules that accept Nucleo patterns in language match groups."))

(defvar nucleo-completion--stale-module-warning-shown nil
  "Non-nil after warning about an older installed dynamic module.")

(defvar nucleo-completion--module-version-warning-shown nil
  "Non-nil after warning about an incompatible loaded dynamic module.")

(defconst nucleo-completion--prebuilt-release-triples
  '("x86_64-unknown-linux-gnu"
    "x86_64-apple-darwin"
    "aarch64-apple-darwin"
    "x86_64-pc-windows-msvc")
  "Target triples currently published as GitHub Release assets.")

(defun nucleo-completion--rust-library-name ()
  "Return Cargo's dynamic library file name for this platform."
  (pcase system-type
    ('windows-nt "nucleo_completion_module.dll")
    ('darwin "libnucleo_completion_module.dylib")
    (_ "libnucleo_completion_module.so")))

(defun nucleo-completion--platform-triples ()
  "Return target triples for this Emacs, or nil for an unknown OS or CPU."
  (let* ((config (downcase (or system-configuration "")))
         (cpu (pcase (car (split-string config "-"))
                ((or "aarch64" "arm64") 'aarch64)
                ((or "x86_64" "amd64") 'x86_64))))
    (pcase (cons system-type cpu)
      ('(darwin . aarch64) '("aarch64-apple-darwin"))
      ('(darwin . x86_64) '("x86_64-apple-darwin"))
      ('(windows-nt . aarch64) '("aarch64-pc-windows-msvc"))
      ('(windows-nt . x86_64)
       (if (string-match-p "mingw\\|gnu" config)
           '("x86_64-pc-windows-gnu" "x86_64-pc-windows-msvc")
         '("x86_64-pc-windows-msvc" "x86_64-pc-windows-gnu")))
      ('(gnu/linux . aarch64)
       '("aarch64-unknown-linux-gnu" "aarch64-unknown-linux-musl"))
      ('(gnu/linux . x86_64)
       '("x86_64-unknown-linux-gnu" "x86_64-unknown-linux-musl")))))

(defun nucleo-completion--prebuilt-module-directories ()
  "Return prebuilt module directories for the current platform."
  (mapcar (lambda (triple)
            (expand-file-name (concat "bin/" triple) nucleo-completion--directory))
          (nucleo-completion--platform-triples)))

(defun nucleo-completion--required-module-release-tag ()
  "Return the GitHub Release tag matching this package's module version."
  (if (string-prefix-p "v" nucleo-completion-required-module-version)
      nucleo-completion-required-module-version
    (concat "v" nucleo-completion-required-module-version)))

(defun nucleo-completion--module-latest-release-p ()
  "Return non-nil when the installer should use GitHub's latest release URL."
  (eq nucleo-completion-module-release-tag 'latest))

(defun nucleo-completion--configured-module-release-tag ()
  "Return the concrete GitHub Release tag selected for module install."
  (if (and (stringp nucleo-completion-module-release-tag)
           (not (string-empty-p nucleo-completion-module-release-tag)))
      nucleo-completion-module-release-tag
    (nucleo-completion--required-module-release-tag)))

(defun nucleo-completion--module-release-directory-name ()
  "Return the local directory name for the configured module release."
  (if (nucleo-completion--module-latest-release-p)
      "latest"
    (nucleo-completion--configured-module-release-tag)))

(defun nucleo-completion--module-install-triple ()
  "Return the current platform triple supported by release assets."
  (cl-find-if
   (lambda (triple)
     (member triple nucleo-completion--prebuilt-release-triples))
   (nucleo-completion--platform-triples)))

(defun nucleo-completion--module-install-directory (triple)
  "Return the local module install directory for TRIPLE."
  (file-name-as-directory
   (expand-file-name
    (file-name-concat nucleo-completion-module-directory
                      (nucleo-completion--module-release-directory-name)
                      triple))))

(defun nucleo-completion--stale-installed-module-directories ()
  "Return installed module directories for older configured releases."
  (let ((triple (nucleo-completion--module-install-triple)))
    (when (and triple
               (file-directory-p nucleo-completion-module-directory))
      (let* ((library (nucleo-completion--rust-library-name))
             (current (directory-file-name
                       (nucleo-completion--module-install-directory triple))))
        (cl-loop for release-dir in
                 (directory-files nucleo-completion-module-directory t "\\`[^.]")
                 for module-dir = (expand-file-name triple release-dir)
                 for module-file =
                 (nucleo-completion--module-file-in-directory module-dir library)
                 when (and (file-readable-p module-file)
                           (not (string= (expand-file-name module-dir)
                                         (expand-file-name current))))
                 collect module-dir)))))

(defun nucleo-completion--installed-module-directories ()
  "Return installed module directories for the current platform."
  (let ((triple (nucleo-completion--module-install-triple)))
    (when triple
      (list (nucleo-completion--module-install-directory triple)))))

(defun nucleo-completion--development-module-directories ()
  "Return source-tree module directories used during local development."
  (list nucleo-completion--directory
        (expand-file-name "target/release" nucleo-completion--directory)
        (expand-file-name "target/debug" nucleo-completion--directory)))

(defun nucleo-completion--module-file-for-digest (directory library digest)
  "Return the immutable module path in DIRECTORY for LIBRARY and DIGEST."
  (expand-file-name
   (concat (file-name-sans-extension library) "-" digest
           "." (file-name-extension library))
   directory))

(defun nucleo-completion--module-file-in-directory (directory library)
  "Return the selected module in DIRECTORY, or the legacy LIBRARY path.
The current file contains only a SHA256 digest.  Keeping the selector
separate lets Windows installations switch binaries without renaming
or deleting a DLL that another Emacs process still has loaded.  Missing,
incomplete or invalid selectors fall back to the older fixed filename."
  (let* ((selector (expand-file-name "current" directory))
         (digest (when (file-readable-p selector)
                   (condition-case nil
                       (with-temp-buffer
                         (insert-file-contents selector nil 0 66)
                         (let ((text (string-trim (buffer-string))))
                           (when (string-match-p "\\`[0-9a-f]\\{64\\}\\'" text)
                             text)))
                     (file-error nil))))
         (selected (and digest
                        (nucleo-completion--module-file-for-digest
                         directory library digest))))
    (if (and selected (file-readable-p selected))
        selected
      (expand-file-name library directory))))

(defun nucleo-completion--module-files-in-directories (library directories)
  "Return candidate module files named LIBRARY in DIRECTORIES."
  (mapcar (lambda (directory)
            (nucleo-completion--module-file-in-directory directory library))
          directories))

(defun nucleo-completion--installed-module-release-name (file)
  "Return the local release directory name for installed module FILE.
Return nil when FILE is not under `nucleo-completion-module-directory'."
  (let* ((file (expand-file-name file))
         (triple-dir (file-name-directory file))
         (release-dir (and triple-dir
                           (file-name-directory
                            (directory-file-name triple-dir))))
         (base-dir (and release-dir
                        (file-name-directory
                         (directory-file-name release-dir))))
         (release-name (and release-dir
                            (file-name-nondirectory
                             (directory-file-name release-dir)))))
    (when (and base-dir
               (string= (file-name-as-directory (expand-file-name base-dir))
                        (file-name-as-directory
                         (expand-file-name nucleo-completion-module-directory))))
      release-name)))

(defun nucleo-completion--installed-module-stale-p (file)
  "Return non-nil when installed module FILE is not for the configured release."
  (let ((release (nucleo-completion--installed-module-release-name file)))
    (and release
         (not (string= release
                       (nucleo-completion--module-release-directory-name))))))

(defun nucleo-completion--loaded-installed-module-stale-p ()
  "Return non-nil when the loaded installed module is for an older release."
  (and nucleo-completion--loaded-module-file
       (nucleo-completion--installed-module-stale-p
        nucleo-completion--loaded-module-file)))

(defun nucleo-completion--loaded-module-version ()
  "Return the loaded Rust module version string, or nil."
  (when (fboundp 'nucleo-completion-module-version)
    (let ((version (ignore-errors (nucleo-completion-module-version))))
      (and (stringp version) version))))

(defun nucleo-completion--loaded-module-version-compatible-p ()
  "Return non-nil when the loaded Rust module version is compatible.
Test doubles that define the candidate API without loading the
dynamic module are accepted so unit tests can exercise the module
call path without a built binary."
  (and (fboundp 'nucleo-completion-candidates)
       (let ((version (nucleo-completion--loaded-module-version)))
         (if version
             (string= version nucleo-completion-required-module-version)
           (not (featurep 'nucleo-completion-module))))))

(defun nucleo-completion--maybe-warn-incompatible-loaded-module ()
  "Warn once when the loaded Rust module version is incompatible."
  (when (and (not nucleo-completion--module-version-warning-shown)
             (fboundp 'nucleo-completion-candidates)
             (not (nucleo-completion--loaded-module-version-compatible-p)))
    (setq nucleo-completion--module-version-warning-shown t)
    (display-warning
     'nucleo-completion
     (format
      (concat
       "Loaded Rust module version %s, but this package expects %s. "
       "Install the matching module and restart Emacs.")
      (or (nucleo-completion--loaded-module-version) "unknown")
      nucleo-completion-required-module-version)
     :warning)))

(defun nucleo-completion--current-installed-module-file ()
  "Return the current configured installed module file, or nil."
  (let ((triple (nucleo-completion--module-install-triple)))
    (when triple
      (nucleo-completion--module-file-in-directory
       (nucleo-completion--module-install-directory triple)
       (nucleo-completion--rust-library-name)))))

(defun nucleo-completion--maybe-warn-stale-loaded-module ()
  "Warn once when an older installed dynamic module was loaded."
  (when (and (not nucleo-completion--stale-module-warning-shown)
             (nucleo-completion--loaded-installed-module-stale-p))
    (setq nucleo-completion--stale-module-warning-shown t)
    (display-warning
     'nucleo-completion
     (format
      (concat
       "Loaded module release %s, but this package expects module release %s. "
       "Run M-x nucleo-completion-install-module and restart Emacs.")
      (nucleo-completion--installed-module-release-name
       nucleo-completion--loaded-module-file)
      (nucleo-completion--module-release-directory-name))
     :warning)))

(defun nucleo-completion--dynamic-modules-supported-p ()
  "Return non-nil when this Emacs can load dynamic modules."
  (and (fboundp 'module-load)
       (boundp 'module-file-suffix)))

(defun nucleo-completion--module-candidates ()
  "Return candidate paths for the Rust dynamic module."
  (cond
   ((not (nucleo-completion--dynamic-modules-supported-p)) nil)
   (nucleo-completion-module-file
    (list (expand-file-name nucleo-completion-module-file)))
   (t
    (let* ((library (nucleo-completion--rust-library-name))
           (preferred-directories
            (append
             (nucleo-completion--installed-module-directories)
             (nucleo-completion--prebuilt-module-directories)
             (nucleo-completion--development-module-directories)))
           (preferred-files
            (nucleo-completion--module-files-in-directories
             library preferred-directories))
           (load-path-files
            (list
             (locate-file "nucleo-completion-module"
                          load-path (list module-file-suffix))
             (locate-library library)))
           (stale-files
            (nucleo-completion--module-files-in-directories
             library
             (nucleo-completion--stale-installed-module-directories))))
      (delete-dups
       (delq nil (append preferred-files load-path-files stale-files)))))))

(defun nucleo-completion--load-module ()
  "Load the Rust dynamic module when it is available."
  (when (and (nucleo-completion--dynamic-modules-supported-p)
             (not (featurep 'nucleo-completion-module)))
    (setq nucleo-completion-module-load-errors nil)
    (let ((loaded nil))
      (catch 'loaded
        (dolist (file (nucleo-completion--module-candidates))
          ;; Let module-load diagnose a missing or unreadable explicit file.
          (when (or nucleo-completion-module-file (file-readable-p file))
            (condition-case err
                (progn
                  ;; Keep the module's `provide' out of the caller's load
                  ;; history so reloading Lisp won't initialize Rust twice.
                  (let ((current-load-list nil))
                    (module-load file))
                  (setq loaded t
                        nucleo-completion--loaded-module-file file)
                  (nucleo-completion--maybe-warn-stale-loaded-module)
                  (nucleo-completion--maybe-warn-incompatible-loaded-module)
                  (throw 'loaded t))
              (error
               (push (cons file (error-message-string err))
                     nucleo-completion-module-load-errors))))))
      (setq nucleo-completion-module-load-errors
            (nreverse nucleo-completion-module-load-errors))
      (when (and (not loaded)
                 (or nucleo-completion-module-file
                     nucleo-completion-report-module-load-errors)
                 nucleo-completion-module-load-errors)
        (message
         "nucleo-completion: failed to load dynamic module: %s"
         (mapconcat
          (lambda (entry)
            (format "%s: %s" (car entry) (cdr entry)))
          nucleo-completion-module-load-errors
          "; "))))))

(defun nucleo-completion--module-ready-p ()
  "Return non-nil when the current Rust module provides a compatible API."
  (prog1 (nucleo-completion--loaded-module-version-compatible-p)
    (nucleo-completion--maybe-warn-incompatible-loaded-module)))

(defun nucleo-completion--module-supports-history-p ()
  "Return non-nil when the Rust module supports history tie sorting."
  (and (nucleo-completion--module-ready-p)
       (fboundp 'nucleo-completion-candidates-with-history)))

(provide 'nucleo-completion-loader)
;;; nucleo-completion-loader.el ends here
