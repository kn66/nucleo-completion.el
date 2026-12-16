;;; nucleo-completion.el --- Nucleo-backed completion style  -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Nobu <https://github.com/kn66>
;; Assisted-by: OpenAI Codex:gpt-5
;; Version: 0.1.21
;; Package-Requires: ((emacs "29.1"))
;; Keywords: matching, convenience
;; URL: https://github.com/kn66/nucleo-completion.el
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Fuzzy completion style backed by the Rust nucleo-matcher crate.
;;
;; Build the dynamic module with:
;;
;;   cargo build --release
;;
;; Then add this directory to `load-path' and prepend `nucleo' to
;; `completion-styles'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function completion--merge-suffix "minibuffer")
(declare-function completion-pcm--filename-try-filter "minibuffer" (all))
(declare-function nucleo-completion-candidates
                  "ext:nucleo-completion-module"
                  (pattern candidates ignore-case sort-ties-by-length
                           sort-ties-alphabetically highlight-limit
                           return-all-scores))
(declare-function nucleo-completion-candidates-with-history
                  "ext:nucleo-completion-module"
                  (pattern candidates ignore-case sort-ties-by-length
                           sort-ties-alphabetically history-ranks
                           highlight-limit return-all-scores))
(declare-function nucleo-completion-candidates-with-regexp-groups
                  "ext:nucleo-completion-module"
                  (pattern candidates ignore-case sort-ties-by-length
                           sort-ties-alphabetically history-ranks
                           highlight-limit return-all-scores regexp-groups))
(declare-function nucleo-completion-candidates-with-options
                  "ext:nucleo-completion-module"
                  (pattern candidates ignore-case sort-ties-by-length
                           sort-ties-alphabetically history-entries
                           highlight-limit return-all-scores regexp-groups
                           regexp-priority include-regexp-top-info))
(declare-function nucleo-completion-module-version
                  "ext:nucleo-completion-module")
(declare-function nucleo-completion-migemo-regexp
                  "ext:nucleo-completion-module" (term))
(declare-function nucleo-completion-migemo-load-dictionary
                  "ext:nucleo-completion-module" (path))
(declare-function nucleo-completion-migemo-matcher
                  "ext:nucleo-completion-module" (term dictionaries))
(declare-function nucleo-completion-pinyin-regexp
                  "ext:nucleo-completion-module" (term))
(declare-function nucleo-completion-hangul-regexp
                  "ext:nucleo-completion-module" (term))
(declare-function nucleo-completion-language-matcher
                  "ext:nucleo-completion-module" (language term))
(declare-function nucleo-completion-language-match
                  "ext:nucleo-completion-module"
                  (matcher text start ignore-case))
(declare-function nucleo-completion-filename-match-priority
                  "ext:nucleo-completion-module" (matchers text ignore-case))
(declare-function nucleo-completion-language-match-priority
                  "ext:nucleo-completion-module" (matchers text ignore-case))
(defvar completion-flex-nospace)
(defvar completion-lazy-hilit)
(defvar completion-lazy-hilit-fn)
(defvar completion-regexp-list)
(defvar corfu-history)
(defvar corfu-history-mode)
(defvar minibuffer-default)
(defvar minibuffer-history-variable)
(defgroup nucleo-completion nil
  "Nucleo-backed fuzzy completion style."
  :group 'minibuffer)

(defcustom nucleo-completion-max-highlighted-completions 25
  "Number of top-ranking completions to highlight eagerly.
Large values can decrease performance."
  :type 'natnum
  :group 'nucleo-completion)

(defcustom nucleo-completion-languages '(japanese)
  "Languages to use for additional completion and Isearch matches.
Japanese uses the bundled Migemo dictionary, Chinese uses pinyin,
and Korean uses Hangul syllables and initials.  The loaded module
provides these matchers.  See `nucleo-completion-regexp-minimum-term-length'
for the minimum length and `nucleo-completion-isearch-mode' to enable
language expansion during Isearch."
  :type '(set (const :tag "Japanese (Migemo)" japanese)
              (const :tag "Chinese (pinyin)" chinese)
              (const :tag "Korean (initial consonants)" korean))
  :group 'nucleo-completion)

(defcustom nucleo-completion-regexp-functions nil
  "Functions used to expand each search term to extra regexps.
Each function is called with one whitespace-separated search term.
It may return a regexp string, a list of regexp strings, or nil.

The built-in fuzzy subsequence matcher is always used.  Regexps
from this option are ORed with it for each term, while terms are
ANDed together."
  :type '(repeat function)
  :group 'nucleo-completion)

(defcustom nucleo-completion-pinyin-initials nil
  "Whether Chinese completion also accepts pinyin initials.
When Chinese is enabled, search for consecutive Han characters by
the first letter of each pinyin syllable.  For example, `zggs' can
find 中国公司.  Full pinyin matches have higher priority within
the same group of language-only results."
  :type 'boolean
  :safe #'booleanp
  :group 'nucleo-completion)

(defcustom nucleo-completion-migemo-dictionary-files nil
  "Additional local UTF-8 Migemo text dictionaries for Japanese completion.
Use C/Migemo format, with a reading and one or more tab-separated
spellings per line.  Relative paths are resolved from
`user-emacs-directory'.  A supported Rust module imports these
files on demand and searches them alongside the bundled dictionaries."
  :type '(repeat file)
  :group 'nucleo-completion)

(defcustom nucleo-completion-report-regexp-function-errors nil
  "Whether to warn when a regexp expander signals an error.
When nil, failing functions in `nucleo-completion-regexp-functions'
are ignored.  When non-nil, each failing function is reported once
per Emacs session with `display-warning'.  Later failures from the
same function are still ignored, but are not reported again."
  :type 'boolean
  :group 'nucleo-completion)

(defcustom nucleo-completion-regexp-minimum-term-length 2
  "Minimum term length for regexp expansion in completion and Isearch.
Shorter terms use fuzzy matching in completion and literal matching
in Isearch.  At the default of 2, Korean expansion also accepts a single
precomposed modern Hangul syllable, allowing it to match its decomposed
spelling.  Set this to 1 to expand single-character terms such as Hangul
initials or romaji letters."
  :type 'natnum
  :group 'nucleo-completion)

(defcustom nucleo-completion-regexp-only-match-priority 'non-ascii
  "How to order matches found only by configured regexp expanders.
The value `non-ascii' promotes regexp-only candidates containing
non-ASCII characters before Nucleo-scored fuzzy matches and
places ASCII-only regexp-only candidates after them.  This keeps
cross-script dictionary matches prominent while preventing broad
ASCII regexp expansions from outranking direct fuzzy matches.

The value `before' promotes all regexp-only matches before
Nucleo-scored fuzzy matches, matching earlier versions'
behavior.  The value `after' places all regexp-only matches after
Nucleo-scored fuzzy matches."
  :type '(choice (const :tag "Promote non-ASCII regexp-only matches" non-ascii)
                 (const :tag "Promote all regexp-only matches" before)
                 (const :tag "Append all regexp-only matches" after))
  :group 'nucleo-completion)

(defcustom nucleo-completion-scrub-non-unicode-candidates nil
  "Whether to strip non-Unicode codepoints before calling the Rust module.
Some frontends append disambiguation characters above Unicode's
maximum codepoint to completion candidates.  The Rust module
cannot encode those characters as UTF-8, so enabling this option
walks every candidate, sends scrubbed copies to Rust when needed,
and restores the original strings on return.

Keep this nil when candidates are ordinary Unicode strings.  It
avoids an extra Emacs Lisp scan over every candidate before each
module call.  If a module call later fails with a
`unicode-string-p' error, Nucleo retries that call once with
scrubbing enabled.  Set this option explicitly when a frontend
regularly returns non-Unicode candidates."
  :type 'boolean
  :group 'nucleo-completion)

(defvar nucleo-completion--force-scrub-non-unicode-candidates nil
  "Non-nil to force non-Unicode scrubbing for module calls.
This internal flag is not set automatically after retryable module
errors; use `nucleo-completion-scrub-non-unicode-candidates' for
persistent opt-in scrubbing.")

(defcustom nucleo-completion-sort-ties-by-history nil
  "Whether to sort equal-scoring matches by completion history.
When non-nil, candidates found earlier in the current history
source come first.  Minibuffers use the active minibuffer history
variable.  Ordinary buffers use `corfu-history' when
`corfu-history-mode' is enabled.  With the Rust module, this only
affects candidates with the same Nucleo score.  In the Emacs Lisp
fallback, all matches are treated as equal-scoring."
  :type 'boolean
  :group 'nucleo-completion)

(defcustom nucleo-completion-sort-ties-by-length nil
  "Whether to sort equal-scoring matches by candidate length.
When non-nil, shorter candidates come first.  With the Rust
module, this only affects candidates with the same Nucleo score.
In the Emacs Lisp fallback, all matches are treated as
equal-scoring."
  :type 'boolean
  :safe #'booleanp
  :group 'nucleo-completion)

(defcustom nucleo-completion-sort-ties-alphabetically nil
  "Whether to sort equal-scoring matches alphabetically.
When `nucleo-completion-sort-ties-by-length' is also non-nil,
alphabetical order is used after comparing length.  With the Rust
module, this only affects candidates with the same Nucleo score.
In the Emacs Lisp fallback, all matches are treated as
equal-scoring."
  :type 'boolean
  :safe #'booleanp
  :group 'nucleo-completion)

(defcustom nucleo-completion-highlight-score-bands nil
  "Whether to highlight high- and low-scoring completion candidates.
When non-nil, candidates with exact word matches or scores close to
the best score use `nucleo-completion-high-score-face'.  Other
scored candidates use `nucleo-completion-low-score-face'."
  :type 'boolean
  :safe #'booleanp
  :group 'nucleo-completion)

(defcustom nucleo-completion-high-score-ratio 0.85
  "Minimum ratio to the best score for high-score candidate highlighting.
Use a number between 0 and 1, inclusive.
For example, 0.85 means candidates whose score is at least 85% of
the best score are highlighted with
`nucleo-completion-high-score-face'.  Exact word matches are always
treated as high-scoring candidates."
  :type '(restricted-sexp
          :tag "Ratio (0 to 1)"
          :match-alternatives ((lambda (value)
                                 (and (numberp value) (<= 0 value 1)))))
  :group 'nucleo-completion)

(defcustom nucleo-completion-high-score-emphasis '(bold underline)
  "Additional emphasis faces for high-score candidate highlighting.
The value is a list containing `bold', `underline', both, or nil.
This option only affects high-score candidates when
`nucleo-completion-highlight-score-bands' is non-nil."
  :type '(set (const :tag "Bold" bold)
              (const :tag "Underline" underline))
  :group 'nucleo-completion)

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

(defface nucleo-completion-high-score-face
  '((t nil))
  "Face used for candidates in the high score band."
  :group 'nucleo-completion)

(defface nucleo-completion-low-score-face
  '((t (:inherit shadow)))
  "Face used for candidates below the high score band."
  :group 'nucleo-completion)

(defvar-local nucleo-completion--filtering-p nil
  "Non-nil while Nucleo is actively filtering completion candidates.")

(defvar-local nucleo-completion--current-result nil
  "Most recent unbased completion result produced during filtering.")

(defvar-local nucleo-completion--lazy-highlight nil
  "Pattern and callback for the minibuffer's lazy result, as (NEEDLE . FUNCTION).")

(defvar nucleo-completion--highlight-callbacks
  (make-hash-table :test #'eq :weakness 'key)
  "Nucleo callbacks that may still be installed when unloading.
A preview can restore an earlier callback.  Weak keys let Emacs
collect discarded callbacks and their completion caches.")

(defvar-local nucleo-completion--current-prefix ""
  "Prefix corresponding to `nucleo-completion--current-result'.")

(defvar-local nucleo-completion--current-pattern nil
  "Completion pattern corresponding to `nucleo-completion--current-result'.")

(defvar-local nucleo-completion--current-base-size nil
  "Completion table base-size for `nucleo-completion--current-result'.")

(defvar-local nucleo-completion--current-context nil
  "Completion context corresponding to `nucleo-completion--current-result'.")

(defvar-local nucleo-completion--current-top-info nil
  "Native match data for redisplaying `nucleo-completion--current-result'.")

(defvar nucleo-completion-module-load-errors nil
  "Dynamic module load failures from the last load attempt.
Each entry has the form (FILE . MESSAGE).")

(defvar nucleo-completion--loaded-module-file nil
  "File name of the dynamic module loaded by `nucleo-completion--load-module'.")

(defvar nucleo-completion--module-install-prompted nil
  "Non-nil after an automatic module install prompt has been considered.")

(defvar nucleo-completion--stale-module-warning-shown nil
  "Non-nil after warning about an older installed dynamic module.")

(defvar nucleo-completion--module-version-warning-shown nil
  "Non-nil after warning about an incompatible loaded dynamic module.")

(defvar nucleo-completion--regexp-function-error-warnings nil
  "Regexp expander functions already reported for signaling errors.")

(defconst nucleo-completion--prebuilt-release-triples
  '("x86_64-unknown-linux-gnu"
    "x86_64-apple-darwin"
    "aarch64-apple-darwin"
    "x86_64-pc-windows-msvc")
  "Target triples currently published as GitHub Release assets.")

(defvar nucleo-completion--regexp-cache nil
  "Cache for regexp expander results during one completion pass.")

(defvar nucleo-completion--migemo-dictionary-cache nil
  "File fingerprints and imported dictionaries from the last Migemo lookup.")

(defvar nucleo-completion--terms-cache nil
  "Cache for split search terms during one completion pass.")

(defvar nucleo-completion--subsequence-regexp-cache nil
  "Cache for fuzzy subsequence regexps during one completion pass.")

(defvar nucleo-completion--exact-word-regexp-cache nil
  "Cache for exact word regexps during one completion pass.")

(defconst nucleo-completion--native-regexp-minimum-candidates 4096
  "Minimum candidate count for the native regexp scan.
Compiling the regexps costs more than the Lisp scan for small lists.")

(defconst nucleo-completion--score-property 'nucleo-completion-score
  "Text property used to carry Rust scores on returned candidates.")

(defconst nucleo-completion--interrupted-sentinel
  'nucleo-completion-interrupted
  "Marker used by the Rust module when scoring was interrupted.")

(defconst nucleo-completion--scrub-map-pairs-key
  'nucleo-completion--scrub-map-pairs
  "Private key for ordered scrubbed-candidate restore pairs.")

(defconst nucleo-completion--directory
  (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name))
  "Directory containing nucleo-completion.el.")

(defun nucleo-completion--nonnegative-integer-or-nil (value)
  "Return VALUE when it is a nonnegative integer, otherwise nil."
  (when (natnump value)
    value))

(defun nucleo-completion--cached (cache key producer)
  "Return CACHE value for KEY, computing it with PRODUCER when absent.
When CACHE is not a hash table, call PRODUCER without caching."
  (if (hash-table-p cache)
      (let ((cached (gethash key cache :missing)))
        (if (not (eq cached :missing))
            cached
          (puthash key (funcall producer) cache)))
    (funcall producer)))

(defun nucleo-completion--load-migemo-dictionaries ()
  "Return imported Migemo dictionaries for the currently configured files."
  (let* ((files (delete-dups
                 (mapcar (lambda (file)
                           (expand-file-name file user-emacs-directory))
                         nucleo-completion-migemo-dictionary-files)))
         (fingerprints
          (cl-loop for file in files
                   for remote = (file-remote-p file)
                   for attributes = (and (not remote)
                                         (ignore-errors (file-attributes file)))
                   collect (list file remote
                                 (file-attribute-modification-time attributes)
                                 (file-attribute-status-change-time attributes)
                                 (file-attribute-size attributes)
                                 (file-attribute-inode-number attributes)))))
    (unless (equal fingerprints (car nucleo-completion--migemo-dictionary-cache))
      (setq nucleo-completion--migemo-dictionary-cache
            (cons fingerprints
                  (cl-loop for (file remote) in fingerprints
                           for dictionary =
                           (condition-case err
                               (progn
                                 (when remote (error "A local file is required"))
                                 (nucleo-completion-migemo-load-dictionary file))
                             (error
                              (display-warning
                               'nucleo-completion
                               (format "Migemo dictionary %s: %s"
                                       file (error-message-string err))
                               :warning)
                              nil))
                           when dictionary collect dictionary))))
    (cdr nucleo-completion--migemo-dictionary-cache)))

(defun nucleo-completion--migemo-dictionaries ()
  "Return the additional dictionaries for the current completion pass."
  (when (and nucleo-completion-migemo-dictionary-files
             (memq 'japanese nucleo-completion-languages)
             (fboundp 'nucleo-completion-migemo-load-dictionary)
             (fboundp 'nucleo-completion-migemo-matcher))
    (nucleo-completion--cached nucleo-completion--regexp-cache
                              'migemo-dictionaries
                              #'nucleo-completion--load-migemo-dictionaries)))

(defun nucleo-completion--migemo-matcher (term)
  "Compile a Migemo matcher for TERM."
  (nucleo-completion-migemo-matcher term (nucleo-completion--migemo-dictionaries)))

(defun nucleo-completion--pinyin-matcher (term)
  "Compile a pinyin matcher for TERM."
  (nucleo-completion-language-matcher 'chinese term))

(defun nucleo-completion--pinyin-initials-enabled-p ()
  "Return non-nil when the loaded module can add pinyin initials."
  (and nucleo-completion-pinyin-initials
       (memq 'chinese nucleo-completion-languages)
       (fboundp 'nucleo-completion-language-match-priority)))

(defun nucleo-completion--pinyin-with-initials-matcher (term)
  "Compile a full pinyin and initials matcher for TERM."
  (nucleo-completion-language-matcher 'chinese-with-initials term))

(defun nucleo-completion--hangul-matcher (term)
  "Compile a Hangul initial matcher for TERM."
  (nucleo-completion-language-matcher 'korean term))

(defun nucleo-completion--regexp-expanders ()
  "Return configured regexp expanders and available language expanders.
Older modules may not provide the language functions; do not load a
module here because the normal completion path handles module loading."
  (append nucleo-completion-regexp-functions
          (cl-loop with direct = (and (fboundp 'nucleo-completion-language-matcher)
                                      (fboundp 'nucleo-completion-language-match))
                   for (language regexp matcher) in
                   '((japanese nucleo-completion-migemo-regexp
                               nucleo-completion--migemo-matcher)
                     (chinese nucleo-completion-pinyin-regexp
                              nucleo-completion--pinyin-matcher)
                     (korean nucleo-completion-hangul-regexp
                             nucleo-completion--hangul-matcher))
                   for function = (or (and direct
                                           (or (not (eq language 'japanese))
                                               (fboundp 'nucleo-completion-migemo-matcher))
                                           matcher)
                                      regexp)
                   when (and (memq language nucleo-completion-languages)
                             (fboundp function))
                   collect (if (and (eq function 'nucleo-completion--pinyin-matcher)
                                    (nucleo-completion--pinyin-initials-enabled-p))
                               'nucleo-completion--pinyin-with-initials-matcher
                             function))))

(defmacro nucleo-completion--with-completion-pass-caches (&rest body)
  "Run BODY with caches shared by one completion filtering pass.
These caches are dynamically scoped so regexp expansion, term
splitting, and subsequence regexp construction agree across the
setup, filtering, and highlighting work for the same user input."
  (declare (indent 0) (debug (body)))
  `(let* ((nucleo-completion--terms-cache
           (make-hash-table :test #'equal))
          (nucleo-completion--subsequence-regexp-cache
           (make-hash-table :test #'equal))
          (nucleo-completion--regexp-cache
           (and (nucleo-completion--regexp-expanders)
                (make-hash-table :test #'equal))))
     ,@body))

(defmacro nucleo-completion--while-no-input-tagged (&rest body)
  "Run BODY under `while-no-input' and wrap completed values.
`while-no-input' returns t when input arrives, but
`try-completion' also uses t for an exact match.  Wrapping
completed BODY values lets callers distinguish those cases."
  (declare (indent 0) (debug (body)))
  `(while-no-input
     (list (progn ,@body))))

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

(defun nucleo-completion--highlight-limit ()
  "Return a sanitized value for eager or module highlight limits."
  (or (nucleo-completion--nonnegative-integer-or-nil
       nucleo-completion-max-highlighted-completions)
      0))

(defun nucleo-completion--regexp-minimum-term-length ()
  "Return a sanitized minimum term length for regexp expanders."
  (or (nucleo-completion--nonnegative-integer-or-nil
       nucleo-completion-regexp-minimum-term-length)
      2))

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
                  (module-load file)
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

(nucleo-completion--load-module)

(defun nucleo-completion--terms (pattern)
  "Split PATTERN into non-empty whitespace-separated terms."
  (nucleo-completion--cached
   nucleo-completion--terms-cache
   pattern
   (lambda () (split-string pattern "[[:space:]]+" t))))

(defun nucleo-completion--flex-nospace-p (pattern)
  "Return non-nil when built-in flex settings reject PATTERN."
  (and (bound-and-true-p completion-flex-nospace)
       (string-match-p "[[:space:]]" pattern)))

(defun nucleo-completion--subsequence-regexp (needle)
  "Return a fuzzy subsequence regexp for NEEDLE."
  (nucleo-completion--cached
   nucleo-completion--subsequence-regexp-cache
   needle
   (lambda () (nucleo-completion--subsequence-regexp-1 needle))))

(defun nucleo-completion--subsequence-regexp-1 (needle)
  "Return an uncached fuzzy subsequence regexp for NEEDLE."
  (mapconcat
   (lambda (ch)
     ;; `rx' can emit [^z-a] for anything, which Rust rejects.
     (rx (* (or (regexp ".") "\n")) (literal (char-to-string ch))))
   needle
   ""))

(defun nucleo-completion--valid-regexp-p (regexp)
  "Return non-nil when REGEXP is a valid regexp string."
  (and (stringp regexp)
       (not (string-empty-p regexp))
       (condition-case nil
           (progn
             (string-match-p regexp "")
             t)
         (invalid-regexp nil))))

(defun nucleo-completion--maybe-warn-regexp-function-error
    (function term error-message)
  "Warn once that FUNCTION failed for TERM with ERROR-MESSAGE."
  (when (and nucleo-completion-report-regexp-function-errors
             (not (memq function
                        nucleo-completion--regexp-function-error-warnings)))
    (push function nucleo-completion--regexp-function-error-warnings)
    (display-warning
     'nucleo-completion
     (format "Regexp expander %S failed for term %S: %s"
             function term error-message)
     :warning)))

(defun nucleo-completion--regexp-function-value (function term)
  "Return FUNCTION's regexp expansion for TERM, or nil on error."
  (when (functionp function)
    (condition-case err
        (funcall function term)
      (error
       (nucleo-completion--maybe-warn-regexp-function-error
        function term (error-message-string err))
       nil))))

(defun nucleo-completion--regexp-function-regexps (term)
  "Return regexp and native language alternatives for TERM."
  (let ((case-fold-search completion-ignore-case))
    (nucleo-completion--cached
     nucleo-completion--regexp-cache
     (list term (copy-sequence nucleo-completion-languages)
           (nucleo-completion--regexp-expanders)
           (nucleo-completion--regexp-minimum-term-length)
           completion-ignore-case)
     (lambda () (nucleo-completion--regexp-function-regexps-uncached term)))))

(defun nucleo-completion--regexp-function-regexps-uncached (term)
  "Return uncached regexp and native language alternatives for TERM."
  (let* ((minimum (nucleo-completion--regexp-minimum-term-length))
         (expanders
          (cond
           ((>= (length term) minimum)
            (nucleo-completion--regexp-expanders))
           ;; A complete syllable has a canonical decomposed spelling, but
           ;; running other expanders here would also broaden short queries.
           ((and (= minimum 2) (= (length term) 1)
                 (<= #xac00 (aref term 0) #xd7a3)
                 (memq 'korean nucleo-completion-languages))
            (let ((nucleo-completion-languages '(korean))
                  (nucleo-completion-regexp-functions nil))
              (nucleo-completion--regexp-expanders))))))
    (cl-loop for function in expanders
             for value = (nucleo-completion--regexp-function-value
                          function term)
             append (cond
                     ((and (memq function '(nucleo-completion--migemo-matcher
                                            nucleo-completion--pinyin-matcher
                                            nucleo-completion--pinyin-with-initials-matcher
                                            nucleo-completion--hangul-matcher))
                           (user-ptrp value))
                      (list value))
                     ((nucleo-completion--valid-regexp-p value)
                      (list value))
                     ((listp value)
                      (cl-remove-if-not
                       #'nucleo-completion--valid-regexp-p value))))))

(defun nucleo-completion--term-fuzzy-regexp (term)
  "Return the fuzzy subsequence regexp for TERM."
  (concat "\\`" (nucleo-completion--subsequence-regexp term)))

(defun nucleo-completion--subsequence-p (term candidate)
  "Return non-nil if TERM occurs in order in CANDIDATE.
Honor `case-fold-search'.  Taking the first match for each character
leaves the longest possible suffix and avoids regexp backtracking."
  (let ((matched 0)
        (index 0))
    (while (and (< matched (length term)) (< index (length candidate)))
      (when (char-equal (aref term matched) (aref candidate index))
        (setq matched (1+ matched)))
      (setq index (1+ index)))
    (= matched (length term))))

(defun nucleo-completion--term-regexp-groups (needle)
  "Return Lisp match alternatives for each term in NEEDLE.
Use a tagged term for fuzzy matching so only explicit regexp
expanders run through the Emacs regexp engine."
  (let ((expanders (nucleo-completion--regexp-expanders)))
    (cl-loop for term in (nucleo-completion--terms needle)
             collect (cons (cons 'subsequence term)
                           (and expanders
                                (nucleo-completion--regexp-function-regexps term))))))

(defun nucleo-completion--expanded-regexp-p (needle)
  "Return non-nil if NEEDLE has extra matchers from configured functions."
  (and (nucleo-completion--regexp-expanders)
       (cl-some #'nucleo-completion--regexp-function-regexps
                (nucleo-completion--terms needle))))

(defun nucleo-completion--folded-fuzzy (term equivalents)
  "Encode Emacs case EQUIVALENTS for each character of fuzzy TERM."
  (cons 'nucleo-completion--folded-fuzzy
        (cl-loop for character across term
                 collect (let ((members (list character))
                               (next (aref equivalents character)))
                           (while (and (characterp next)
                                       (not (memq next members)))
                             (push next members)
                             (setq next (aref equivalents next)))
                           (apply #'string members)))))

(defun nucleo-completion--regexp-only-regexp-groups (needle &optional fuzzy-matcher)
  "Return match groups for NEEDLE that require an expansion match.
Each term can match fuzzily or through an expansion.  The module
has already scored purely fuzzy matches, so require a candidate
to also match at least one expansion.  FUZZY-MATCHER converts a
term to a matcher for the target scan.  The native case-sensitive
scan accepts a fuzzy regexp by default."
  (let* ((fuzzy-matcher (or fuzzy-matcher #'nucleo-completion--term-fuzzy-regexp))
         (terms (nucleo-completion--terms needle))
         (expansions (mapcar #'nucleo-completion--regexp-function-regexps terms))
         (expanded (delq nil (copy-sequence expansions)))
         (multiple-expanded (cdr expanded)))
    ;; A single expanded term can enforce the expansion requirement by
    ;; itself.  Otherwise, require at least one of the expansions in
    ;; addition to the per-term groups.
    (append (when multiple-expanded
              (list (apply #'append expanded)))
            (cl-mapcar (lambda (term alternatives)
                         (if (and alternatives (not multiple-expanded))
                             alternatives
                           (cons (funcall fuzzy-matcher term)
                                 alternatives)))
                       terms expansions))))

(defun nucleo-completion--native-regexp-groups (needle)
  "Return groups for the native scan of NEEDLE with the current case settings."
  (if completion-ignore-case
      (let ((equivalents (char-table-extra-slot (current-case-table) 2)))
        (when (char-table-p equivalents)
          (nucleo-completion--regexp-only-regexp-groups
           needle (lambda (term)
                    (nucleo-completion--folded-fuzzy term equivalents)))))
    (nucleo-completion--regexp-only-regexp-groups needle)))

(defun nucleo-completion--regexp-match-p (regexp-groups candidate)
  "Return non-nil if CANDIDATE matches REGEXP-GROUPS."
  (let ((groups regexp-groups)
        (matched t))
    (while (and matched groups)
      (let ((regexps (car groups))
            group-matched)
        (while (and (not group-matched) regexps)
          (let ((matcher (car regexps)))
            (when (cond
                   ((eq (car-safe matcher) 'subsequence)
                    (nucleo-completion--subsequence-p (cdr matcher) candidate))
                   ((stringp matcher) (string-match-p matcher candidate))
                   (t (nucleo-completion--language-match matcher candidate 0)))
              (setq group-matched t)))
          (setq regexps (cdr regexps)))
        (setq matched group-matched
              groups (cdr groups))))
    matched))

(defun nucleo-completion--regexp-filter (needle candidates)
  "Filter CANDIDATES against NEEDLE with fuzzy and configured regexp matchers."
  (let ((case-fold-search completion-ignore-case)
        (regexp-groups (nucleo-completion--term-regexp-groups needle)))
    (cl-loop for candidate in candidates
             when (nucleo-completion--regexp-match-p
                   regexp-groups candidate)
             collect candidate)))

(defun nucleo-completion--fallback-alphabetical-key (candidate)
  "Return CANDIDATE's alphabetical sort key for fallback sorting."
  (let ((key (substring-no-properties candidate)))
    (if completion-ignore-case
        (downcase key)
      key)))

(defun nucleo-completion--fallback-sort-before-p
    (item-a item-b rank-table)
  "Return non-nil when ITEM-A should sort before ITEM-B.
RANK-TABLE maps candidate strings to history ranks.  Items have
the form [CANDIDATE POSITION LENGTH ALPHABETICAL-KEY]."
  (let* ((candidate-a (aref item-a 0))
         (candidate-b (aref item-b 0))
         (position-a (aref item-a 1))
         (position-b (aref item-b 1))
         (length-a (aref item-a 2))
         (length-b (aref item-b 2))
         (key-a (aref item-a 3))
         (key-b (aref item-b 3))
         (history-order
          (and rank-table
               (nucleo-completion--history-rank-order
                candidate-a candidate-b rank-table))))
    (cond
     ((eq history-order 'before) t)
     ((eq history-order 'after) nil)
     ((and nucleo-completion-sort-ties-by-length
           (/= length-a length-b))
      (< length-a length-b))
     ((and nucleo-completion-sort-ties-alphabetically
           (not (string= key-a key-b)))
      (string< key-a key-b))
     (t
      (< position-a position-b)))))

(defun nucleo-completion--fallback-sort (candidates prefix)
  "Sort fallback CANDIDATES as equal-score matches under PREFIX."
  (if (or (null candidates) (null (cdr candidates)))
      candidates
    (let ((rank-table (nucleo-completion--history-rank-table prefix)))
      (if (not (or rank-table
                   nucleo-completion-sort-ties-by-length
                   nucleo-completion-sort-ties-alphabetically))
          candidates
        (mapcar
         (lambda (item) (aref item 0))
         (sort
          (cl-loop for candidate in candidates
                   for position from 0
                   collect
                   (vector candidate
                           position
                           (and nucleo-completion-sort-ties-by-length
                                (length candidate))
                           (and nucleo-completion-sort-ties-alphabetically
                                (nucleo-completion--fallback-alphabetical-key
                                 candidate))))
          (lambda (item-a item-b)
            (nucleo-completion--fallback-sort-before-p
             item-a item-b rank-table))))))))

(defun nucleo-completion--fallback-filter
    (needle candidates &optional prefix)
  "Filter CANDIDATES against NEEDLE and sort fallback ties.
PREFIX is used to interpret minibuffer history entries.  The
fallback does not compute scores, so every filtered candidate is
treated as equal-scoring for tie sorting."
  (nucleo-completion--fallback-sort
   (nucleo-completion--regexp-filter needle candidates)
   prefix))

(defun nucleo-completion--module-filter (needle candidates ignore-case)
  "Filter and sort CANDIDATES against NEEDLE with the Rust module.
Honor IGNORE-CASE."
  (let ((completion-ignore-case ignore-case))
    (car (nucleo-completion--module-completion-results
          "" needle candidates nil 0 nil))))

(defun nucleo-completion--candidates-with-scores (candidates scores)
  "Return CANDIDATES paired with parallel SCORES.
When SCORES is shorter than CANDIDATES, keep the remaining
candidates paired with nil scores."
  (let ((scores scores)
        result)
    (dolist (candidate candidates (nreverse result))
      (push (cons candidate (car scores)) result)
      (when scores
        (setq scores (cdr scores))))))

(defun nucleo-completion--module-filter-with-scores
    (needle candidates ignore-case)
  "Filter CANDIDATES against NEEDLE with the Rust module and keep scores.
Honor IGNORE-CASE.  The result is an alist of (CANDIDATE . SCORE)."
  (let ((completion-ignore-case ignore-case))
    (pcase-let ((`(,cands ,_bundle ,_top-info ,scores)
                 (nucleo-completion--module-completion-results
                  "" needle candidates nil 0 t)))
      (nucleo-completion--candidates-with-scores cands scores))))

(defun nucleo-completion--module-ready-p ()
  "Return non-nil when the current Rust module provides a compatible API."
  (prog1 (nucleo-completion--loaded-module-version-compatible-p)
    (nucleo-completion--maybe-warn-incompatible-loaded-module)))

(defun nucleo-completion--module-supports-history-p ()
  "Return non-nil when the Rust module supports history tie sorting."
  (and (nucleo-completion--module-ready-p)
       (fboundp 'nucleo-completion-candidates-with-history)))

;; Local checkouts can load the style without generated package autoloads.
(autoload 'nucleo-completion-install-module "nucleo-completion-install" nil t)
(autoload 'nucleo-completion-ensure-module "nucleo-completion-install" nil t)
(autoload 'nucleo-completion-isearch-mode "nucleo-completion-isearch" nil t)

(defun nucleo-completion--maybe-prompt-module-install ()
  "Prompt once to install the Rust module according to user policy."
  (when (and (eq nucleo-completion-module-install-policy 'prompt)
             (not nucleo-completion-module-file)
             (not nucleo-completion--module-install-prompted)
             (not noninteractive)
             (not (memq this-command '(nucleo-completion-install-module
                                       nucleo-completion-ensure-module)))
             (not (nucleo-completion--module-ready-p))
             (nucleo-completion--module-install-triple))
    (setq nucleo-completion--module-install-prompted t)
    (condition-case err
        (nucleo-completion-install-module)
      (error
       (display-warning
        'nucleo-completion
        (format "Rust module installation failed: %s"
                (error-message-string err))
        :warning)))))

(defconst nucleo-completion--max-unicode-codepoint #x10FFFF
  "Highest character that the Rust module can encode as UTF-8.
Frontends like Consult append \"tofu\" disambiguation characters
beyond Unicode (codepoints at #x200000 and above), which fail the
module's `copy_string_contents' UTF-8 encoder.  Such characters
must be stripped before crossing the FFI boundary.")

(defun nucleo-completion--unicode-string-p (string)
  "Return non-nil when every character in STRING is a Unicode codepoint."
  (cl-loop for character across string
           always (<= character nucleo-completion--max-unicode-codepoint)))

(defun nucleo-completion--scrub-non-unicode-string (string)
  "Return STRING with non-Unicode characters removed.
Returns STRING itself when no character needs to be removed so
the caller can detect untouched candidates with `eq'."
  (if (nucleo-completion--unicode-string-p string)
      string
    (cl-remove-if (lambda (character)
                    (> character nucleo-completion--max-unicode-codepoint))
                  string)))

(defun nucleo-completion--scrub-candidates
    (candidates &optional scrub-non-unicode)
  "Return (CLEANED . MAP) where CLEANED is suitable for the Rust module.
When SCRUB-NON-UNICODE,
`nucleo-completion-scrub-non-unicode-candidates', or
`nucleo-completion--force-scrub-non-unicode-candidates' is non-nil,
walk CANDIDATES once and replace strings containing characters
above `nucleo-completion--max-unicode-codepoint' with scrubbed
copies.  MAP is an `eq' hash table from each substituted scrubbed
copy to the original candidate.  It also stores an ordered
restore queue for copied module results when clean and scrubbed
candidates collapse to the same text.  When no scrubbing is
requested, or no candidate needs substitution, the original
CANDIDATES list is returned unchanged and MAP is nil."
  (let ((scrub-non-unicode
         (or scrub-non-unicode
             nucleo-completion-scrub-non-unicode-candidates
             nucleo-completion--force-scrub-non-unicode-candidates)))
    (if (not scrub-non-unicode)
        (cons candidates nil)
      (let (map cleaned restore-pairs)
        (dolist (candidate candidates)
          (let ((scrubbed
                 (nucleo-completion--scrub-non-unicode-string candidate)))
            (push scrubbed cleaned)
            (push (cons scrubbed candidate) restore-pairs)
            (unless (eq scrubbed candidate)
              (unless map
                (setq map (make-hash-table :test #'eq)))
              (puthash scrubbed candidate map))))
        (when map
          (puthash nucleo-completion--scrub-map-pairs-key
                   (nreverse restore-pairs) map))
        (cons (if map (nreverse cleaned) candidates) map)))))

(defun nucleo-completion--scrub-map-queues (map)
  "Return fresh equal-keyed restore queues from MAP."
  (let ((pairs (gethash nucleo-completion--scrub-map-pairs-key map))
        (queues (make-hash-table :test #'equal)))
    (dolist (pair pairs)
      (push (cdr pair) (gethash (car pair) queues)))
    (maphash (lambda (key queue)
               (puthash key (nreverse queue) queues))
             queues)
    queues))

(defun nucleo-completion--restore-scrubbed-candidate
    (candidate map &optional queues)
  "Return original candidate for scrubbed CANDIDATE using MAP.
QUEUES, when non-nil, restores copied scrubbed candidates in
their original order."
  (or (gethash candidate map)
      (let ((queue (and queues (gethash candidate queues))))
        (when queue
          (puthash candidate (cdr queue) queues)
          (car queue)))
      candidate))

(defun nucleo-completion--restore-scored-scrubbed-candidate
    (candidate map queues)
  "Return CANDIDATE restored through MAP while preserving its score.
QUEUES restores copied scrubbed candidates in their original
order."
  (let* ((score (nucleo-completion--candidate-score candidate))
         (restored (nucleo-completion--restore-scrubbed-candidate
                    candidate map queues)))
    (if (and score (not (eq restored candidate)))
        (nucleo-completion--propertize-score restored score)
      restored)))

(cl-defstruct (nucleo-completion--bundle
               (:type list) (:constructor nil) (:copier nil))
  "Common fields of the result lists returned by the Rust module."
  candidates top-info full-scores)

(cl-defstruct (nucleo-completion--top-info
               (:type list) (:constructor nil) (:copier nil))
  "One top match with its score and precomputed highlight indices."
  candidate score indices)

(defun nucleo-completion--restore-bundle-candidates (bundle map)
  "Replace scrubbed candidates inside BUNDLE with originals from MAP.
MAP keys are the substituted plain candidate objects passed to
the Rust module.  Mutates BUNDLE in place because the lists were
freshly returned by the Rust module and are not shared with any
other caller."
  (let ((candidate-queues (nucleo-completion--scrub-map-queues map))
        (top-info-queues (nucleo-completion--scrub-map-queues map))
        (extra-queues (nucleo-completion--scrub-map-queues map)))
    (cl-loop for cell on (nucleo-completion--bundle-candidates bundle)
             do (setcar cell
                        (nucleo-completion--restore-scored-scrubbed-candidate
                         (car cell) map candidate-queues)))
    (dolist (entry (nucleo-completion--bundle-top-info bundle))
      (setf (nucleo-completion--top-info-candidate entry)
            (nucleo-completion--restore-scrubbed-candidate
             (nucleo-completion--top-info-candidate entry)
             map top-info-queues)))
    (cl-loop for cell on (nth 3 bundle)
             do (setcar cell
                        (nucleo-completion--restore-scrubbed-candidate
                         (car cell) map extra-queues))))
  bundle)

(defun nucleo-completion--call-module
    (needle candidates ignore-case highlight-limit return-all-scores
            &optional history-ranks regexp-groups)
  "Call the Rust module for NEEDLE and CANDIDATES.
IGNORE-CASE, HIGHLIGHT-LIMIT, RETURN-ALL-SCORES, HISTORY-RANKS,
and REGEXP-GROUPS are passed through to the module.  REGEXP-GROUPS
selects the combined fuzzy and regexp scan.  Return a result bundle
or `nucleo-completion-unsupported-regexp' if the groups cannot be
translated."
  (cond
   (regexp-groups
    (nucleo-completion-candidates-with-regexp-groups
     needle candidates ignore-case nucleo-completion-sort-ties-by-length
     nucleo-completion-sort-ties-alphabetically history-ranks highlight-limit
     return-all-scores regexp-groups))
   ((and history-ranks
         (nucleo-completion--module-supports-history-p))
    (nucleo-completion-candidates-with-history
     needle candidates ignore-case
     nucleo-completion-sort-ties-by-length
     nucleo-completion-sort-ties-alphabetically
     history-ranks highlight-limit return-all-scores))
   (t
    (nucleo-completion-candidates
     needle candidates ignore-case
     nucleo-completion-sort-ties-by-length
     nucleo-completion-sort-ties-alphabetically
     highlight-limit return-all-scores))))

(defun nucleo-completion--module-unicode-error-p (err)
  "Return non-nil when ERR is the module string encoder rejecting input."
  (and (eq (car-safe err) 'wrong-type-argument)
       (eq (cadr err) 'unicode-string-p)))

(defun nucleo-completion--language-match-text (candidate)
  "Replace non-Unicode characters in CANDIDATE without shifting offsets."
  ;; Completion frontends may embed characters the module cannot read.
  (let ((max nucleo-completion--max-unicode-codepoint))
    (apply #'string
           (cl-loop for ch across candidate
                    collect (if (or (> ch max) (<= #xd800 ch #xdfff))
                                #xfffd
                              ch)))))

(defun nucleo-completion--language-match (matcher candidate start)
  "Find MATCHER's next match in CANDIDATE at or after character START."
  (condition-case err
      (nucleo-completion-language-match matcher candidate start case-fold-search)
    (wrong-type-argument
     (unless (nucleo-completion--module-unicode-error-p err)
       (signal (car err) (cdr err)))
     (nucleo-completion-language-match
      matcher (nucleo-completion--language-match-text candidate)
      start case-fold-search))))

(defun nucleo-completion--module-results-with-scrub
    (needle candidates ignore-case highlight-limit return-all-scores
            scrub-non-unicode &optional history-ranks regexp-groups)
  "Return module result bundle for NEEDLE, scrubbing CANDIDATES.
IGNORE-CASE, HIGHLIGHT-LIMIT, and RETURN-ALL-SCORES are passed to
the module.  SCRUB-NON-UNICODE selects the candidate scrub path.
HISTORY-RANKS, when non-nil, is parallel to CANDIDATES.
REGEXP-GROUPS selects the combined scan; candidates requiring
scrubbing return the unsupported-regexp marker for safe fallback."
  (pcase-let* ((`(,cleaned . ,map)
                (nucleo-completion--scrub-candidates
                 candidates scrub-non-unicode))
               (bundle
                ;; Removing a non-Unicode character can create a regexp match
                ;; that does not exist in the original candidate.
                (if (and regexp-groups map)
                    'nucleo-completion-unsupported-regexp
                  (nucleo-completion--call-module
                   needle cleaned ignore-case highlight-limit
                   return-all-scores history-ranks regexp-groups))))
    (if (and map (listp bundle) (not (nucleo-completion--bundle-interrupted-p bundle)))
        (nucleo-completion--restore-bundle-candidates bundle map)
      bundle)))

(defun nucleo-completion--module-results
    (needle candidates ignore-case highlight-limit
            &optional return-all-scores history-ranks regexp-groups)
  "Return module result bundle for NEEDLE and CANDIDATES.
The bundle is the list (CANDIDATES TOP-INFO FULL-SCORES) returned
by the Rust module:

  CANDIDATES   - matches sorted by descending score.
  TOP-INFO     - list of (CAND SCORE INDICES) entries for at most
                 HIGHLIGHT-LIMIT top-ranking candidates.  INDICES is
                 the highlight index list for CAND when available,
                 otherwise nil.
  FULL-SCORES  - parallel-to-CANDIDATES list of integer scores when
                 RETURN-ALL-SCORES is non-nil; otherwise nil.

When REGEXP-GROUPS is non-nil, a fourth element contains regexp-only
candidates.  Return `nucleo-completion-unsupported-regexp' when the
groups cannot be translated or scrubbing makes the scan unsafe.

Honor IGNORE-CASE.  HISTORY-RANKS, when non-nil, is a list
parallel to CANDIDATES whose integer entries rank candidates by
minibuffer history recency for equal-score tie sorting.

Frontends such as Consult append \"tofu\" disambiguation characters
whose codepoints exceed Unicode's maximum, which the Rust module
cannot encode as UTF-8.  Such candidates are scrubbed of those
characters before being passed to the module when
`nucleo-completion-scrub-non-unicode-candidates' is non-nil.  When
this option is nil and the module rejects a candidate as
non-Unicode, this function retries that call once with scrubbing
enabled.
Original candidate strings are restored on the way back so text
properties (Consult metadata, invisibility, faces) survive when a
scrubbed copy was passed to the module.  When full scores are
requested, score properties are attached after restoration so
scrubbed candidate identity is not lost when the module returns
copied strings."
  (let ((scrub-non-unicode
         (or nucleo-completion-scrub-non-unicode-candidates
             nucleo-completion--force-scrub-non-unicode-candidates)))
    (let ((bundle
           (condition-case err
               (nucleo-completion--module-results-with-scrub
                needle candidates ignore-case highlight-limit return-all-scores
                scrub-non-unicode history-ranks regexp-groups)
             (wrong-type-argument
              (if (and (not scrub-non-unicode)
                       (nucleo-completion--module-unicode-error-p err))
                  (nucleo-completion--module-results-with-scrub
                   needle candidates ignore-case highlight-limit
                   return-all-scores t history-ranks regexp-groups)
                (signal (car err) (cdr err)))))))
      (if (and return-all-scores (listp bundle))
          (nucleo-completion--ensure-score-properties bundle)
        bundle))))

(defun nucleo-completion--bundle-interrupted-p (bundle)
  "Return non-nil when BUNDLE indicates an interrupted module call."
  (eq (nucleo-completion--bundle-candidates bundle)
      nucleo-completion--interrupted-sentinel))

(defun nucleo-completion--max-score (top-info full-scores)
  "Return the best score from TOP-INFO or FULL-SCORES."
  (or (and top-info
           (nucleo-completion--top-info-score (car top-info)))
      (car-safe full-scores)))

(defun nucleo-completion--top-info-hash (top-info)
  "Return a hash table mapping candidates in TOP-INFO to entries."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (entry top-info)
      (puthash (nucleo-completion--top-info-candidate entry) entry table))
    table))

(defun nucleo-completion--candidate-score (candidate)
  "Return the score text property from CANDIDATE, or nil."
  (and (stringp candidate)
       (get-text-property 0 nucleo-completion--score-property candidate)))

(defun nucleo-completion--propertize-score (candidate score)
  "Return a copy of CANDIDATE carrying SCORE as a text property."
  (let ((copy (copy-sequence candidate)))
    (put-text-property 0 (length copy)
                       nucleo-completion--score-property score copy)
    copy))

(defun nucleo-completion--propertize-score-candidates
    (candidates full-scores)
  "Return (CHANGED . CANDIDATES) after applying FULL-SCORES.
CANDIDATES are preserved when FULL-SCORES is shorter than the
candidate list, which keeps malformed module bundles from
silently dropping candidates."
  (let ((original candidates)
        (scores full-scores)
        changed
        result)
    (while candidates
      (let ((candidate (car candidates)))
        (push
         (if scores
             (let ((score (car scores)))
               (if (equal (nucleo-completion--candidate-score candidate)
                          score)
                   candidate
                 (setq changed t)
                 (nucleo-completion--propertize-score candidate score)))
           candidate)
         result))
      (setq candidates (cdr candidates)
            scores (cdr scores)))
    (when scores
      (setq changed t))
    (cons changed (if changed (nreverse result) original))))

(defun nucleo-completion--ensure-score-properties (bundle)
  "Ensure BUNDLE candidates carry score text properties.
The Rust module returns scores in BUNDLE's FULL-SCORES slot.  This
attaches missing score properties to candidates after any candidate
restoration, without building an `equal' hash table keyed by
candidate strings."
  (let ((candidates (nucleo-completion--bundle-candidates bundle))
        (full-scores (nucleo-completion--bundle-full-scores bundle)))
    (when full-scores
      (pcase-let ((`(,changed . ,candidates-with-scores)
                   (nucleo-completion--propertize-score-candidates
                    candidates full-scores)))
        (when changed
          (setf (nucleo-completion--bundle-candidates bundle)
                candidates-with-scores)))))
  bundle)

(defun nucleo-completion--history-rank-order
    (candidate-a candidate-b rank-table)
  "Return the history order between CANDIDATE-A and CANDIDATE-B.
The return value is `before' when CANDIDATE-A outranks
CANDIDATE-B in RANK-TABLE, `after' when CANDIDATE-B outranks
CANDIDATE-A, and nil when history does not order them."
  (let ((rank-a (gethash
                 (nucleo-completion--history-candidate-key candidate-a)
                 rank-table))
        (rank-b (gethash
                 (nucleo-completion--history-candidate-key candidate-b)
                 rank-table)))
    (cond
     ((and rank-a rank-b)
      (cond
       ((< rank-a rank-b) 'before)
       ((< rank-b rank-a) 'after)))
     (rank-a 'before)
     (rank-b 'after)
     (t nil))))

(defun nucleo-completion--history-sort-before-p
    (candidate-a score-a position-a candidate-b score-b position-b rank-table)
  "Return non-nil when A should sort before B for history tie sorting.
CANDIDATE-A, SCORE-A, and POSITION-A describe A.  CANDIDATE-B,
SCORE-B, and POSITION-B describe B.  RANK-TABLE maps candidates
to history ranks."
  (let ((score-a (or score-a 0))
        (score-b (or score-b 0)))
    (if (/= score-a score-b)
        (> score-a score-b)
      (let ((history-order
             (nucleo-completion--history-rank-order
              candidate-a candidate-b rank-table)))
        (cond
         ((eq history-order 'before) t)
         ((eq history-order 'after) nil)
         (t (< position-a position-b)))))))

(defun nucleo-completion--top-info-adjacent-score-tie-p (top-info)
  "Return non-nil if sorted TOP-INFO has an adjacent score tie."
  (let ((previous (nucleo-completion--top-info-score (car top-info)))
        (top-info (cdr top-info))
        tied)
    (while (and top-info (not tied))
      (let ((score (nucleo-completion--top-info-score (car top-info))))
        (when (equal previous score)
          (setq tied t))
        (setq previous score
              top-info (cdr top-info))))
    tied))

(defun nucleo-completion--sort-top-info-ties-by-history
    (top-info rank-table)
  "Sort TOP-INFO by score and history rank using RANK-TABLE."
  (if (not (nucleo-completion--top-info-adjacent-score-tie-p top-info))
      top-info
    (mapcar
     #'car
     (sort
      (cl-loop for entry in top-info
               for position from 0
               collect (list entry position))
      (lambda (a b)
        (let ((entry-a (car a))
              (entry-b (car b)))
          (nucleo-completion--history-sort-before-p
           (nucleo-completion--top-info-candidate entry-a)
           (nucleo-completion--top-info-score entry-a)
           (cadr a)
           (nucleo-completion--top-info-candidate entry-b)
           (nucleo-completion--top-info-score entry-b)
           (cadr b)
           rank-table)))))))

(defun nucleo-completion--candidate-adjacent-score-tie-p
    (candidates scores)
  "Return non-nil when sorted CANDIDATES have an adjacent score tie.
SCORES are parallel to CANDIDATES.  When SCORES is shorter than
CANDIDATES, missing scores are treated as nil."
  (let ((previous (car scores))
        (candidates (cdr candidates))
        (scores (cdr scores))
        tied)
    (while (and candidates (not tied))
      (let ((score (car scores)))
        (when (equal previous score)
          (setq tied t))
        (setq previous score
              candidates (cdr candidates))
        (when scores
          (setq scores (cdr scores)))))
    tied))

(defun nucleo-completion--history-sort-items (candidates full-scores)
  "Return history sort items for CANDIDATES and FULL-SCORES.
The result preserves all CANDIDATES even when FULL-SCORES is
shorter than the candidate list."
  (let ((scores full-scores)
        (position 0)
        result)
    (dolist (candidate candidates (nreverse result))
      (push (list candidate (car scores) position) result)
      (when scores
        (setq scores (cdr scores)))
      (setq position (1+ position)))))

(defun nucleo-completion--sort-bundle-ties-by-history
    (bundle rank-table)
  "Sort equal-score candidates in BUNDLE by history using RANK-TABLE.
This is used for older Rust modules that do not provide the
history-aware batch API.  BUNDLE must include FULL-SCORES."
  (pcase-let ((`(,candidates ,top-info ,full-scores) bundle))
    (if (or (null candidates)
            (null full-scores)
            (not (nucleo-completion--candidate-adjacent-score-tie-p
                  candidates full-scores)))
        bundle
      (let ((items
             (sort
              (nucleo-completion--history-sort-items
               candidates full-scores)
              (lambda (a b)
                (nucleo-completion--history-sort-before-p
                 (nth 0 a) (nth 1 a) (nth 2 a)
                 (nth 0 b) (nth 1 b) (nth 2 b)
                 rank-table)))))
        (list (mapcar #'car items)
              (nucleo-completion--sort-top-info-ties-by-history
               top-info rank-table)
              (mapcar #'cadr items))))))

(defun nucleo-completion--ascii-string-p (string)
  "Return non-nil if every Unicode character in STRING is ASCII.
Completion frontends may append internal disambiguation characters
above Unicode's maximum codepoint.  Those markers are not visible
text, so they should not promote otherwise ASCII regexp-only
candidates ahead of Nucleo-scored matches."
  (cl-loop for character across string
           never (<= #x80 character nucleo-completion--max-unicode-codepoint)))

(defun nucleo-completion--promote-regexp-only-candidate-p (candidate)
  "Return non-nil when regexp-only CANDIDATE should precede module matches."
  (pcase nucleo-completion-regexp-only-match-priority
    ('before t)
    ('after nil)
    ('non-ascii (not (nucleo-completion--ascii-string-p candidate)))
    (_ (not (nucleo-completion--ascii-string-p candidate)))))

(defun nucleo-completion--split-regexp-only-candidates (candidates)
  "Split regexp-only CANDIDATES into before- and after-module lists.
Return (BEFORE . AFTER)."
  (pcase nucleo-completion-regexp-only-match-priority
    ('before (cons candidates nil))
    ('after (cons nil candidates))
    (_
     (let (before after)
       (dolist (candidate candidates)
         (if (nucleo-completion--promote-regexp-only-candidate-p candidate)
             (push candidate before)
           (push candidate after)))
       (cons (nreverse before) (nreverse after))))))

(defun nucleo-completion--at-least-as-many-candidates-p
    (candidates reference)
  "Return non-nil when CANDIDATES has at least as many items as REFERENCE."
  (let ((candidates candidates)
        (reference reference))
    (while (and candidates reference)
      (setq candidates (cdr candidates)
            reference (cdr reference)))
    (null reference)))

(defun nucleo-completion--regexp-only-candidates
    (needle scorable module-candidates)
  "Return SCORABLE candidates not in MODULE-CANDIDATES that match NEEDLE regexps."
  (unless (nucleo-completion--at-least-as-many-candidates-p
           module-candidates scorable)
    (let ((seen (and module-candidates (make-hash-table :test #'equal)))
          (case-fold-search completion-ignore-case)
          (groups (nucleo-completion--regexp-only-regexp-groups
                   needle (lambda (term) (cons 'subsequence term)))))
      (dolist (candidate module-candidates)
        (puthash candidate t seen))
      (cl-loop for candidate in scorable
               unless (and seen (gethash candidate seen))
               when (nucleo-completion--regexp-match-p groups candidate)
               collect candidate))))

(defun nucleo-completion--regexp-only-top-info (candidates score)
  "Return synthetic top-info entries for regexp-only CANDIDATES with SCORE."
  (mapcar (lambda (candidate) (list candidate score nil)) candidates))

(defun nucleo-completion--order-regexp-only-language-matches (needle candidates)
  "Rank language matches for NEEDLE while keeping equal CANDIDATES in order."
  (let* ((initials (nucleo-completion--pinyin-initials-enabled-p))
         (priority-function
          (cond
           (initials #'nucleo-completion-language-match-priority)
           ((fboundp 'nucleo-completion-filename-match-priority)
            #'nucleo-completion-filename-match-priority)))
         (matchers
          (when (and (cdr candidates)
                     nucleo-completion-languages
                     priority-function)
            (cl-loop for term in (nucleo-completion--terms needle)
                     when (or initials (string-match-p "[.．]" term))
                     append (cl-remove-if-not
                             #'user-ptrp
                             (nucleo-completion--regexp-function-regexps term))))))
    (if (null matchers)
        candidates
      (let ((ranked
             (mapcar
              (lambda (candidate)
                (cons
                 (condition-case err
                     (funcall priority-function matchers candidate completion-ignore-case)
                   (wrong-type-argument
                    (unless (nucleo-completion--module-unicode-error-p err)
                      (signal (car err) (cdr err)))
                    ;; A trailing disambiguation marker is invisible and
                    ;; should not make the extension look non-terminal.
                    (let ((end (length candidate)))
                      (while (and (> end 0)
                                  (> (aref candidate (1- end))
                                     nucleo-completion--max-unicode-codepoint))
                        (setq end (1- end)))
                      (funcall priority-function
                               matchers
                               (nucleo-completion--language-match-text
                                (substring candidate 0 end))
                               completion-ignore-case))))
                 candidate))
              candidates)))
        (mapcar #'cdr (cl-stable-sort ranked #'> :key #'car))))))

(defun nucleo-completion--regexp-only-score-candidates
    (candidates score propertize-p)
  "Return (CANDIDATES . SCORES) for regexp-only CANDIDATES.
Every entry in SCORES is SCORE.  When PROPERTIZE-P is non-nil,
return copied candidates carrying SCORE as a text property;
otherwise preserve the original CANDIDATES list."
  (let (scores)
    (if propertize-p
        (let (propertized)
          (dolist (candidate candidates)
            (push (nucleo-completion--propertize-score candidate score)
                  propertized)
            (push score scores))
          (cons (nreverse propertized) (nreverse scores)))
      (dolist (_candidate candidates)
        (push score scores))
      (cons candidates (nreverse scores)))))

(defun nucleo-completion--merge-regexp-only-matches
    (needle scorable bundle include-top-info-p
            &optional precomputed-extra-p precomputed-extra)
  "Return BUNDLE merged with regexp-only matches from SCORABLE.
NEEDLE is the current completion pattern.
BUNDLE is (CANDIDATES TOP-INFO FULL-SCORES).  Return a new
bundle with the same shape.  When INCLUDE-TOP-INFO-P is non-nil,
each regexp-only candidate gets a synthetic top-info entry (CAND
MAX-SCORE nil) so the score-band highlighter still classifies
these matches in the high band.  FULL-SCORES, when present, is
extended with MAX-SCORE entries to keep the parallel-array
invariant.  MAX-SCORE is only computed when either extension is
needed.

When PRECOMPUTED-EXTRA-P is non-nil, use PRECOMPUTED-EXTRA even if
it is nil, instead of scanning SCORABLE.  Candidates are partitioned
according to `nucleo-completion-regexp-only-match-priority'."
  (pcase-let* ((`(,module-candidates ,top-info ,full-scores) bundle)
               (extra (if precomputed-extra-p precomputed-extra
                        (nucleo-completion--order-regexp-only-language-matches
                         needle
                         (nucleo-completion--regexp-only-candidates
                          needle scorable module-candidates)))))
    (if (null extra)
        bundle
      (let* ((max-score (when (or full-scores include-top-info-p)
                          (or (nucleo-completion--max-score
                               top-info full-scores)
                              1)))
             (split (nucleo-completion--split-regexp-only-candidates extra))
             (before (car split))
             (after (cdr split))
             before-scores
             after-scores)
        (when full-scores
          (pcase-let ((`(,scored-before . ,scores-before)
                       (nucleo-completion--regexp-only-score-candidates
                        before max-score
                        nucleo-completion-highlight-score-bands))
                      (`(,scored-after . ,scores-after)
                       (nucleo-completion--regexp-only-score-candidates
                        after max-score
                        nucleo-completion-highlight-score-bands)))
            (setq before scored-before
                  after scored-after
                  before-scores scores-before
                  after-scores scores-after)))
        (list (append before module-candidates after)
              (if include-top-info-p
                  (append
                   (nucleo-completion--regexp-only-top-info before max-score)
                   top-info
                   (nucleo-completion--regexp-only-top-info after max-score))
                top-info)
              (when full-scores
                (append before-scores full-scores after-scores)))))))

(defun nucleo-completion--exact-word-regexps (needle)
  "Return regexps that match NEEDLE terms as complete words."
  (nucleo-completion--cached
   nucleo-completion--exact-word-regexp-cache
   needle
   (lambda () (nucleo-completion--exact-word-regexps-1 needle))))

(defun nucleo-completion--exact-word-regexps-1 (needle)
  "Return uncached regexps that match NEEDLE terms as complete words."
  (mapcar (lambda (term)
            (rx (or string-start (not (any alnum "_")))
                (literal term)
                (or string-end (not (any alnum "_")))))
          (nucleo-completion--terms needle)))

(defun nucleo-completion--exact-word-match-p (needle candidate)
  "Return non-nil when every NEEDLE term occurs as a word in CANDIDATE."
  (let ((case-fold-search completion-ignore-case))
    (cl-every (lambda (regexp)
                (string-match-p regexp candidate))
              (nucleo-completion--exact-word-regexps needle))))

(defun nucleo-completion--high-score-p
    (needle candidate score max-score)
  "Return non-nil if CANDIDATE belongs to NEEDLE's high score band.
SCORE is compared to MAX-SCORE."
  (or (nucleo-completion--numeric-high-score-p score max-score)
      (nucleo-completion--exact-word-match-p needle candidate)))

(defun nucleo-completion--numeric-high-score-p (score max-score)
  "Return non-nil when SCORE is high enough relative to MAX-SCORE."
  (and (numberp score)
       (numberp max-score)
       (> max-score 0)
       (>= score (* max-score
                    (nucleo-completion--high-score-ratio)))))

(defun nucleo-completion--score-band-needs-exact-cache-p (score max-score)
  "Return non-nil when SCORE may need exact-word fallback under MAX-SCORE."
  (and nucleo-completion-highlight-score-bands
       score
       (not (nucleo-completion--numeric-high-score-p score max-score))))

(defun nucleo-completion--high-score-ratio ()
  "Return `nucleo-completion-high-score-ratio' clamped to [0, 1]."
  (if (numberp nucleo-completion-high-score-ratio)
      (min 1.0 (max 0.0 nucleo-completion-high-score-ratio))
    0.85))

(defun nucleo-completion--score-band-face
    (needle candidate score max-score)
  "Return the score-band face for CANDIDATE matching NEEDLE.
SCORE is compared to MAX-SCORE."
  (if (nucleo-completion--high-score-p needle candidate score max-score)
      (append '(nucleo-completion-high-score-face)
              nucleo-completion-high-score-emphasis)
    'nucleo-completion-low-score-face))

(defun nucleo-completion--apply-score-band
    (needle haystack score max-score)
  "Apply a score-band background to HAYSTACK for NEEDLE.
SCORE is compared to MAX-SCORE."
  (when (and nucleo-completion-highlight-score-bands score)
    (add-face-text-property
     0 (length haystack)
     (nucleo-completion--score-band-face needle haystack score max-score)
     t haystack))
  haystack)

(defun nucleo-completion--highlight-regexp (regexp haystack)
  "Highlight REGEXP matches in HAYSTACK."
  (let ((start 0))
    (while (and (<= start (length haystack))
                (string-match regexp haystack start))
      (let ((beg (match-beginning 0))
            (end (match-end 0)))
        (if (= beg end)
            (setq start (1+ end))
          (add-face-text-property beg end 'completions-common-part nil haystack)
          (setq start end))))))

(defun nucleo-completion--highlight-language (matcher haystack)
  "Highlight MATCHER's matches in HAYSTACK."
  (let ((start 0)
        match)
    (while (setq match (nucleo-completion--language-match matcher haystack start))
      (setq start (cdr match))
      (add-face-text-property (car match) start
                              'completions-common-part nil haystack))))

(defun nucleo-completion-highlight (needle haystack &optional indices)
  "Highlight destructively the NEEDLE matches in HAYSTACK.
When INDICES is non-nil, highlight those precomputed match
positions instead of recomputing a subsequence match."
  (let* ((case-fold-search completion-ignore-case)
         (terms (and (or (not indices) (nucleo-completion--regexp-expanders))
                     (nucleo-completion--terms needle))))
    (if indices
        (dolist (index indices)
          (when (and (integerp index)
                     (<= 0 index)
                     (< index (length haystack)))
            (add-face-text-property index (1+ index)
                                    'completions-common-part nil haystack)))
      (dolist (term terms)
        (let ((start 0))
          (cl-loop for ch across term
                   for match = (string-match-p (regexp-quote (char-to-string ch))
                                               haystack start)
                   while match
                   do (add-face-text-property match (1+ match)
                                              'completions-common-part nil haystack)
                   (setq start (1+ match))))))
    (when (nucleo-completion--regexp-expanders)
      (save-match-data
        (dolist (term terms)
          (dolist (matcher (nucleo-completion--regexp-function-regexps term))
            (if (stringp matcher)
                (nucleo-completion--highlight-regexp matcher haystack)
              (nucleo-completion--highlight-language matcher haystack)))))))
  haystack)

(defun nucleo-completion--highlight-candidate
    (needle haystack &optional score max-score indices)
  "Highlight HAYSTACK against NEEDLE with match and optional score-band faces.
SCORE is compared to MAX-SCORE when both are non-nil."
  (setq haystack (nucleo-completion--apply-score-band
                  needle haystack score max-score))
  (nucleo-completion-highlight needle haystack indices))

(defun nucleo-completion--initial-completion-data (prefix table pred)
  "Return (CANDIDATES . BASE-SIZE) for PREFIX in TABLE with PRED.
Keep the caller's `completion-regexp-list'.  Generating a
fuzzy regexp here would let Emacs backtrack before the linear scan."
  (let* (;; Emacs allows strings, symbols and alist entries in the same table.
         (data (if (and (string-empty-p prefix) (not pred)
                        (not completion-regexp-list)
                        (stringp (car-safe table)) (cl-every #'stringp table))
                   (cons table nil)
                 (nucleo-completion--split-base-size
                  (all-completions prefix table pred))))
         (candidates (car data)))
    ;; Like flex, score and return the unquoted text.  The list may
    ;; belong to the caller, so copy it only when a substitution is needed.
    (if (cl-some (lambda (s) (get-text-property 0 'completion--unquoted s))
                 candidates)
        (cons (mapcar (lambda (s)
                        (or (get-text-property 0 'completion--unquoted s) s))
                      candidates)
              (cdr data))
      data)))

(defun nucleo-completion--copy-without-base-size (candidates)
  "Return a proper-list copy of CANDIDATES without its base-size marker."
  ;; Count only cons cells.  The final integer belongs to the table.
  (take (safe-length candidates) candidates))

(defun nucleo-completion--split-base-size (candidates)
  "Return (COMPLETIONS . BASE-SIZE) for CANDIDATES.
COMPLETIONS is a proper list suitable for filtering.  BASE-SIZE
is the integer marker from CANDIDATES' last cdr, or nil."
  (let ((base-size (cdr (last candidates))))
    (if (integerp base-size)
        (cons (nucleo-completion--copy-without-base-size candidates) base-size)
      (cons candidates nil))))

(defun nucleo-completion--active-history-variable-p ()
  "Return non-nil when minibuffer history tie sorting has usable history state."
  (and nucleo-completion-sort-ties-by-history
       (minibufferp)
       (boundp 'minibuffer-history-variable)
       (symbolp minibuffer-history-variable)
       (not (eq minibuffer-history-variable t))
       (boundp minibuffer-history-variable)))

(defun nucleo-completion--history-candidate-key (candidate)
  "Return CANDIDATE's string key for history lookup."
  (when (stringp candidate)
    candidate))

(defun nucleo-completion--history-default ()
  "Return the active minibuffer default as a string, or nil."
  (cond
   ((not (boundp 'minibuffer-default)) nil)
   ((stringp minibuffer-default) minibuffer-default)
   ((stringp (car-safe minibuffer-default)) (car minibuffer-default))))

(defun nucleo-completion--history-entry-candidate (prefix entry)
  "Return history ENTRY as a candidate relative to PREFIX, or nil."
  (when (stringp entry)
    (if (string-empty-p prefix)
        entry
      (when (string-prefix-p prefix entry)
        (substring entry (length prefix))))))

(defun nucleo-completion--history-rank-table-from-entries (entries &optional prefix)
  "Return a hash table mapping history ENTRIES under PREFIX to ranks."
  (let ((rank 0)
        (prefix (or prefix ""))
        table)
    (dolist (entry entries)
      (when-let* ((candidate (nucleo-completion--history-entry-candidate
                              prefix entry)))
        (unless table
          (setq table (make-hash-table :test #'equal)))
        (unless (gethash candidate table)
          (puthash candidate rank table)
          (setq rank (1+ rank)))))
    table))

(defun nucleo-completion--minibuffer-history-rank-table (prefix)
  "Return a hash table mapping minibuffer history candidates under PREFIX."
  (when (nucleo-completion--active-history-variable-p)
    (let* ((history (symbol-value minibuffer-history-variable))
           (entries (if (listp history) history nil))
           (default (nucleo-completion--history-default)))
      (nucleo-completion--history-rank-table-from-entries
       (if default (cons default entries) entries)
       prefix))))

(defun nucleo-completion--corfu-history-rank-table ()
  "Return a hash table mapping Corfu history candidates to ranks."
  (when (and nucleo-completion-sort-ties-by-history
             (not (minibufferp))
             (bound-and-true-p corfu-history-mode)
             (boundp 'corfu-history)
             (listp corfu-history))
    (nucleo-completion--history-rank-table-from-entries corfu-history)))

(defun nucleo-completion--history-rank-table (prefix)
  "Return a hash table mapping available history candidates to ranks.
PREFIX is used to interpret minibuffer history entries.  Ordinary
buffer completion uses `corfu-history' without prefix stripping
when `corfu-history-mode' is enabled."
  (or (nucleo-completion--minibuffer-history-rank-table prefix)
      (nucleo-completion--corfu-history-rank-table)))

(defun nucleo-completion--history-ranking (prefix candidates)
  "Return (RANKS . TABLE) for CANDIDATES under PREFIX, or nil.
RANKS is parallel to CANDIDATES and contains integers for
history entries and nil for candidates not present in history.
TABLE maps candidate strings to their history ranks."
  (when (cdr candidates)
    (let ((table (nucleo-completion--history-rank-table prefix)))
      (when table
        (let (ranks any)
          (dolist (candidate candidates)
            (let ((rank (gethash
                         (nucleo-completion--history-candidate-key candidate)
                         table)))
              (when rank
                (setq any t))
              (push rank ranks)))
          (when any
            (cons (nreverse ranks) table)))))))

(defun nucleo-completion--native-score-properties (bundle)
  "Attach requested scores to the native candidates in BUNDLE.
The fourth slot is (BEFORE-COUNT . FUZZY-COUNT), locating fuzzy
matches inside the merged result.  Fuzzy matches always carry
requested scores; regexp-only matches carry them only when score
bands are enabled, matching the compatibility path.  Native result
list cells are fresh, so replacing their strings preserves the
original completion table and candidate text properties."
  (let* ((range (nth 3 bundle))
         (start (car range))
         (end (+ start (cdr range)))
         (index 0)
         (cell (nucleo-completion--bundle-candidates bundle))
         (scores (nucleo-completion--bundle-full-scores bundle)))
    (while (and cell scores)
      (let* ((candidate (car cell))
             (score (car scores))
             (fuzzy-p (and (>= index start) (< index end))))
        (when (if fuzzy-p
                  (not (equal (nucleo-completion--candidate-score candidate)
                              score))
                nucleo-completion-highlight-score-bands)
          (setcar cell (nucleo-completion--propertize-score candidate score))))
      (setq cell (cdr cell)
            scores (cdr scores)
            index (1+ index)))))

(defun nucleo-completion--native-completion-results
    (prefix needle all expanded-regexp-p highlight-limit need-full-scores)
  "Return native completion data, or request the compatibility path.
PREFIX, NEEDLE, ALL, EXPANDED-REGEXP-P, HIGHLIGHT-LIMIT and
NEED-FULL-SCORES describe the completion request.  History keys
are normalized by Emacs, but candidate lookup and regexp-only
merging happen during the native scan.  Return
`nucleo-completion-unsupported-regexp' when the older path is needed,
including when scrubbing could change history identity."
  (catch 'nucleo-completion-native-unavailable
    (unless (and (nucleo-completion--module-ready-p)
                 (fboundp 'nucleo-completion-candidates-with-options)
                 (not nucleo-completion-scrub-non-unicode-candidates)
                 (not nucleo-completion--force-scrub-non-unicode-candidates))
      (throw 'nucleo-completion-native-unavailable
             'nucleo-completion-unsupported-regexp))
    (let* ((rank-table (and (cdr all)
                            (nucleo-completion--history-rank-table prefix)))
           (regexp-groups
            (and expanded-regexp-p nucleo-completion-languages
                 (null nucleo-completion-regexp-functions)
                 (length> all
                          (1- nucleo-completion--native-regexp-minimum-candidates))
                 (nucleo-completion--native-regexp-groups needle)))
           (include-extra-info (and (> highlight-limit 0)
                                    nucleo-completion-highlight-score-bands
                                    (not need-full-scores)))
           history-entries bundle)
      (unless (or rank-table regexp-groups)
        (throw 'nucleo-completion-native-unavailable
               'nucleo-completion-unsupported-regexp))
      (when rank-table
        (maphash
         (lambda (candidate rank)
           ;; A history key may contain Consult disambiguation characters
           ;; even when every candidate is valid Unicode.  Keep those keys
           ;; on the compatibility path instead of scrubbing their identity.
           (unless (nucleo-completion--unicode-string-p candidate)
             (throw 'nucleo-completion-native-unavailable
                    'nucleo-completion-unsupported-regexp))
           (push (cons candidate rank) history-entries))
         rank-table))
      (condition-case err
          (progn
            (setq bundle
                  (nucleo-completion-candidates-with-options
                   needle all completion-ignore-case
                   nucleo-completion-sort-ties-by-length
                   nucleo-completion-sort-ties-alphabetically history-entries
                   highlight-limit need-full-scores
                   regexp-groups
                   nucleo-completion-regexp-only-match-priority
                   include-extra-info))
            (when (eq bundle 'nucleo-completion-unsupported-regexp)
              (setq regexp-groups nil
                    bundle
                    (nucleo-completion-candidates-with-options
                     needle all completion-ignore-case
                     nucleo-completion-sort-ties-by-length
                     nucleo-completion-sort-ties-alphabetically history-entries
                     highlight-limit need-full-scores nil
                     nucleo-completion-regexp-only-match-priority nil)))
            (when (nucleo-completion--bundle-interrupted-p bundle)
              (throw 'nucleo-completion-interrupted
                     nucleo-completion--interrupted-sentinel))
            (when need-full-scores
              (nucleo-completion--native-score-properties bundle))
            (setq bundle (list (nth 0 bundle) (nth 1 bundle) (nth 2 bundle)))
            (when (and expanded-regexp-p (not regexp-groups))
              (setq bundle
                    (nucleo-completion--merge-regexp-only-matches
                     needle all bundle include-extra-info)))
            (list (nucleo-completion--bundle-candidates bundle) bundle
                  (nucleo-completion--bundle-top-info bundle)
                  (nucleo-completion--bundle-full-scores bundle)))
        (wrong-type-argument
         (if (nucleo-completion--module-unicode-error-p err)
             ;; The legacy wrapper retries with scrubbing and ranks original
             ;; candidates, so distinct disambiguated strings stay distinct.
             'nucleo-completion-unsupported-regexp
           (signal (car err) (cdr err))))))))

(defun nucleo-completion--module-completion-results
    (prefix needle all expanded-regexp-p highlight-limit need-full-scores)
  "Return module completion data for NEEDLE and ALL under PREFIX.
EXPANDED-REGEXP-P, HIGHLIGHT-LIMIT and NEED-FULL-SCORES select
language matching and display data.  Prefer native history lookup
and merging when supported; retain the older API for compatibility."
  (let ((result (nucleo-completion--native-completion-results
                 prefix needle all expanded-regexp-p
                 highlight-limit need-full-scores)))
    (if (eq result 'nucleo-completion-unsupported-regexp)
        (nucleo-completion--legacy-module-completion-results
         prefix needle all expanded-regexp-p highlight-limit need-full-scores)
      result)))

(defun nucleo-completion--legacy-module-completion-results
    (prefix needle all expanded-regexp-p highlight-limit need-full-scores)
  "Return module-backed filtering result for NEEDLE and ALL.
PREFIX is used to interpret minibuffer history entries.  When
EXPANDED-REGEXP-P is non-nil, merge regexp-only matches.
HIGHLIGHT-LIMIT and NEED-FULL-SCORES are passed to the module.
The return value has the shape (ALL BUNDLE TOP-INFO FULL-SCORES)."
  (let* ((history-ranking (nucleo-completion--history-ranking prefix all))
         (history-ranks (car-safe history-ranking))
         (history-rank-table (cdr-safe history-ranking))
         (fast-p (and expanded-regexp-p nucleo-completion-languages
                      (null nucleo-completion-regexp-functions)
                      (not completion-ignore-case)
                      (length> all
                               (1- nucleo-completion--native-regexp-minimum-candidates))
                      (nucleo-completion--module-ready-p)
                      (fboundp 'nucleo-completion-candidates-with-regexp-groups)))
         (module-history-p (and history-ranks
                                (or fast-p
                                    (nucleo-completion--module-supports-history-p))))
         (requested-full-scores need-full-scores)
         (need-full-scores (or need-full-scores
                               (and history-ranks (not module-history-p))))
         (bundle (nucleo-completion--module-results
                  needle all completion-ignore-case highlight-limit need-full-scores
                  (and module-history-p history-ranks)
                  (and fast-p (nucleo-completion--regexp-only-regexp-groups needle))))
         extra top-info full-scores)
    (when (eq bundle 'nucleo-completion-unsupported-regexp)
      (setq fast-p nil
            module-history-p (and history-ranks
                                  (nucleo-completion--module-supports-history-p))
            need-full-scores (or requested-full-scores
                                 (and history-ranks (not module-history-p)))
            bundle (nucleo-completion--module-results
                    needle all completion-ignore-case highlight-limit need-full-scores
                    (and module-history-p history-ranks))))
    (when (and fast-p (not (nucleo-completion--bundle-interrupted-p bundle)))
      (setq extra (nth 3 bundle)
            bundle (list (nth 0 bundle) (nth 1 bundle) (nth 2 bundle))))
    (when (nucleo-completion--bundle-interrupted-p bundle)
      (throw 'nucleo-completion-interrupted
             nucleo-completion--interrupted-sentinel))
    (when (and history-rank-table (not module-history-p))
      (setq bundle
            (nucleo-completion--sort-bundle-ties-by-history
             bundle history-rank-table)))
    (when expanded-regexp-p
      (setq bundle
            (nucleo-completion--merge-regexp-only-matches
             needle all bundle
             (and (> highlight-limit 0)
                  nucleo-completion-highlight-score-bands
                  (not need-full-scores))
             fast-p extra)))
    (setq top-info (nucleo-completion--bundle-top-info bundle)
          full-scores (nucleo-completion--bundle-full-scores bundle))
    (list (nucleo-completion--bundle-candidates bundle)
          bundle top-info full-scores)))

(defun nucleo-completion--split-exclusions (needle)
  "Return (POSITIVE . NEGATIVE) patterns if NEEDLE has exclusions.
Only unescaped ASCII spaces separate atoms in Nucleo's pattern syntax."
  (let ((start 0) positive negative)
    (while (string-match "\\(?:\\\\ \\|[^ ]\\)+" needle start)
      (let ((atom (match-string 0 needle)))
        (setq start (match-end 0))
        (if (string-prefix-p "!" atom)
            (push atom negative)
          (push atom positive))))
    (when negative
      (cons (and positive (string-join (nreverse positive) " "))
            (string-join (nreverse negative) " ")))))

(defun nucleo-completion--filter-completions
    (prefix needle all module-p expanded-regexp-p
            highlight-limit need-full-scores)
  "Return filtered completion data for NEEDLE and ALL.
PREFIX is used to interpret minibuffer history entries.  MODULE-P
selects the Rust module path.  EXPANDED-REGEXP-P, HIGHLIGHT-LIMIT,
and NEED-FULL-SCORES are passed through when the module path is used.
The return value has the shape (ALL BUNDLE TOP-INFO FULL-SCORES)."
  (cond
   ((or (null all) (string= needle ""))
    (list all nil nil nil))
   (module-p
    ;; Expansion groups only express positive alternatives.  Filter the
    ;; source first so neither merge path can reintroduce excluded rows.
    (when-let* (((and expanded-regexp-p (string-search "!" needle)))
                (patterns (nucleo-completion--split-exclusions needle)))
      (if (car patterns)
          (let ((nucleo-completion-sort-ties-by-length nil)
                (nucleo-completion-sort-ties-alphabetically nil)
                (nucleo-completion-sort-ties-by-history nil))
            (setq all (nucleo-completion--module-filter
                       (cdr patterns) all completion-ignore-case)
                  needle (car patterns)
                  expanded-regexp-p (nucleo-completion--expanded-regexp-p needle)))
        (setq needle (cdr patterns)
              expanded-regexp-p nil)))
    (nucleo-completion--module-completion-results
     prefix needle all expanded-regexp-p highlight-limit need-full-scores))
   (t
    (list (nucleo-completion--fallback-filter needle all prefix)
          nil nil nil))))

(cl-defstruct (nucleo-completion--context
               (:constructor nucleo-completion--make-context))
  "Source and filtering settings for an interrupt-reusable result."
  table predicate regexp-list ignore-case regexp-functions languages expanders
  regexp-minimum-term-length sort-history sort-length sort-alphabetically
  regexp-priority migemo-dictionaries insertion-snapshot)

(defconst nucleo-completion--insertion-snapshot-limit 256
  "Maximum number of strings to save for interrupted insertion.")

(defconst nucleo-completion--insertion-snapshot-bytes 16384
  "Maximum total string bytes to save for interrupted insertion.")

(defun nucleo-completion--insertion-snapshot (table)
  "Copy small plain string lists to detect new matches in TABLE.
Check the bounds before copying.  Large and dynamic sources can still
reuse their ranked candidates for display."
  (when (and (consp table)
             (not (length> table nucleo-completion--insertion-snapshot-limit))
             (let ((remaining nucleo-completion--insertion-snapshot-bytes))
               (cl-loop for item in table
                        always (and (stringp item)
                                    (>= (cl-decf remaining (string-bytes item)) 0)
                                    (not (nucleo-completion--string-properties-p item))))))
    (mapcar #'substring-no-properties table)))

(cl-defun nucleo-completion--completion-context
    (table pred regexp-list
           &optional (insertion-snapshot
                      ;; A predicate can admit new rows without a table edit.
                      (and (null pred)
                           (nucleo-completion--insertion-snapshot table))))
  "Return the completion context for an interrupt-reusable result.
TABLE and PRED identify the completion source.  REGEXP-LIST is
the caller's external `completion-regexp-list'.  The remaining
values are filtering options that can change which candidates are
available or how the reusable snapshot is ordered.  Pass the saved
INSERTION-SNAPSHOT when comparing display settings."
  (nucleo-completion--make-context
   :table table :predicate pred
   :insertion-snapshot insertion-snapshot
   :regexp-list (if (listp regexp-list)
                    (mapcar #'copy-sequence regexp-list)
                  regexp-list)
   :ignore-case completion-ignore-case
   :regexp-functions (if (listp nucleo-completion-regexp-functions)
                         (copy-sequence nucleo-completion-regexp-functions)
                       nucleo-completion-regexp-functions)
   :languages (copy-sequence nucleo-completion-languages)
   :expanders (nucleo-completion--regexp-expanders)
   :migemo-dictionaries (nucleo-completion--migemo-dictionaries)
   :regexp-minimum-term-length (nucleo-completion--regexp-minimum-term-length)
   :sort-history nucleo-completion-sort-ties-by-history
   :sort-length nucleo-completion-sort-ties-by-length
   :sort-alphabetically nucleo-completion-sort-ties-alphabetically
   :regexp-priority nucleo-completion-regexp-only-match-priority))

(defun nucleo-completion--completion-context-matches-p
    (context table pred regexp-list)
  "Return non-nil when CONTEXT can be reused for TABLE, PRED, and REGEXP-LIST.
The completion table and predicate are compared by identity.  A
matching prefix is not enough: interrupt reuse must not leak
candidates from a different completion source."
  (and (nucleo-completion--context-p context)
       (eq (nucleo-completion--context-table context) table)
       (eq (nucleo-completion--context-predicate context) pred)
       (equal context
              (nucleo-completion--completion-context
               table pred regexp-list
               (nucleo-completion--context-insertion-snapshot context)))))

(defun nucleo-completion--record-current-result
    (prefix needle all context &optional base-size top-info)
  "Record ALL as the current completion result for PREFIX and NEEDLE.
CONTEXT describes the completion source that produced ALL.
BASE-SIZE is the completion table's base-size marker before
PREFIX is applied.  TOP-INFO preserves native match positions for
an unchanged query."
  (let ((prefix (if (stringp prefix) prefix "")))
    (setq nucleo-completion--filtering-p (not (string= needle "")))
    (setq nucleo-completion--current-prefix prefix
          nucleo-completion--current-pattern needle
          nucleo-completion--current-base-size base-size
          nucleo-completion--current-context context
          nucleo-completion--current-top-info top-info
          nucleo-completion--current-result
          (copy-sequence all))))

(defun nucleo-completion--current-pattern-refinement-p (pattern)
  "Return non-nil when PATTERN can reuse the current result.
Only extend plain ASCII queries over ASCII candidates.  The Lisp
subsequence filter cannot reproduce Nucleo's pattern operators or
Unicode normalization, and expanders can add matches as we type."
  (and (stringp nucleo-completion--current-pattern)
       (or (string= nucleo-completion--current-pattern pattern)
           (and (not (nucleo-completion--regexp-expanders))
                (string-prefix-p nucleo-completion--current-pattern
                                 pattern completion-ignore-case)
                (let ((case-fold-search nil))
                  (and (string-match-p "\\`[a-zA-Z0-9 ./_-]+\\'" pattern)
                       (cl-every (lambda (candidate)
                                   (not (string-match-p "[^[:ascii:]]" candidate)))
                                 nucleo-completion--current-result)))))))

(defun nucleo-completion--clear-completion-state (prefix filtering-p)
  "Clear reusable completion state for PREFIX.
FILTERING-P becomes the new value of
`nucleo-completion--filtering-p'."
  (setq nucleo-completion--filtering-p filtering-p
        nucleo-completion--current-prefix (if (stringp prefix) prefix "")
        nucleo-completion--current-pattern nil
        nucleo-completion--current-base-size nil
        nucleo-completion--current-context nil
        nucleo-completion--current-top-info nil
        nucleo-completion--lazy-highlight nil
        nucleo-completion--current-result nil)
  (when (boundp 'completion-lazy-hilit-fn)
    (setq completion-lazy-hilit-fn nil)))

(defun nucleo-completion--reset-completion-state ()
  "Clear state from a Nucleo completion attempt with no result."
  (nucleo-completion--clear-completion-state "" nil))

(defun nucleo-completion--install-lazy-highlight
    (needle top-info max-score &optional ignore-scores)
  "Install lazy highlighting for NEEDLE.
TOP-INFO provides score and index lookup data.  MAX-SCORE is used
for score-band classification.  IGNORE-SCORES suppresses score properties
from an older result reused after an interruption.
The callback retains only this result's pass caches and settings."
  (let ((regexp-cache nucleo-completion--regexp-cache)
        (terms-cache nucleo-completion--terms-cache)
        (languages (copy-sequence nucleo-completion-languages))
        (pinyin-initials nucleo-completion-pinyin-initials)
        (migemo-files (copy-sequence nucleo-completion-migemo-dictionary-files))
        (regexp-functions (copy-sequence nucleo-completion-regexp-functions))
        (minimum-term-length nucleo-completion-regexp-minimum-term-length)
        (ignore-case completion-ignore-case)
        (score-bands nucleo-completion-highlight-score-bands)
        (score-ratio nucleo-completion-high-score-ratio)
        (score-emphasis (copy-sequence nucleo-completion-high-score-emphasis))
        (info-hash (and top-info
                        (nucleo-completion--top-info-hash top-info)))
        exact-word-regexp-cache)
    (setq completion-lazy-hilit-fn
          (lambda (candidate)
            (let* ((nucleo-completion--regexp-cache regexp-cache)
                   (nucleo-completion--terms-cache terms-cache)
                   (nucleo-completion-languages languages)
                   (nucleo-completion-pinyin-initials pinyin-initials)
                   (nucleo-completion-migemo-dictionary-files migemo-files)
                   (nucleo-completion-regexp-functions regexp-functions)
                   (nucleo-completion-regexp-minimum-term-length minimum-term-length)
                   (completion-ignore-case ignore-case)
                   (nucleo-completion-highlight-score-bands score-bands)
                   (nucleo-completion-high-score-ratio score-ratio)
                   (nucleo-completion-high-score-emphasis score-emphasis)
                   (info (and info-hash
                              (gethash candidate info-hash)))
                   (score (and (not ignore-scores)
                               (or (and info
                                        (nucleo-completion--top-info-score
                                         info))
                                   (nucleo-completion--candidate-score
                                    candidate))))
                   (indices (and info
                                 (nucleo-completion--top-info-indices
                                  info))))
              (when (and (nucleo-completion--score-band-needs-exact-cache-p
                          score max-score)
                         (not exact-word-regexp-cache))
                (setq exact-word-regexp-cache
                      (make-hash-table :test #'equal)))
              (let ((nucleo-completion--exact-word-regexp-cache
                     exact-word-regexp-cache))
                (nucleo-completion--highlight-candidate
                 needle candidate score max-score indices))))))
  (puthash completion-lazy-hilit-fn t nucleo-completion--highlight-callbacks)
  (when (and (bound-and-true-p completion-lazy-hilit) (minibufferp))
    (setq nucleo-completion--lazy-highlight
          (cons needle completion-lazy-hilit-fn))))

(defun nucleo-completion--highlight-completions
    (needle all top-info max-score highlight-limit lazy-hilit-p
            &optional ignore-scores)
  "Apply lazy or eager highlighting setup to ALL.
NEEDLE is the current completion pattern.  TOP-INFO, MAX-SCORE,
and HIGHLIGHT-LIMIT provide module metadata.  LAZY-HILIT-P
selects lazy highlighting.  IGNORE-SCORES skips scores from a
previous query when reusing interrupted results."
  ;; `completion-lazy-hilit' copies each string before calling the destructive
  ;; callback.  Eager highlighting must protect the table and snapshot itself.
  (nucleo-completion--install-lazy-highlight
   needle (and (or lazy-hilit-p (> highlight-limit 0)) top-info)
   max-score ignore-scores)
  (unless lazy-hilit-p
    (let ((cell all))
      (while (and cell (> highlight-limit 0))
        (setcar cell (funcall completion-lazy-hilit-fn (copy-sequence (car cell))))
        (setq cell (cdr cell)
              highlight-limit (1- highlight-limit)))))
  all)

(defun nucleo-completion--with-base-size (prefix all &optional base-size)
  "Return ALL with PREFIX and optional BASE-SIZE marker applied."
  (let* ((prefix-size (length prefix))
         (base-size (cond
                     (base-size (+ prefix-size base-size))
                     ((> prefix-size 0) prefix-size))))
    (if (and all base-size)
        (nconc all base-size)
      all)))

(defun nucleo-completion--native-try-result
    (string point table pred &optional allow-point-only)
  "Return TABLE's native `try-completion' refinement for STRING.
POINT is the current point in STRING.  This lets table wrappers
such as `completion-table-with-terminator' add their own final
text while keeping Nucleo responsible for choosing the candidate
set.  When ALLOW-POINT-ONLY is non-nil, return a refinement that
only moves point after an earlier Nucleo completion changed the
text."
  (let* ((beforepoint (substring string 0 point))
         (afterpoint (substring string point))
         (completion (try-completion beforepoint table pred)))
    (when (stringp completion)
      (let* ((suffix (if (fboundp 'completion--merge-suffix)
                         (completion--merge-suffix completion point afterpoint)
                       afterpoint))
             (completed (concat completion suffix))
             (newpoint (length completion)))
        (when (or (not (string= completed string))
                  (and allow-point-only (/= newpoint point)))
          (cons completed newpoint))))))

(defun nucleo-completion--refine-try-result
    (result original-string original-point table pred)
  "Refine RESULT with native `try-completion' for TABLE.
ORIGINAL-STRING and ORIGINAL-POINT describe the user input before
Nucleo filtering.  TABLE and PRED are passed to the native
completion table.  RESULT follows `completion-try-completion'
semantics."
  (let (string point)
    (cond
     ((eq result t)
      (setq string original-string
            point original-point))
     ((and (consp result)
           (stringp (car result))
           (integerp (cdr result))
           (or (not (string= (car result) original-string))
               (/= (cdr result) original-point)))
      (setq string (car result)
            point (cdr result))))
    (if string
        (or (nucleo-completion--native-try-result
             string point table pred
             (and (consp result)
                  (not (string= (car result) original-string))))
            result)
      result)))

(defun nucleo-completion--field-state (string table pred point)
  "Return completion field data for STRING at POINT.
TABLE and PRED identify the completion table and predicate.
The result has the form (POINT PREFIX BEFORE FIELD-SUFFIX
EXTERNAL-SUFFIX PATTERN).  BEFORE is the completion field text
before point.  FIELD-SUFFIX is the text after point that still
belongs to the same completion boundary.  EXTERNAL-SUFFIX is text
after the completion boundary.  PATTERN is BEFORE and
FIELD-SUFFIX concatenated for filtering and highlighting."
  (let* ((point (or point (length string)))
         (beforepoint (substring string 0 point))
         (afterpoint (substring string point))
         (bounds (completion-boundaries beforepoint table pred afterpoint))
         (prefix (substring beforepoint 0 (car bounds)))
         (before (substring beforepoint (car bounds)))
         (field-suffix (substring afterpoint 0 (cdr bounds)))
         (external-suffix (substring afterpoint (cdr bounds))))
    (list point prefix before field-suffix external-suffix
          (concat before field-suffix))))

(defun nucleo-completion--plain-unique-candidates (candidates)
  "Return CANDIDATES without text properties or duplicate strings."
  (cond
   ((null candidates) nil)
   ((null (cdr candidates))
    (list (nucleo-completion--plain-candidate (car candidates))))
   ((null (cddr candidates))
    (let ((first (nucleo-completion--plain-candidate (car candidates)))
          (second (nucleo-completion--plain-candidate (cadr candidates))))
      (if (equal first second)
          (list first)
        (list first second))))
   (t
    (let ((seen (make-hash-table :test #'equal))
          result)
      (dolist (candidate candidates)
        (let ((plain (nucleo-completion--plain-candidate candidate)))
          (unless (gethash plain seen)
            (puthash plain t seen)
            (push plain result))))
      (nreverse result)))))

(defun nucleo-completion--string-properties-p (string)
  "Return non-nil when STRING has text properties."
  (or (text-properties-at 0 string)
      (next-property-change 0 string)))

(defun nucleo-completion--plain-candidate (candidate)
  "Return CANDIDATE without text properties.
Plain strings are returned unchanged to avoid copying hot-path
`try-completion' candidates."
  (if (nucleo-completion--string-properties-p candidate)
      (substring-no-properties candidate)
    candidate))

(defun nucleo-completion--try-result
    (string point prefix pattern suffix candidates &optional module-p)
  "Return a `try-completion' result from filtered CANDIDATES.
STRING and POINT are the original completion input.  PREFIX and
SUFFIX are outside the completion field.  PATTERN is the full
completion field text used for filtering.  MODULE-P allows a native
normalization check outside interrupted completion.  When multiple
candidates exist but their common prefix does not extend PATTERN,
return STRING unchanged at POINT to indicate that matches exist."
  ;; Like flex, ignore extensions only for insertion.  Keep the full ranked
  ;; list for display and for reuse after an interruption.
  (when (and minibuffer-completing-file-name
             (fboundp 'completion-pcm--filename-try-filter))
    (setq candidates (completion-pcm--filename-try-filter candidates)))
  (let ((plain-candidates
         (nucleo-completion--plain-unique-candidates candidates)))
    (cond
     ((null plain-candidates) nil)
     ((null (cdr plain-candidates))
      (let* ((candidate (car plain-candidates))
             (completion (concat prefix candidate suffix))
             (newpoint (+ (length prefix) (length candidate))))
        (if (string= completion string)
            t
          (cons completion newpoint))))
     (t
      (let ((common (try-completion "" plain-candidates)))
        (if (and (stringp common)
                 (> (length common) (length pattern))
                 (or (string-prefix-p pattern common completion-ignore-case)
                     (let ((case-fold-search completion-ignore-case))
                       (nucleo-completion--regexp-match-p
                        (nucleo-completion--term-regexp-groups pattern)
                        common))
                     (and module-p
                          (not (nucleo-completion--ascii-string-p common))
                          (nucleo-completion--module-filter
                           pattern (list common) completion-ignore-case))))
            (cons (concat prefix common suffix)
                  (+ (length prefix) (length common)))
          (cons string point)))))))

(defun nucleo-completion--try-completion-with-filter
    (string table pred field-state module-p expanded-regexp-p)
  "Try completing STRING in TABLE with PRED using the filtered candidates.
FIELD-STATE is the result of `nucleo-completion--field-state'.
MODULE-P and EXPANDED-REGEXP-P select the same matching path as
`nucleo-completion-all-completions'."
  (pcase-let* ((`(,point ,prefix ,_before ,_field-suffix ,suffix ,pattern)
                field-state)
               (context (nucleo-completion--completion-context
                         table pred completion-regexp-list))
               (initial-data (nucleo-completion--initial-completion-data
                              prefix table pred))
               (all (car initial-data))
               (base-size (cdr initial-data)))
    (unless (equal prefix nucleo-completion--current-prefix)
      (nucleo-completion--clear-completion-state prefix nil))
    (pcase-let ((`(,all ,_bundle ,_top-info ,_full-scores)
                 (nucleo-completion--filter-completions
                  prefix pattern all module-p expanded-regexp-p 0 nil)))
      (if all
          (progn
            (nucleo-completion--record-current-result
             prefix pattern all context base-size)
            (nucleo-completion--refine-try-result
             (nucleo-completion--try-result
              string point prefix pattern suffix all module-p)
             string point table pred))
        (nucleo-completion--reset-completion-state)
        nil))))

(defun nucleo-completion--try-completion-1 (string table pred point)
  "Implement `nucleo-completion-try-completion' for STRING.
TABLE, PRED, and POINT follow `completion-try-completion'
semantics."
  (let ((field-state
         (nucleo-completion--field-state string table pred point)))
    (pcase-let ((`(,point ,prefix ,_before ,_field-suffix ,_suffix ,pattern)
                 field-state))
      (cond
       ((nucleo-completion--flex-nospace-p pattern)
        (nucleo-completion--reset-completion-state))
       ((string= pattern "")
        (nucleo-completion--reset-completion-state)
        (nucleo-completion--refine-try-result
         (completion-flex-try-completion string table pred point)
         string point table pred))
       (t
        (nucleo-completion--with-completion-pass-caches
          ;; Even plain ASCII input can match accented candidates through
          ;; Nucleo's normalization.  Flex alone can miss those alternatives.
          (let* ((module-p (nucleo-completion--module-ready-p))
                 (expanded-regexp-p (nucleo-completion--expanded-regexp-p pattern))
                 (flex-result
                  (unless (or module-p expanded-regexp-p
                              (cdr (nucleo-completion--terms pattern)))
                    ;; Regexp-based Flex can exceed Emacs's regexp size
                    ;; limit on long terms.  Fall back to linear matching.
                    (condition-case nil
                        (completion-flex-try-completion string table pred point)
                      (invalid-regexp nil)))))
            (if flex-result
                (progn
                  (nucleo-completion--clear-completion-state prefix t)
                  (nucleo-completion--refine-try-result
                   flex-result string point table pred))
              (nucleo-completion--try-completion-with-filter
               string table pred field-state module-p expanded-regexp-p)))))))))

(defun nucleo-completion--interrupted-candidates (prefix pattern table pred)
  "Return ranked candidates reusable for PREFIX, PATTERN, TABLE and PRED.
An unchanged query already has the complete result.  Copy its list
so attaching the base size cannot modify the saved snapshot."
  (when (and (equal prefix nucleo-completion--current-prefix)
             (not (string-empty-p pattern))
             (not (nucleo-completion--flex-nospace-p pattern))
             (nucleo-completion--completion-context-matches-p
              nucleo-completion--current-context table pred completion-regexp-list)
             (nucleo-completion--current-pattern-refinement-p pattern))
    (if (string= pattern nucleo-completion--current-pattern)
        (copy-sequence nucleo-completion--current-result)
      (let ((case-fold-search completion-ignore-case)
            (terms (nucleo-completion--terms pattern)))
        (cl-loop for candidate in nucleo-completion--current-result
                 when (cl-loop for term in terms
                               always (nucleo-completion--subsequence-p
                                       term candidate))
                 collect candidate)))))

(defun nucleo-completion--try-completion-interrupted-result
    (string table pred point)
  "Try completing STRING in TABLE with PRED at POINT after interruption."
  ;; A live first candidate cannot establish uniqueness or a shared prefix.
  (when-let* (((consp nucleo-completion--current-result))
              (context nucleo-completion--current-context)
              (snapshot (nucleo-completion--context-insertion-snapshot context))
              ;; Adding `completion--unquoted' can change the matched text.
              ((equal-including-properties snapshot table)))
    (pcase-let ((`(,point ,prefix ,_before ,_field-suffix ,suffix ,pattern)
                 (nucleo-completion--field-state string table pred point)))
      (nucleo-completion--with-completion-pass-caches
       (when-let* ((candidates (nucleo-completion--interrupted-candidates
                                prefix pattern table pred)))
         (nucleo-completion--refine-try-result
          (nucleo-completion--try-result
           string point prefix pattern suffix candidates)
          string point table pred))))))

(defun nucleo-completion--all-completions-interrupted-result
    (string table pred point)
  "List completions of STRING in TABLE with PRED at POINT after interruption."
  (when (consp nucleo-completion--current-result)
    (pcase-let ((`(,_point ,prefix ,_before ,_field-suffix ,_suffix ,pattern)
                 (nucleo-completion--field-state string table pred point)))
      (nucleo-completion--with-completion-pass-caches
       (when-let* ((candidates (nucleo-completion--interrupted-candidates
                                prefix pattern table pred)))
         (let ((lazy-hilit-p (bound-and-true-p completion-lazy-hilit))
               (top-info (and (string= pattern nucleo-completion--current-pattern)
                              nucleo-completion--current-top-info)))
           ;; Unchanged queries skip filtering, so prime the callback's
           ;; expansion cache before the frontend starts drawing rows.
           (when (and lazy-hilit-p (nucleo-completion--regexp-expanders))
             (mapc #'nucleo-completion--regexp-function-regexps
                   (nucleo-completion--terms pattern)))
           (nucleo-completion--highlight-completions
            pattern candidates top-info nil (nucleo-completion--highlight-limit)
            lazy-hilit-p t))
         (nucleo-completion--with-base-size
          prefix candidates nucleo-completion--current-base-size))))))

;;;###autoload
(defun nucleo-completion-try-completion (string table pred point)
  "Try completing STRING in TABLE with the Nucleo completion style.
PRED and POINT follow `completion-try-completion' semantics."
  (let ((result
         (nucleo-completion--while-no-input-tagged
           (catch 'nucleo-completion-interrupted
             (nucleo-completion--try-completion-1 string table pred point)))))
    (cond
     ((eq result t)
      (nucleo-completion--try-completion-interrupted-result
       string table pred point))
     ((not (consp result)) nil)
     ((eq (car result) nucleo-completion--interrupted-sentinel)
      (nucleo-completion--try-completion-interrupted-result
       string table pred point))
     (t
      (car result)))))

(defun nucleo-completion--all-completions-empty-pattern (prefix table pred)
  "Return completion results when the completion field is empty.
PREFIX, TABLE, and PRED describe the active completion field."
  (nucleo-completion--reset-completion-state)
  (pcase-let ((`(,all . ,base-size)
               (nucleo-completion--split-base-size
                (all-completions prefix table pred))))
    ;; Splitting copies dotted lists.  A proper list may still belong to
    ;; the table when a prefix requires us to append a base-size marker.
    (when (and (null base-size) (not (string-empty-p prefix)))
      (setq all (copy-sequence all)))
    (nucleo-completion--with-base-size prefix all base-size)))

(defun nucleo-completion--all-completions-filtered
    (prefix pattern table pred)
  "Return filtered completion results for non-empty PATTERN.
PREFIX, TABLE, and PRED describe the active completion field."
  (let* ((module-p (nucleo-completion--module-ready-p))
         (expanded-regexp-p
          (nucleo-completion--expanded-regexp-p pattern))
         (highlight-limit (nucleo-completion--highlight-limit))
         (lazy-hilit-p (bound-and-true-p completion-lazy-hilit))
         (need-full-scores
          (and lazy-hilit-p nucleo-completion-highlight-score-bands))
         (context (nucleo-completion--completion-context
                   table pred completion-regexp-list))
         (initial-data (nucleo-completion--initial-completion-data
                        prefix table pred)))
    (pcase-let ((`(,all . ,base-size) initial-data))
      (unless (equal prefix nucleo-completion--current-prefix)
        (nucleo-completion--clear-completion-state prefix nil))
      (pcase-let* ((`(,all ,_bundle ,top-info ,full-scores)
                    (nucleo-completion--filter-completions
                     prefix pattern all module-p expanded-regexp-p
                     highlight-limit need-full-scores))
                   (max-score (nucleo-completion--max-score
                               top-info full-scores)))
        (if all
            (progn
              (nucleo-completion--record-current-result
               prefix pattern all context base-size top-info)
              (nucleo-completion--highlight-completions
               pattern all top-info max-score highlight-limit lazy-hilit-p))
          (nucleo-completion--reset-completion-state))
        ;; Consult previews one line eagerly in the source buffer.  Even a
        ;; miss clears the global callback Icomplete needs for its cached list.
        (when-let* (((not lazy-hilit-p))
                    ((null (cdr all)))
                    (window (active-minibuffer-window))
                    (saved (buffer-local-value 'nucleo-completion--lazy-highlight
                                               (window-buffer window)))
                    ((equal pattern (car saved))))
          (setq completion-lazy-hilit-fn (cdr saved)))
        (nucleo-completion--with-base-size prefix all base-size)))))

(defun nucleo-completion--all-completions-1 (string table &optional pred point)
  "Get Nucleo completions of STRING in TABLE.
See `completion-all-completions' for the semantics of PRED and POINT."
  (let ((nucleo-completion--exact-word-regexp-cache nil))
    (pcase-let ((`(,_point ,prefix ,_before ,_field-suffix ,_suffix ,pattern)
                 (nucleo-completion--field-state string table pred point)))
      (cond
       ((nucleo-completion--flex-nospace-p pattern)
        (nucleo-completion--reset-completion-state))
       ((string= pattern "")
        (nucleo-completion--all-completions-empty-pattern prefix table pred))
       (t
        (nucleo-completion--with-completion-pass-caches
          (nucleo-completion--all-completions-filtered
           prefix pattern table pred)))))))

;;;###autoload
(defun nucleo-completion-all-completions (string table &optional pred point)
  "Get Nucleo completions of STRING in TABLE.
PRED and POINT follow `completion-all-completions' semantics.
Wrap filtering with `while-no-input' so interactive typing can
interrupt expensive scoring."
  (let ((result
         (nucleo-completion--while-no-input-tagged
           (catch 'nucleo-completion-interrupted
             (nucleo-completion--all-completions-1
              string table pred point)))))
    (cond
     ((eq result t)
      (nucleo-completion--all-completions-interrupted-result
       string table pred point))
     ((not (consp result)) nil)
     ((eq (car result) nucleo-completion--interrupted-sentinel)
      (nucleo-completion--all-completions-interrupted-result
       string table pred point))
     (t
      (car result)))))

;;;###autoload
(defun nucleo-completion-adjust-metadata (metadata)
  "Adjust completion METADATA for Nucleo sorting."
  (if nucleo-completion--filtering-p
      `(metadata (display-sort-function . identity)
                 (cycle-sort-function . identity)
                 . ,(cdr metadata))
    metadata))

;;;###autoload
(progn
  (add-to-list 'completion-styles-alist
               '(nucleo nucleo-completion-try-completion
                        nucleo-completion-all-completions
                        "Fuzzy completion backed by nucleo-matcher."))
  (put 'nucleo 'completion--adjust-metadata
       #'nucleo-completion-adjust-metadata))

(defun nucleo-completion-unload-function ()
  "Remove Nucleo's completion and Isearch registrations before unloading."
  (when (and (default-boundp 'completion-lazy-hilit-fn)
             (gethash (default-value 'completion-lazy-hilit-fn)
                      nucleo-completion--highlight-callbacks))
    (setq-default completion-lazy-hilit-fn nil))
  (dolist (feature '(nucleo-completion-isearch nucleo-completion-install))
    (when (featurep feature)
      (unload-feature feature)))
  (setq completion-styles-alist
        (cl-remove-if
         (lambda (style)
           (and (eq (car style) 'nucleo)
                (eq (nth 1 style) #'nucleo-completion-try-completion)
                (eq (nth 2 style) #'nucleo-completion-all-completions)))
         completion-styles-alist))
  (when (eq (get 'nucleo 'completion--adjust-metadata)
            #'nucleo-completion-adjust-metadata)
    (put 'nucleo 'completion--adjust-metadata nil))
  nil)

;; The installer requires this feature even when the load-time prompt calls it.
(provide 'nucleo-completion)
(nucleo-completion--maybe-prompt-module-install)
;;; nucleo-completion.el ends here
