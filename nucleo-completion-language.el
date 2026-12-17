;;; nucleo-completion-language.el --- Language expansion for Nucleo  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Expand completion terms with custom regexps and native language matchers.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nucleo-completion-loader)
(require 'nucleo-completion-core)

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

(defvar nucleo-completion--regexp-function-error-warnings nil
  "Regexp expander functions already reported for signaling errors.")

(defvar nucleo-completion--regexp-cache nil
  "Cache for regexp expander results during one completion pass.")

(defvar nucleo-completion--migemo-dictionary-cache nil
  "File fingerprints and imported dictionaries from the last Migemo lookup.")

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
                                 (file-attribute-collect
                                  attributes 'modification-time 'status-change-time
                                  'size 'inode-number)))))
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

(defun nucleo-completion--regexp-minimum-term-length ()
  "Return a sanitized minimum term length for regexp expanders."
  (or (nucleo-completion--nonnegative-integer-or-nil
       nucleo-completion-regexp-minimum-term-length)
      2))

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
           ;; Expanding an operator as text can admit a literal "^foo"
           ;; even when Nucleo requires "foo" at the start of the candidate.
           ((and (nucleo-completion--pattern-constraint-p term)
                 (nucleo-completion--module-ready-p))
            nil)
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

(defun nucleo-completion--expanded-regexp-p (needle)
  "Return non-nil if NEEDLE has extra matchers from configured functions."
  (and (nucleo-completion--regexp-expanders)
       (cl-some #'nucleo-completion--regexp-function-regexps
                (nucleo-completion--terms needle))))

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

(provide 'nucleo-completion-language)
;;; nucleo-completion-language.el ends here
