;;; nucleo-completion-core.el --- Shared Nucleo completion primitives  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Shared term parsing, per-pass caches and string checks.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nucleo-completion-loader)

(defconst nucleo-completion--max-unicode-codepoint #x10FFFF
  "Highest character that the Rust module can encode as UTF-8.
Frontends like Consult append \"tofu\" disambiguation characters
beyond Unicode (codepoints at #x200000 and above), which fail the
module's `copy_string_contents' UTF-8 encoder.  Such characters
must be stripped before crossing the FFI boundary.")

(defun nucleo-completion--module-unicode-error-p (err)
  "Return non-nil when ERR is the module string encoder rejecting input."
  (and (eq (car-safe err) 'wrong-type-argument)
       (eq (cadr err) 'unicode-string-p)))

(defun nucleo-completion--nonnegative-integer-or-nil (value)
  "Return VALUE when it is a nonnegative integer, otherwise nil."
  (when (natnump value)
    value))

(defun nucleo-completion--string-properties-p (string)
  "Return non-nil when STRING has text properties."
  (or (text-properties-at 0 string)
      (next-property-change 0 string)))

(defvar nucleo-completion--terms-cache nil
  "Cache for split search terms during one completion pass.")

(defvar nucleo-completion--subsequence-regexp-cache nil
  "Cache for fuzzy subsequence regexps during one completion pass.")

(defun nucleo-completion--cached (cache key producer)
  "Return CACHE value for KEY, computing it with PRODUCER when absent.
When CACHE is not a hash table, call PRODUCER without caching."
  (if (hash-table-p cache)
      (let ((cached (gethash key cache :missing)))
        (if (not (eq cached :missing))
            cached
          (puthash key (funcall producer) cache)))
    (funcall producer)))

(defvar completion-flex-nospace)

(defun nucleo-completion--terms (pattern)
  "Split PATTERN into non-empty terms using the active matcher's syntax."
  (nucleo-completion--cached
   nucleo-completion--terms-cache
   pattern
   (lambda ()
     (save-match-data
       (if (nucleo-completion--module-ready-p)
           ;; Nucleo splits only on unescaped ASCII spaces.  Keep the
           ;; escapes intact for the module's pattern parser.
           (let ((start 0) terms)
             (while (string-match "\\(?:\\\\ \\|[^ ]\\)+" pattern start)
               (push (match-string 0 pattern) terms)
               (setq start (match-end 0)))
             (nreverse terms))
         (split-string pattern "[[:space:]]+" t))))))

(defun nucleo-completion--flex-nospace-p (pattern)
  "Return non-nil when built-in flex settings reject PATTERN."
  (and (bound-and-true-p completion-flex-nospace)
       (string-match-p "[[:space:]]" pattern)))

(defun nucleo-completion--pattern-constraint-p (term)
  "Return non-nil if TERM needs Nucleo's operator or escape handling."
  (string-match-p (rx (or (seq bos (any "!^'"))
                          (seq "$" eos)
                          (any "\\\t")))
                  term))

(provide 'nucleo-completion-core)
;;; nucleo-completion-core.el ends here
