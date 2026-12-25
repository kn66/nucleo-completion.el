;;; nucleo-completion-core.el --- Shared Nucleo completion primitives  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Shared term parsing, the completion pass cache and string checks.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nucleo-completion-loader)

(declare-function completion-pcm--filename-try-filter "minibuffer" (all))

(defun nucleo-completion--insertion-candidates (candidates)
  "Apply Emacs file insertion rules to CANDIDATES, preserving properties.
Keep the full ranking for display.  Insertion and automatic confirmation
must agree on which rows survive ignored extensions, including the case
where Emacs keeps all rows because every file would be ignored."
  (if (and minibuffer-completing-file-name
           (fboundp 'completion-pcm--filename-try-filter))
      (completion-pcm--filename-try-filter candidates)
    candidates))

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

(defvar nucleo-completion--pass-cache nil
  "Search data shared by filtering and highlighting one completion result.")

(defun nucleo-completion--cached (key producer)
  "Compute KEY with PRODUCER once per completion pass, including nil results.
Use a symbol or a cons tagged with the kind of search data."
  (if-let* ((cache nucleo-completion--pass-cache))
      (let ((value (gethash key cache :missing)))
        (if (eq value :missing)
            (puthash key (funcall producer) cache)
          value))
    (funcall producer)))

(defun nucleo-completion--unicode-scalar-p (character)
  "Return non-nil if CHARACTER can be encoded as UTF-8.
Emacs strings may contain surrogates as well as characters above Unicode."
  (and (<= character nucleo-completion--max-unicode-codepoint)
       (not (<= #xd800 character #xdfff))))

(defun nucleo-completion--unicode-string-p (string)
  "Return non-nil when every character in STRING is a Unicode scalar value."
  (cl-loop for character across string
           always (nucleo-completion--unicode-scalar-p character)))

(defun nucleo-completion--make-pass-cache (pattern)
  "Keep PATTERN encoding constraints in effect through lazy highlighting.
Raw filename bytes cannot cross the module boundary.  Removing them
from the query would make distinct filenames match."
  (let ((cache (make-hash-table :test #'equal)))
    (unless (nucleo-completion--unicode-string-p pattern)
      (puthash 'non-unicode-pattern t cache))
    cache))

(defun nucleo-completion--native-matcher-p ()
  "Return non-nil when the current search can use the Rust matcher."
  (and (not (and nucleo-completion--pass-cache
                 (gethash 'non-unicode-pattern nucleo-completion--pass-cache)))
       (nucleo-completion--module-ready-p)))

(defvar completion-flex-nospace)

(defun nucleo-completion--terms (pattern)
  "Split PATTERN into non-empty terms using the active matcher's syntax."
  (nucleo-completion--cached
   (cons 'terms pattern)
   (lambda ()
     (save-match-data
       (if (nucleo-completion--native-matcher-p)
           ;; Nucleo splits only on unescaped ASCII spaces.  Keep the
           ;; escapes intact for the module's pattern parser.
           (let ((start 0) terms)
             (while (string-match "\\(?:\\\\ \\|[^ ]\\)+" pattern start)
               (push (match-string 0 pattern) terms)
               (setq start (match-end 0)))
             (nreverse terms))
         (with-syntax-table (standard-syntax-table)
           (split-string pattern "[[:space:]]+" t)))))))

(defun nucleo-completion--contains-whitespace-p (pattern)
  "Recognize the same whitespace as fallback term splitting in PATTERN.
Major modes can treat newlines as comment terminators, hiding
them from the [[:space:]] character class."
  (with-syntax-table (standard-syntax-table)
    (string-match-p "[[:space:]]" pattern)))

(defun nucleo-completion--flex-nospace-p (pattern)
  "Return non-nil when built-in flex settings reject PATTERN."
  (and (bound-and-true-p completion-flex-nospace)
       (nucleo-completion--contains-whitespace-p pattern)))

(defun nucleo-completion--pattern-constraint-p (term)
  "Return non-nil if TERM needs Nucleo's operator or escape handling."
  (string-match-p (rx (or (seq bos (any "!^'"))
                          (seq "$" eos)
                          (any "\\\t")))
                  term))

(provide 'nucleo-completion-core)
;;; nucleo-completion-core.el ends here
