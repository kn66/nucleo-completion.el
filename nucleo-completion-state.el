;;; nucleo-completion-state.el --- Cache and reuse Nucleo results  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Filtering caches last for one completion pass.  Each buffer keeps its
;; latest ranked result for reuse when the next request is interrupted.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nucleo-completion-core)
(require 'nucleo-completion-language)
(require 'nucleo-completion-match)
(require 'nucleo-completion-ranking)
(require 'nucleo-completion-highlight)

(defvar completion-regexp-list)

(defvar-local nucleo-completion--filtering-p nil
  "Non-nil while Nucleo is actively filtering completion candidates.")

(defvar-local nucleo-completion--current-result nil
  "Most recent unbased completion result produced during filtering.")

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

(cl-defstruct (nucleo-completion--context
               (:constructor nucleo-completion--make-context))
  "Source and filtering settings for an interrupt-reusable result."
  table predicate regexp-list ignore-case regexp-functions languages expanders
  minimum-term-length sort-history sort-length sort-alphabetically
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
   :minimum-term-length (nucleo-completion--regexp-minimum-term-length)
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
        nucleo-completion--current-result nil)
  (nucleo-completion--clear-lazy-highlight))

(defun nucleo-completion--reset-completion-state ()
  "Clear state from a Nucleo completion attempt with no result."
  (nucleo-completion--clear-completion-state "" nil))

(defun nucleo-completion--insertion-snapshot-matches-p (table)
  "Return non-nil if TABLE still matches the saved input for insertion.
A live first candidate cannot establish uniqueness or a shared prefix.
Even adding `completion--unquoted' can change the matched text."
  (when-let* (((consp nucleo-completion--current-result))
              (context nucleo-completion--current-context)
              (snapshot (nucleo-completion--context-insertion-snapshot context)))
    (equal-including-properties snapshot table)))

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

(provide 'nucleo-completion-state)
;;; nucleo-completion-state.el ends here
