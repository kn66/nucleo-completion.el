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

(cl-defstruct (nucleo-completion--result
               (:constructor nucleo-completion--make-result))
  "Ranked candidates before highlighting and attaching the base size."
  prefix pattern candidates context base-size top-info)

(defvar-local nucleo-completion--saved-result nil
  "Last completed result available for interrupted completion in this buffer.")

(cl-defstruct (nucleo-completion--context
               (:constructor nucleo-completion--make-context))
  "Source and filtering settings for an interrupt-reusable result."
  table predicate settings insertion-snapshot)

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

(defun nucleo-completion--filter-settings (regexp-list)
  "Snapshot REGEXP-LIST and settings affecting matches or their order.
Compare these values together.  Only the source and predicate need
identity checks, and only insertion needs a copy of the table."
  (list (if (listp regexp-list)
            (mapcar #'copy-sequence regexp-list)
          regexp-list)
        completion-ignore-case
        (nucleo-completion--native-matcher-p)
        (copy-sequence nucleo-completion-languages)
        ;; Includes a fresh copy of the configured regexp functions.
        (nucleo-completion--regexp-expanders)
        (nucleo-completion--migemo-dictionaries)
        (nucleo-completion--regexp-minimum-term-length)
        nucleo-completion-sort-ties-by-history
        nucleo-completion-sort-ties-by-length
        nucleo-completion-sort-ties-alphabetically
        nucleo-completion-regexp-only-match-priority))

(defun nucleo-completion--completion-context (table pred regexp-list)
  "Save TABLE, PRED and filtering settings including REGEXP-LIST."
  (nucleo-completion--make-context
   :table table :predicate pred
   ;; Predicates and custom expanders can admit new matches without a table edit.
   :insertion-snapshot (unless (or pred nucleo-completion-regexp-functions)
                         (nucleo-completion--insertion-snapshot table))
   :settings (nucleo-completion--filter-settings regexp-list)))

(defun nucleo-completion--completion-context-matches-p
    (context table pred regexp-list)
  "Return non-nil when CONTEXT can be reused for TABLE, PRED, and REGEXP-LIST.
The completion table and predicate are compared by identity.  A
matching prefix is not enough: interrupt reuse must not leak
candidates from a different completion source."
  (and (nucleo-completion--context-p context)
       (eq (nucleo-completion--context-table context) table)
       (eq (nucleo-completion--context-predicate context) pred)
       (equal (nucleo-completion--context-settings context)
              (nucleo-completion--filter-settings regexp-list))))

(defun nucleo-completion--record-current-result
    (prefix needle all context &optional base-size top-info)
  "Record ALL as the current completion result for PREFIX and NEEDLE.
CONTEXT describes the completion source that produced ALL.
BASE-SIZE is the completion table's base-size marker before
PREFIX is applied.  TOP-INFO preserves native match positions for
an unchanged query."
  (setq nucleo-completion--saved-result
        (nucleo-completion--make-result
         :prefix prefix :pattern needle :candidates (copy-sequence all)
         :context context :base-size base-size :top-info top-info)
        nucleo-completion--filtering-p (not (string-empty-p needle))))

(defun nucleo-completion--reset-completion-state (&optional filtering-p)
  "Discard the saved result and lazy highlights.
Keep FILTERING-P active when Flex succeeded without ranking candidates."
  (setq nucleo-completion--saved-result nil
        nucleo-completion--filtering-p filtering-p)
  (nucleo-completion--clear-lazy-highlight))

(defun nucleo-completion--invalidate-changed-prefix (prefix)
  "Discard a result from a different PREFIX before filtering can be interrupted."
  (when (and nucleo-completion--saved-result
             (not (equal prefix (nucleo-completion--result-prefix
                                 nucleo-completion--saved-result))))
    (nucleo-completion--reset-completion-state)))

(defun nucleo-completion--insertion-snapshot-matches-p (result table)
  "Return non-nil if TABLE still matches the input saved in RESULT.
A live first candidate cannot establish uniqueness or a shared prefix.
Even adding `completion--unquoted' can change the matched text."
  (when-let* ((context (nucleo-completion--result-context result))
              (snapshot (nucleo-completion--context-insertion-snapshot context)))
    (equal-including-properties snapshot table)))

(defun nucleo-completion--safe-extension-p (previous pattern candidates)
  "Return non-nil if extending PREVIOUS to PATTERN can reuse CANDIDATES.
The Lisp subsequence filter cannot reproduce Nucleo's pattern operators
or Unicode normalization, and expanders can add matches as we type."
  (and (not (nucleo-completion--regexp-expanders))
       (string-prefix-p previous pattern completion-ignore-case)
       (let ((case-fold-search nil))
         (and (string-match-p "\\`[a-zA-Z0-9 ./_-]+\\'" pattern)
              (cl-every (lambda (candidate)
                          (not (string-match-p "[^[:ascii:]]" candidate)))
                        candidates)))))

(defun nucleo-completion--interrupted-candidates (result prefix pattern table pred)
  "Return candidates in RESULT reusable for PREFIX, PATTERN, TABLE and PRED."
  (when (and (equal prefix (nucleo-completion--result-prefix result))
             (not (string-empty-p pattern))
             (not (nucleo-completion--flex-nospace-p pattern))
             (nucleo-completion--completion-context-matches-p
              (nucleo-completion--result-context result)
              table pred completion-regexp-list))
    (let ((previous (nucleo-completion--result-pattern result))
          (candidates (nucleo-completion--result-candidates result)))
      (cond
       ;; Attaching the base size must leave the saved list intact.
       ((string= pattern previous) (copy-sequence candidates))
       ((nucleo-completion--safe-extension-p previous pattern candidates)
        (let ((case-fold-search completion-ignore-case)
              (terms (nucleo-completion--terms pattern)))
          (cl-loop for candidate in candidates
                   when (cl-loop for term in terms
                                 always (nucleo-completion--subsequence-p
                                         term candidate))
                   collect candidate)))))))

(provide 'nucleo-completion-state)
;;; nucleo-completion-state.el ends here
