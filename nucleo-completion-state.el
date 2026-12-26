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
(defvar nucleo-completion-query-history-mode)
(declare-function nucleo-completion--make-query-key "nucleo-completion-query-history"
                  (prefix pattern table pred))
(declare-function nucleo-completion--learned-choices "nucleo-completion-query-history" (key))
(declare-function nucleo-completion--promote-choices "nucleo-completion-query-history"
                  (choices matches pattern))

(defvar-local nucleo-completion--filtering-p nil
  "Non-nil while Nucleo is actively filtering completion candidates.")

(cl-defstruct (nucleo-completion--result
               (:constructor nucleo-completion--make-result))
  "Ranked candidates before highlighting and attaching the base size."
  prefix pattern candidates context base-size top-info literal-insertion corfu-input)

(cl-defstruct (nucleo-completion--region-session
               (:constructor nucleo-completion--make-region-session))
  "Learning targets for one completion-in-region invocation.
LISTING is the ranking behind a selection.  INSERTION is the proposed
expanded text paired with the ranking that produced it, if available.
PENDING-CHECK pairs the reason (exact or expansion) with the
text a frontend may immediately recheck without offering a selection.
CORFU-CHOICE pairs the selected text with the listing it came from.
It survives the continuation probe that follows insertion by TAB."
  buffer table listing insertion pending-check corfu-choice)

(defvar-local nucleo-completion--saved-result nil
  "Last completed result available for interrupted completion in this buffer.")

(defvar-local nucleo-completion--current-query-key nil
  "Learning key of the current request, including interrupted requests.
The saved ranking can belong to a different category even when its
candidates and their order are still reusable.")

(cl-defstruct (nucleo-completion--context
               (:constructor nucleo-completion--make-context))
  "Source and filtering settings for an interrupt-reusable result."
  table predicate settings insertion-snapshot query-key choices)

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

(defun nucleo-completion--query-history-active-p ()
  "Return non-nil when state can consult the learning module.
Query history depends on state and can be unloaded independently,
leaving both the mode variable and lookup functions undefined."
  (and (bound-and-true-p nucleo-completion-query-history-mode)
       (featurep 'nucleo-completion-query-history)))

(defun nucleo-completion--filter-settings (regexp-list native-p)
  "Snapshot REGEXP-LIST, NATIVE-P and settings affecting matches or order.
Compare these values together.  Only the source and predicate need
identity checks, and only insertion needs a copy of the table."
  (list (if (listp regexp-list)
            (mapcar #'copy-sequence regexp-list)
          regexp-list)
        completion-ignore-case
        native-p
        (copy-sequence nucleo-completion-languages)
        ;; Includes a fresh copy of the configured regexp functions.
        (nucleo-completion--regexp-expanders)
        (nucleo-completion--migemo-dictionaries)
        (nucleo-completion--regexp-minimum-term-length)
        nucleo-completion-sort-ties-by-history
        (nucleo-completion--query-history-active-p)
        nucleo-completion-sort-ties-by-length
        nucleo-completion-sort-ties-alphabetically
        nucleo-completion-regexp-only-match-priority))

(defun nucleo-completion--completion-context (table pred regexp-list &optional query-key)
  "Save TABLE, PRED, REGEXP-LIST and the preferences for QUERY-KEY."
  (let ((native-p (nucleo-completion--native-matcher-p)))
    (nucleo-completion--make-context
     :table table :predicate pred
     :query-key query-key
     :choices (and query-key (nucleo-completion--query-history-active-p)
                   (nucleo-completion--learned-choices query-key))
     ;; Even with unchanged candidates and settings, external regexps
     ;; can depend on the buffer's mutable syntax table.  Lisp and mixed
     ;; language matching can also depend on its case table.
     :insertion-snapshot
     (unless (or pred regexp-list nucleo-completion-regexp-functions
                 (and completion-ignore-case
                      (or (not native-p) nucleo-completion-languages)))
       (nucleo-completion--insertion-snapshot table))
     :settings (nucleo-completion--filter-settings regexp-list native-p))))

(defun nucleo-completion--completion-context-matches-p
    (context table pred regexp-list &optional settings)
  "Return non-nil when CONTEXT can be reused for TABLE, PRED, and REGEXP-LIST.
Use SETTINGS if this pass already captured the filter settings.
The completion table and predicate are compared by identity.  A
matching prefix is not enough: interrupt reuse must not leak
candidates from a different completion source."
  (and (nucleo-completion--context-p context)
       (eq (nucleo-completion--context-table context) table)
       (eq (nucleo-completion--context-predicate context) pred)
       (let ((key (nucleo-completion--context-query-key context)))
         (or (null key)
             (and (nucleo-completion--query-history-active-p)
                  (equal (nucleo-completion--context-choices context)
                         (nucleo-completion--learned-choices key)))))
       (equal (nucleo-completion--context-settings context)
              (or settings
                  (nucleo-completion--filter-settings
                   regexp-list (nucleo-completion--native-matcher-p))))))

(defun nucleo-completion--copy-ranked-candidates (candidates context)
  "Isolate CANDIDATES saved for insertion from the table and displayed rows.
A caller can replace a string with an equal copy and mutate the original
without changing the table snapshot.  Only copy strings for the bounded
tables in CONTEXT that support interrupted insertion."
  (if (nucleo-completion--context-insertion-snapshot context)
      (mapcar #'copy-sequence candidates)
    (copy-sequence candidates)))

(defun nucleo-completion--record-current-result
    (prefix needle all context &optional base-size top-info literal-insertion)
  "Record ALL as the current completion result for PREFIX and NEEDLE.
CONTEXT describes the completion source that produced ALL.
BASE-SIZE is the completion table's base-size marker before
PREFIX is applied.  TOP-INFO preserves native match positions for
an unchanged query.  LITERAL-INSERTION is a (COMMAND . NAME) pair
when repeating COMMAND should keep NAME literal despite operators."
  (setq nucleo-completion--saved-result
        (nucleo-completion--make-result
         :prefix prefix :pattern needle
         :candidates (nucleo-completion--copy-ranked-candidates all context)
         :context context :base-size base-size :top-info top-info
         :literal-insertion literal-insertion)
        nucleo-completion--current-query-key (nucleo-completion--context-query-key context)
        nucleo-completion--filtering-p (not (string-empty-p needle))))

(defun nucleo-completion--reset-completion-state (&optional filtering-p)
  "Discard the saved result and lazy highlights.
Keep FILTERING-P active when Flex succeeded without ranking candidates."
  (setq nucleo-completion--saved-result nil
        nucleo-completion--current-query-key nil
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

(defun nucleo-completion--literal-insertion-p (insertion pattern)
  "Whether PATTERN still denotes the literal name in INSERTION.
Icomplete previews the result with `non-essential' in `post-command-hook',
before Emacs updates `last-command'.  A later TAB sees the command that
actually preceded it, which distinguishes a repeat from retyped input."
  (and insertion
       (equal pattern (cdr insertion))
       (eq (car insertion) (if non-essential this-command last-command))))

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
  (setq nucleo-completion--current-query-key nil)
  (when (and (equal prefix (nucleo-completion--result-prefix result))
             (not (string-empty-p pattern))
             (not (nucleo-completion--flex-nospace-p pattern))
             (nucleo-completion--completion-context-matches-p
              (nucleo-completion--result-context result)
              table pred completion-regexp-list))
    ;; Ask for metadata only after checking the source.  Display needs
    ;; the same preferences, while learning requires the full key to match.
    (let* ((context (nucleo-completion--result-context result))
           (previous (nucleo-completion--result-pattern result))
           (candidates (nucleo-completion--result-candidates result))
           (key (and (nucleo-completion--query-history-active-p)
                     (nucleo-completion--make-query-key prefix pattern table pred))))
      (cond
       ((not (equal (nucleo-completion--context-choices context)
                    (and key (nucleo-completion--learned-choices key))))
        nil)
       ((string= pattern previous)
        (setq nucleo-completion--current-query-key key)
        (let ((inserted (nucleo-completion--result-literal-insertion result)))
          ;; Once the inserted name was ranked literally, its saved rows
          ;; cannot answer an operator query with the same spelling.
          (when (or (not (equal previous (cdr inserted)))
                    (nucleo-completion--literal-insertion-p inserted pattern))
            (nucleo-completion--copy-ranked-candidates candidates context))))
       (t
        ;; Native ASCII matching ignores buffer-specific case pairs.
        ;; Use the same folding for the prefix check and the new terms.
        (with-case-table (if (and completion-ignore-case
                                  (nucleo-completion--native-matcher-p))
                             ascii-case-table
                           (current-case-table))
          (when (nucleo-completion--safe-extension-p previous pattern candidates)
            (let ((case-fold-search completion-ignore-case)
                  (terms (nucleo-completion--terms pattern)))
              (cl-loop for candidate in candidates
                       when (cl-loop for term in terms
                                     always (nucleo-completion--subsequence-p
                                             term candidate))
                       collect (if (nucleo-completion--context-insertion-snapshot context)
                                   (copy-sequence candidate)
                                 candidate)
                       into matches
                       ;; A longer input can make a different row exact or
                       ;; filter out previously promoted candidates.
                       finally return
                       (if key
                           (nucleo-completion--promote-choices
                            (nucleo-completion--context-choices context) matches pattern)
                         matches))))))))))

(provide 'nucleo-completion-state)
;;; nucleo-completion-state.el ends here
