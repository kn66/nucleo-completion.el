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
(declare-function nucleo-completion-install-module "nucleo-completion-install"
                  (&optional force no-confirm))

(defvar completion-lazy-hilit)
(defvar completion-regexp-list)

(defgroup nucleo-completion nil
  "Nucleo-backed fuzzy completion style."
  :group 'minibuffer)

(require 'nucleo-completion-loader)
(require 'nucleo-completion-core)
(require 'nucleo-completion-language)
(require 'nucleo-completion-match)
(require 'nucleo-completion-ranking)
(require 'nucleo-completion-native)
(require 'nucleo-completion-filter)
(require 'nucleo-completion-highlight)
(require 'nucleo-completion-state)

(defmacro nucleo-completion--while-no-input-tagged (&rest body)
  "Run BODY under `while-no-input' and wrap completed values.
`while-no-input' returns t when input arrives, but
`try-completion' also uses t for an exact match.  Wrapping
completed BODY values lets callers distinguish those cases."
  (declare (indent 0) (debug (body)))
  `(while-no-input
     (list (progn ,@body))))

(nucleo-completion--load-module)

;; Local checkouts can load the style without generated package autoloads.
(autoload 'nucleo-completion-install-module "nucleo-completion-install" nil t)
(autoload 'nucleo-completion-ensure-module "nucleo-completion-install" nil t)
(autoload 'nucleo-completion-isearch-mode "nucleo-completion-isearch" nil t)

(defun nucleo-completion--initial-completion-data (prefix table pred)
  "Return (CANDIDATES . BASE-SIZE) for PREFIX in TABLE with PRED.
Keep the caller's `completion-regexp-list'.  Generating a
fuzzy regexp here would let Emacs backtrack before the linear scan."
  (let (data unquoted)
    ;; Check the common string table in one pass.  Even after finding
    ;; quoted text we must check the rest for symbols and alist entries.
    (when (and (string-empty-p prefix) (not pred) (not completion-regexp-list)
               (stringp (car-safe table)))
      (let ((tail table))
        ;; Plain strings have no property list to copy.  Switch to the
        ;; specific lookup at the first decorated string, or immediately
        ;; when Emacs may supply properties absent from the string itself.
        (unless default-text-properties
          (while (and (stringp (car-safe tail))
                      (not (text-properties-at 0 (car tail))))
            (setq tail (cdr tail))))
        (while (stringp (car-safe tail))
          (when (get-text-property 0 'completion--unquoted (car tail))
            (setq unquoted t))
          (setq tail (cdr tail)))
        (unless tail (setq data (cons table nil)))))
    (unless data
      (setq data (nucleo-completion--split-base-size
                  (all-completions prefix table pred))
            unquoted (cl-some (lambda (s)
                                (get-text-property 0 'completion--unquoted s))
                              (car data))))
    ;; Like flex, score and return unquoted text without altering the table.
    (if unquoted
        (cons (mapcar (lambda (s)
                        (or (get-text-property 0 'completion--unquoted s) s))
                      (car data))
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
The result is (POINT PREFIX EXTERNAL-SUFFIX PATTERN).  PATTERN is
the entire field between PREFIX and EXTERNAL-SUFFIX.  The end
offset from `completion-boundaries' is relative to POINT."
  (let* ((point (or point (length string)))
         (beforepoint (substring string 0 point))
         (afterpoint (substring string point))
         (bounds (completion-boundaries beforepoint table pred afterpoint))
         (prefix (substring beforepoint 0 (car bounds)))
         (end (+ point (cdr bounds))))
    (list point prefix (substring string end)
          (substring string (car bounds) end))))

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
  (pcase-let* ((`(,point ,prefix ,suffix ,pattern) field-state)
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
    (pcase-let ((`(,point ,prefix ,_suffix ,pattern) field-state))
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

(defun nucleo-completion--try-completion-interrupted-result
    (string table pred point)
  "Try completing STRING in TABLE with PRED at POINT after interruption."
  (when (nucleo-completion--insertion-snapshot-matches-p table)
    (pcase-let ((`(,point ,prefix ,suffix ,pattern)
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
    (pcase-let ((`(,_point ,prefix ,_suffix ,pattern)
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
        (nucleo-completion--restore-minibuffer-highlight pattern all lazy-hilit-p)
        (nucleo-completion--with-base-size prefix all base-size)))))

(defun nucleo-completion--all-completions-1 (string table &optional pred point)
  "Get Nucleo completions of STRING in TABLE.
See `completion-all-completions' for the semantics of PRED and POINT."
  (let ((nucleo-completion--exact-word-regexp-cache nil))
    (pcase-let ((`(,_point ,prefix ,_suffix ,pattern)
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
  (dolist (feature '(nucleo-completion-isearch nucleo-completion-install))
    (when (featurep feature)
      (unload-feature feature)))
  ;; Unload dependents first.  Emacs still lists this file as a dependent
  ;; until this hook returns.
  (dolist (feature '(nucleo-completion-state
                     nucleo-completion-highlight
                     nucleo-completion-filter
                     nucleo-completion-native
                     nucleo-completion-ranking
                     nucleo-completion-match
                     nucleo-completion-language
                     nucleo-completion-core
                     nucleo-completion-loader))
    (unload-feature feature t))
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

(defvar nucleo-completion--module-install-prompted nil
  "Non-nil after an automatic module install prompt has been considered.")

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

;; The installer requires this feature even when the load-time prompt calls it.
(provide 'nucleo-completion)
(nucleo-completion--maybe-prompt-module-install)
;;; nucleo-completion.el ends here
