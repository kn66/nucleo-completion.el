;;; nucleo-completion-native.el --- Call the Nucleo Rust module  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Select a supported module entry point and restore original candidate strings.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nucleo-completion-loader)
(require 'nucleo-completion-core)
(require 'nucleo-completion-language)
(require 'nucleo-completion-match)
(require 'nucleo-completion-ranking)

(declare-function nucleo-completion-scan "ext:nucleo-completion-module"
                  (pattern candidates ignore-case sort-ties-by-length
                           sort-ties-alphabetically highlight-limit return-all-scores
                           history-ranks regexp-groups regexp-priority include-regexp-top-info))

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

(defconst nucleo-completion--interrupted-sentinel
  'nucleo-completion-interrupted
  "Marker used by the Rust module when scoring was interrupted.")

(defun nucleo-completion--scrub-non-unicode-string (string)
  "Return STRING with non-Unicode characters removed.
Returns STRING itself when no character needs to be removed so
the caller can detect untouched candidates with `eq'."
  (if (nucleo-completion--unicode-string-p string)
      string
    (cl-remove-if (lambda (character)
                    (> character nucleo-completion--max-unicode-codepoint))
                  string)))

(defun nucleo-completion--scrub-candidates (candidates)
  "Return CANDIDATES with non-Unicode markers removed for Rust.
Keep the original list when no restoration will be needed."
  (let ((clean (mapcar #'nucleo-completion--scrub-non-unicode-string candidates)))
    (if (cl-every #'eq clean candidates) candidates clean)))

(defun nucleo-completion--restore-bundle-candidates (bundle cleaned originals)
  "Restore ORIGINALS corresponding to CLEANED strings in BUNDLE.
Rust returns the exact input objects.  Looking up by text would
confuse equal strings when history changes their order."
  (let ((source (make-hash-table :test #'eq)))
    (cl-loop for clean in cleaned for original in originals
             unless (eq clean original) do (puthash clean original source))
    (cl-loop for cell on (nucleo-completion--bundle-candidates bundle)
             do (setcar cell (gethash (car cell) source (car cell))))
    (dolist (entry (nucleo-completion--bundle-top-info bundle))
      (when-let* ((original (gethash (car entry) source)))
        (setcar entry original)
        ;; Rust returns sorted, unique character positions.  Walk only
        ;; through the last match, skipping markers as the scrubber did.
        (let ((indices (nucleo-completion--top-info-indices entry))
              (clean-index 0))
          (cl-loop for character across original
                   for index from 0
                   while indices
                   when (<= character nucleo-completion--max-unicode-codepoint)
                   do (when (= clean-index (car indices))
                        (setcar indices index)
                        (setq indices (cdr indices)))
                   (cl-incf clean-index)))))))

(defconst nucleo-completion--cache-minimum-candidates 4096
  "Minimum table size worth copying for repeated native scans.")

(defconst nucleo-completion--cache-max-candidates 200000
  "Bound the number of retained objects even for very short strings.")

(defconst nucleo-completion--cache-max-bytes (* 8 1024 1024)
  "Limit on string bytes per snapshot, excluding object overhead.")

(defvar nucleo-completion--candidate-cache nil
  "Pair of a text snapshot and native cache, local to each minibuffer.
Outside minibuffers share one entry to avoid retaining a table per buffer.")

(defun nucleo-completion--release-candidate-cache ()
  "Release the minibuffer's snapshot for garbage collection."
  (setq nucleo-completion--candidate-cache nil))

(defun nucleo-completion--build-candidate-cache (values)
  "Freeze VALUES for scoring and later comparison, within the cache limits.
Rust fills the last slot of [STRINGS OUTPUT] during the scan."
  (when (and (<= 1 (length values) nucleo-completion--cache-max-candidates)
             (<= (cl-loop for value across values sum (string-bytes value))
                 nucleo-completion--cache-max-bytes))
    (vector (cl-map 'vector #'substring-no-properties values) nil)))

(defun nucleo-completion--native-candidates (candidates)
  "Pair frozen text with the current CANDIDATES for large native scans."
  (if (or (length< candidates nucleo-completion--cache-minimum-candidates)
          ;; Lisp wrappers and advice expect the public list argument.
          (not (module-function-p (symbol-function 'nucleo-completion-scan))))
      candidates
    (when (and (minibufferp)
               (not (local-variable-p 'nucleo-completion--candidate-cache)))
      (setq-local nucleo-completion--candidate-cache nil)
      (add-hook 'minibuffer-exit-hook
                #'nucleo-completion--release-candidate-cache nil t))
    (let ((values (vconcat candidates)))
      (if (equal values (car nucleo-completion--candidate-cache))
          (cons (cdr nucleo-completion--candidate-cache) values)
        (if-let* ((request (nucleo-completion--build-candidate-cache values)))
            (cons request values)
          candidates)))))

(defun nucleo-completion--module-results
    (needle candidates ignore-case highlight-limit
            &optional full-scores ranks groups extra-info)
  "Score CANDIDATES for NEEDLE with IGNORE-CASE and HIGHLIGHT-LIMIT.
FULL-SCORES and EXTRA-INFO select display data.  RANKS parallel the
original strings, even if removing frontend markers makes them equal.
Decline GROUPS if removing a marker could create a false regexp match."
  (cl-flet
      ((scan (input)
         (if (and groups (not (eq input candidates)))
             'nucleo-completion-unsupported-regexp
           (let* ((prepared (nucleo-completion--native-candidates input))
                  (request (car-safe prepared))
                  (bundle (nucleo-completion-scan
                           needle prepared ignore-case
                           nucleo-completion-sort-ties-by-length
                           nucleo-completion-sort-ties-alphabetically
                           highlight-limit full-scores ranks groups
                           nucleo-completion-regexp-only-match-priority extra-info)))
             (if (or (not (consp bundle)) (nucleo-completion--bundle-interrupted-p bundle))
                 bundle
               ;; Publish only after sorting and result assembly also succeeded.
               (when (and (vectorp request) (aref request 1))
                 (setq nucleo-completion--candidate-cache
                       (cons (aref request 0) (aref request 1))))
               (unless (eq input candidates)
                 (nucleo-completion--restore-bundle-candidates bundle input candidates))
               (when full-scores
                 (nucleo-completion--ensure-score-properties bundle (nth 3 bundle)))
               (take 3 bundle))))))
    (if nucleo-completion-scrub-non-unicode-candidates
        (scan (nucleo-completion--scrub-candidates candidates))
      (condition-case err
          (scan candidates)
        (wrong-type-argument
         (if (nucleo-completion--module-unicode-error-p err)
             (scan (nucleo-completion--scrub-candidates candidates))
           (signal (car err) (cdr err))))))))

(defun nucleo-completion--bundle-interrupted-p (bundle)
  "Return non-nil when BUNDLE indicates an interrupted module call."
  (eq (nucleo-completion--bundle-candidates bundle)
      nucleo-completion--interrupted-sentinel))

(defun nucleo-completion--module-completion-results
    (prefix needle all expansion highlight-limit full-scores &optional groups)
  "Search ALL for NEEDLE with history under PREFIX and optional native GROUPS.
EXPANSION is nil for fuzzy matching or `expand' to include language matches.
A `mixed' scan returns nil on rejection so the caller can check each term.
After that check, `verified' needs only an expansion hit for fuzzy misses.
HIGHLIGHT-LIMIT and FULL-SCORES select display data."
  (let* ((extra-info (and (> highlight-limit 0) nucleo-completion-highlight-score-bands
                          (not full-scores)))
         (table (and (cdr all) (nucleo-completion--history-rank-table prefix)))
         (ranks (nucleo-completion--history-ranking table all))
         (bundle (nucleo-completion--module-results
                  needle all completion-ignore-case highlight-limit
                  full-scores ranks groups extra-info)))
    (when (and groups (not (eq expansion 'mixed))
               (eq bundle 'nucleo-completion-unsupported-regexp))
      (setq groups nil
            bundle (nucleo-completion--module-results
                    needle all completion-ignore-case highlight-limit full-scores ranks)))
    (cond
     ((eq bundle 'nucleo-completion-unsupported-regexp) nil)
     ((nucleo-completion--bundle-interrupted-p bundle)
      (throw 'nucleo-completion-interrupted nucleo-completion--interrupted-sentinel))
     ((and expansion (not groups))
      (nucleo-completion--merge-regexp-only-matches
       bundle (nucleo-completion--regexp-only-candidates
               needle all (nucleo-completion--bundle-candidates bundle)
               (eq expansion 'verified))
       extra-info))
     (t bundle))))

(provide 'nucleo-completion-native)
;;; nucleo-completion-native.el ends here
