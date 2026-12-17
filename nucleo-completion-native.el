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

(declare-function nucleo-completion-prepare-candidates
                  "ext:nucleo-completion-module" (strings))
(declare-function nucleo-completion-prepare-candidates-sized
                  "ext:nucleo-completion-module" (strings max-bytes))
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

(defconst nucleo-completion--native-regexp-minimum-candidates 4096
  "Minimum candidate count for the native regexp scan.
Compiling the regexps costs more than the Lisp scan for small lists.")

(defconst nucleo-completion--interrupted-sentinel
  'nucleo-completion-interrupted
  "Marker used by the Rust module when scoring was interrupted.")

(defconst nucleo-completion--scrub-map-pairs-key
  'nucleo-completion--scrub-map-pairs
  "Private key for ordered scrubbed-candidate restore pairs.")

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

(defconst nucleo-completion--cache-minimum-candidates 4096
  "Minimum table size worth copying for repeated native scans.")

(defconst nucleo-completion--cache-max-candidates 200000
  "Bound the number of retained objects even for very short strings.")

(defconst nucleo-completion--cache-max-bytes (* 8 1024 1024)
  "Limit on string bytes per snapshot, excluding object overhead.")

(defvar nucleo-completion--candidate-cache nil
  "Pair of frozen strings and native text, local to each minibuffer.
Outside minibuffers share one entry to avoid retaining a table per buffer.")

(defun nucleo-completion--release-candidate-cache ()
  "Release the minibuffer's snapshot for garbage collection."
  (setq nucleo-completion--candidate-cache nil))

(defun nucleo-completion--build-candidate-cache (values)
  "Copy the text in VALUES, or return nil if the snapshot is too large.
Return a request vector for the first scan, or a complete snapshot
with older modules.  Independent text copies detect in-place edits
without retaining arbitrary properties."
  (let ((count (length values)))
    (when (<= 1 count nucleo-completion--cache-max-candidates)
      ;; The longest row usually proves that the whole table fits.  Only
      ;; sum the sizes when unusually long rows make this bound too large.
      (let* ((sizes (mapcar #'string-bytes values))
             (longest (apply #'max sizes)))
        (when (or (<= (* count longest) nucleo-completion--cache-max-bytes)
                  (<= (apply #'+ sizes) nucleo-completion--cache-max-bytes))
          (let ((strings (vconcat (mapcar #'substring-no-properties values))))
            (if nucleo-completion--native-cache-scan
                ;; Rust fills the last slot only after scanning all rows.
                (vector strings longest nil)
              (let ((cache (if (fboundp 'nucleo-completion-prepare-candidates-sized)
                               (nucleo-completion-prepare-candidates-sized strings longest)
                             (nucleo-completion-prepare-candidates strings))))
                (unless cache
                  (throw 'nucleo-completion-interrupted
                         nucleo-completion--interrupted-sentinel))
                (cons strings cache)))))))))

(defun nucleo-completion--native-candidates (candidates entry-point)
  "Prepare CANDIDATES for a native scan by ENTRY-POINT.
Return a list for uncached scans or (CACHE-OR-REQUEST . VECTOR).
The live vector preserves the current strings and their properties."
  (if (or (not (fboundp 'nucleo-completion-prepare-candidates))
          (length< candidates nucleo-completion--cache-minimum-candidates)
          ;; Lisp wrappers and advice expect the public list argument.
          (not (module-function-p (symbol-function entry-point))))
      candidates
    (when (and (minibufferp)
               (not (local-variable-p 'nucleo-completion--candidate-cache)))
      (setq-local nucleo-completion--candidate-cache nil)
      (add-hook 'minibuffer-exit-hook
                #'nucleo-completion--release-candidate-cache nil t))
    (let ((values (vconcat candidates)))
      ;; Compare the complete ordered text even for the same table object.
      (if (equal values (car nucleo-completion--candidate-cache))
          (cons (cdr nucleo-completion--candidate-cache) values)
        (let ((snapshot (nucleo-completion--build-candidate-cache values)))
          (cond
           ((vectorp snapshot) (cons snapshot values))
           (t
            (setq nucleo-completion--candidate-cache snapshot)
            (if snapshot (cons (cdr snapshot) values) candidates))))))))

(defun nucleo-completion--scan-native-candidates
    (entry-point needle candidates &rest options)
  "Call ENTRY-POINT on NEEDLE and CANDIDATES with OPTIONS.
A scan can finish copying text but still be interrupted during sorting
or result construction.  Keep the previous snapshot in that case."
  (let* ((prepared (nucleo-completion--native-candidates candidates entry-point))
         (request (car-safe prepared))
         (bundle (apply entry-point needle prepared options)))
    (when (and (vectorp request) (aref request 2)
               (consp bundle) (not (nucleo-completion--bundle-interrupted-p bundle)))
      (setq nucleo-completion--candidate-cache
            (cons (aref request 0) (aref request 2))))
    bundle))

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
    (nucleo-completion--scan-native-candidates
     #'nucleo-completion-candidates-with-regexp-groups
     needle candidates ignore-case nucleo-completion-sort-ties-by-length
     nucleo-completion-sort-ties-alphabetically history-ranks highlight-limit
     return-all-scores regexp-groups))
   ((and history-ranks
         (nucleo-completion--module-supports-history-p))
    (nucleo-completion--scan-native-candidates
     #'nucleo-completion-candidates-with-history
     needle candidates ignore-case nucleo-completion-sort-ties-by-length
     nucleo-completion-sort-ties-alphabetically
     history-ranks highlight-limit return-all-scores))
   (t
    (nucleo-completion--scan-native-candidates
     #'nucleo-completion-candidates
     needle candidates ignore-case nucleo-completion-sort-ties-by-length
     nucleo-completion-sort-ties-alphabetically
     highlight-limit return-all-scores))))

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

(defun nucleo-completion--native-completion-results
    (prefix needle all expanded-regexp-p highlight-limit need-full-scores
            &optional mixed-terms)
  "Return native completion data, or request the compatibility path.
PREFIX, NEEDLE, ALL, EXPANDED-REGEXP-P, HIGHLIGHT-LIMIT and
NEED-FULL-SCORES describe the completion request.  MIXED-TERMS must
be checked together or retried with the per-term filter.  History keys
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
                 ;; Direct language matchers are already compiled.  For
                 ;; mixed terms one scan avoids a pass per term even on
                 ;; small tables, where compiling string regexps is costly.
                 (let* ((minimum nucleo-completion--native-regexp-minimum-candidates)
                        (large (length> all (1- minimum))))
                   (cond
                    (mixed-terms
                     (nucleo-completion--mixed-pattern-groups mixed-terms (not large)))
                    (large (nucleo-completion--native-regexp-groups needle))))))
           (include-extra-info (and (> highlight-limit 0)
                                    nucleo-completion-highlight-score-bands
                                    (not need-full-scores)))
           history-entries bundle)
      (unless (or regexp-groups (and rank-table (not mixed-terms)))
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
                  (nucleo-completion--scan-native-candidates
                   #'nucleo-completion-candidates-with-options
                   needle all completion-ignore-case
                   nucleo-completion-sort-ties-by-length
                   nucleo-completion-sort-ties-alphabetically history-entries
                   highlight-limit need-full-scores
                   regexp-groups
                   nucleo-completion-regexp-only-match-priority
                   include-extra-info))
            (when (eq bundle 'nucleo-completion-unsupported-regexp)
              (when mixed-terms
                (throw 'nucleo-completion-native-unavailable bundle))
              (setq regexp-groups nil
                    bundle
                    (nucleo-completion--scan-native-candidates
                     #'nucleo-completion-candidates-with-options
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

(provide 'nucleo-completion-native)
;;; nucleo-completion-native.el ends here
