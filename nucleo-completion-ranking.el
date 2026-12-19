;;; nucleo-completion-ranking.el --- Score and order Nucleo candidates  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Keep candidates, scores and highlight indices aligned when ranking
;; tied results and merging regexp-only matches.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nucleo-completion-core)
(require 'nucleo-completion-language)
(require 'nucleo-completion-match)

(defvar corfu-history)
(defvar corfu-history-mode)
(defvar minibuffer-default)
(defvar minibuffer-history-variable)

(defcustom nucleo-completion-highlight-score-bands nil
  "Whether to highlight high- and low-scoring completion candidates.
When non-nil, candidates with exact word matches or scores close to
the best score use `nucleo-completion-high-score-face'.  Other
scored candidates use `nucleo-completion-low-score-face'."
  :type 'boolean
  :safe #'booleanp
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

(defconst nucleo-completion--score-property 'nucleo-completion-score
  "Text property used to carry Rust scores on returned candidates.")

(cl-defstruct (nucleo-completion--bundle
               (:type list) (:constructor nil) (:copier nil))
  "Common fields of the result lists returned by the Rust module."
  candidates top-info full-scores)

(cl-defstruct (nucleo-completion--top-info
               (:type list) (:constructor nil) (:copier nil))
  "One top match with its score and precomputed highlight indices."
  candidate score indices)

(defun nucleo-completion--max-score (top-info full-scores)
  "Return the best score from TOP-INFO or FULL-SCORES."
  (or (and top-info
           (nucleo-completion--top-info-score (car top-info)))
      (car-safe full-scores)))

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

(defun nucleo-completion--ensure-score-properties (bundle &optional fuzzy-range)
  "Attach BUNDLE scores after restoring the original candidate strings.
The scan reports FUZZY-RANGE as (START . COUNT).  Outside
that range, regexp-only matches need scores only for score bands.
An omitted range means every match is fuzzy."
  (let* ((scores (nucleo-completion--bundle-full-scores bundle))
         (start (car fuzzy-range))
         (end (and start (+ start (cdr fuzzy-range)))))
    (when scores
      ;; Keep unscored candidates when the module returns a short list.
      (setf (nucleo-completion--bundle-candidates bundle)
            (cl-loop for candidate in (nucleo-completion--bundle-candidates bundle)
                     for index from 0
                     for score = (pop scores)
                     for fuzzy = (or (null fuzzy-range)
                                     (and (>= index start) (< index end)))
                     for attach =
                     (if fuzzy
                         (not (equal (nucleo-completion--candidate-score candidate)
                                     score))
                       nucleo-completion-highlight-score-bands)
                     collect (if (and score attach)
                                 (nucleo-completion--propertize-score candidate score)
                               candidate)))))
  bundle)

(defun nucleo-completion--history-rank-table-from-entries (entries prefix)
  "Rank the first occurrence of each string in ENTRIES relative to PREFIX.
Return nil if no entry applies."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (entry entries)
      (when (and (stringp entry) (string-prefix-p prefix entry))
        (let ((candidate (if (string-empty-p prefix)
                             entry
                           (substring entry (length prefix)))))
          (unless (gethash candidate table)
            (puthash candidate (hash-table-count table) table)))))
    (unless (hash-table-empty-p table) table)))

(defun nucleo-completion--history-rank-table (prefix)
  "Return history ranks for candidates under PREFIX.
Minibuffer history includes PREFIX and gives the default first rank.
Corfu stores candidates without the prefix."
  (when nucleo-completion-sort-ties-by-history
    (if (minibufferp)
        (when (and (boundp 'minibuffer-history-variable)
                   (symbolp minibuffer-history-variable)
                   (not (eq minibuffer-history-variable t))
                   (boundp minibuffer-history-variable))
          (let ((history (symbol-value minibuffer-history-variable))
                (default (bound-and-true-p minibuffer-default)))
            (nucleo-completion--history-rank-table-from-entries
             (cons (if (stringp default) default (car-safe default))
                   (and (listp history) history))
             (or prefix ""))))
      (when (and (bound-and-true-p corfu-history-mode)
                 (boundp 'corfu-history)
                 (listp corfu-history))
        (nucleo-completion--history-rank-table-from-entries corfu-history "")))))

(defun nucleo-completion--history-ranking (table candidates)
  "Return ranks parallel to CANDIDATES if any appear in TABLE."
  (when table
    (let ((ranks (mapcar (lambda (candidate) (gethash candidate table)) candidates)))
      (when (cl-some #'identity ranks) ranks))))

(defun nucleo-completion--history-rank (candidate table)
  "Return CANDIDATE's rank in TABLE, placing unlisted candidates last."
  (or (and table (gethash candidate table)) most-positive-fixnum))

(defun nucleo-completion--fallback-sort-before-p (a b table)
  "Compare fallback candidates A and B by history in TABLE, length and name."
  (let ((rank-a (nucleo-completion--history-rank a table))
        (rank-b (nucleo-completion--history-rank b table)))
    (cond
     ((/= rank-a rank-b) (< rank-a rank-b))
     ((and nucleo-completion-sort-ties-by-length (/= (length a) (length b)))
      (< (length a) (length b)))
     (nucleo-completion-sort-ties-alphabetically
      (if completion-ignore-case
          (string< (downcase a) (downcase b))
        (string< a b))))))

(defun nucleo-completion--fallback-sort (candidates prefix)
  "Sort fallback CANDIDATES as equal-score matches under PREFIX."
  (let ((table (and (cdr candidates)
                    (nucleo-completion--history-rank-table prefix))))
    (if (and (cdr candidates)
             (or table nucleo-completion-sort-ties-by-length
                 nucleo-completion-sort-ties-alphabetically))
        (sort (copy-sequence candidates)
              (lambda (a b) (nucleo-completion--fallback-sort-before-p a b table)))
      candidates)))

(defun nucleo-completion--ascii-string-p (string)
  "Return non-nil if every Unicode character in STRING is ASCII.
Completion frontends may append internal disambiguation characters
above Unicode's maximum codepoint.  Those markers are not visible
text, so they should not promote otherwise ASCII regexp-only
candidates ahead of Nucleo-scored matches."
  (cl-loop for character across string
           never (<= #x80 character nucleo-completion--max-unicode-codepoint)))

(defun nucleo-completion--split-regexp-only-candidates (candidates)
  "Split regexp-only CANDIDATES into before- and after-module lists.
Return (BEFORE . AFTER)."
  (pcase nucleo-completion-regexp-only-match-priority
    ('before (cons candidates nil))
    ('after (cons nil candidates))
    (_
     (let (before after)
       (dolist (candidate candidates)
         (if (nucleo-completion--ascii-string-p candidate)
             (push candidate after)
           (push candidate before)))
       (cons (nreverse before) (nreverse after))))))

(defun nucleo-completion--regexp-only-top-info (candidates score)
  "Return synthetic top-info entries for regexp-only CANDIDATES with SCORE."
  (mapcar (lambda (candidate) (list candidate score nil)) candidates))

(defun nucleo-completion--merge-regexp-only-matches (bundle extra include-top-info-p)
  "Merge EXTRA matches into BUNDLE, preserving parallel scores and indices.
INCLUDE-TOP-INFO-P requests synthetic highlight entries for score bands."
  (if (null extra)
      bundle
    (pcase-let* ((`(,candidates ,top-info ,scores) bundle)
                 (score (or (nucleo-completion--max-score top-info scores) 1))
                 (`(,before . ,after)
                  (nucleo-completion--split-regexp-only-candidates extra)))
      (when (and scores nucleo-completion-highlight-score-bands)
        (let ((attach (lambda (candidate)
                        (nucleo-completion--propertize-score candidate score))))
          (setq before (mapcar attach before)
                after (mapcar attach after))))
      (list (append before candidates after)
            (if include-top-info-p
                (append (nucleo-completion--regexp-only-top-info before score)
                        top-info
                        (nucleo-completion--regexp-only-top-info after score))
              top-info)
            (when scores
              (append (make-list (length before) score)
                      scores (make-list (length after) score)))))))

(provide 'nucleo-completion-ranking)
;;; nucleo-completion-ranking.el ends here
