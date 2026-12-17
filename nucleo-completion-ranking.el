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

(defun nucleo-completion--candidates-with-scores (candidates scores)
  "Return CANDIDATES paired with parallel SCORES.
When SCORES is shorter than CANDIDATES, keep the remaining
candidates paired with nil scores."
  (let ((scores scores)
        result)
    (dolist (candidate candidates (nreverse result))
      (push (cons candidate (car scores)) result)
      (when scores
        (setq scores (cdr scores))))))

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

(defun nucleo-completion--propertize-score-candidates
    (candidates full-scores)
  "Return (CHANGED . CANDIDATES) after applying FULL-SCORES.
CANDIDATES are preserved when FULL-SCORES is shorter than the
candidate list, which keeps malformed module bundles from
silently dropping candidates."
  (let ((original candidates)
        (scores full-scores)
        changed
        result)
    (while candidates
      (let ((candidate (car candidates)))
        (push
         (if scores
             (let ((score (car scores)))
               (if (equal (nucleo-completion--candidate-score candidate)
                          score)
                   candidate
                 (setq changed t)
                 (nucleo-completion--propertize-score candidate score)))
           candidate)
         result))
      (setq candidates (cdr candidates)
            scores (cdr scores)))
    (when scores
      (setq changed t))
    (cons changed (if changed (nreverse result) original))))

(defun nucleo-completion--ensure-score-properties (bundle)
  "Ensure BUNDLE candidates carry score text properties.
The Rust module returns scores in BUNDLE's FULL-SCORES slot.  This
attaches missing score properties to candidates after any candidate
restoration, without building an `equal' hash table keyed by
candidate strings."
  (let ((candidates (nucleo-completion--bundle-candidates bundle))
        (full-scores (nucleo-completion--bundle-full-scores bundle)))
    (when full-scores
      (pcase-let ((`(,changed . ,candidates-with-scores)
                   (nucleo-completion--propertize-score-candidates
                    candidates full-scores)))
        (when changed
          (setf (nucleo-completion--bundle-candidates bundle)
                candidates-with-scores)))))
  bundle)

(defun nucleo-completion--native-score-properties (bundle)
  "Attach requested scores to the native candidates in BUNDLE.
The fourth slot is (BEFORE-COUNT . FUZZY-COUNT), locating fuzzy
matches inside the merged result.  Fuzzy matches always carry
requested scores; regexp-only matches carry them only when score
bands are enabled, matching the compatibility path.  Native result
list cells are fresh, so replacing their strings preserves the
original completion table and candidate text properties."
  (let* ((range (nth 3 bundle))
         (start (car range))
         (end (+ start (cdr range)))
         (index 0)
         (cell (nucleo-completion--bundle-candidates bundle))
         (scores (nucleo-completion--bundle-full-scores bundle)))
    (while (and cell scores)
      (let* ((candidate (car cell))
             (score (car scores))
             (fuzzy-p (and (>= index start) (< index end))))
        (when (if fuzzy-p
                  (not (equal (nucleo-completion--candidate-score candidate)
                              score))
                nucleo-completion-highlight-score-bands)
          (setcar cell (nucleo-completion--propertize-score candidate score))))
      (setq cell (cdr cell)
            scores (cdr scores)
            index (1+ index)))))

(defun nucleo-completion--active-history-variable-p ()
  "Return non-nil when minibuffer history tie sorting has usable history state."
  (and nucleo-completion-sort-ties-by-history
       (minibufferp)
       (boundp 'minibuffer-history-variable)
       (symbolp minibuffer-history-variable)
       (not (eq minibuffer-history-variable t))
       (boundp minibuffer-history-variable)))

(defun nucleo-completion--history-candidate-key (candidate)
  "Return CANDIDATE's string key for history lookup."
  (when (stringp candidate)
    candidate))

(defun nucleo-completion--history-default ()
  "Return the active minibuffer default as a string, or nil."
  (cond
   ((not (boundp 'minibuffer-default)) nil)
   ((stringp minibuffer-default) minibuffer-default)
   ((stringp (car-safe minibuffer-default)) (car minibuffer-default))))

(defun nucleo-completion--history-entry-candidate (prefix entry)
  "Return history ENTRY as a candidate relative to PREFIX, or nil."
  (when (stringp entry)
    (if (string-empty-p prefix)
        entry
      (when (string-prefix-p prefix entry)
        (substring entry (length prefix))))))

(defun nucleo-completion--history-rank-table-from-entries (entries &optional prefix)
  "Return a hash table mapping history ENTRIES under PREFIX to ranks."
  (let ((rank 0)
        (prefix (or prefix ""))
        table)
    (dolist (entry entries)
      (when-let* ((candidate (nucleo-completion--history-entry-candidate
                              prefix entry)))
        (unless table
          (setq table (make-hash-table :test #'equal)))
        (unless (gethash candidate table)
          (puthash candidate rank table)
          (setq rank (1+ rank)))))
    table))

(defun nucleo-completion--minibuffer-history-rank-table (prefix)
  "Return a hash table mapping minibuffer history candidates under PREFIX."
  (when (nucleo-completion--active-history-variable-p)
    (let* ((history (symbol-value minibuffer-history-variable))
           (entries (if (listp history) history nil))
           (default (nucleo-completion--history-default)))
      (nucleo-completion--history-rank-table-from-entries
       (if default (cons default entries) entries)
       prefix))))

(defun nucleo-completion--corfu-history-rank-table ()
  "Return a hash table mapping Corfu history candidates to ranks."
  (when (and nucleo-completion-sort-ties-by-history
             (not (minibufferp))
             (bound-and-true-p corfu-history-mode)
             (boundp 'corfu-history)
             (listp corfu-history))
    (nucleo-completion--history-rank-table-from-entries corfu-history)))

(defun nucleo-completion--history-rank-table (prefix)
  "Return a hash table mapping available history candidates to ranks.
PREFIX is used to interpret minibuffer history entries.  Ordinary
buffer completion uses `corfu-history' without prefix stripping
when `corfu-history-mode' is enabled."
  (or (nucleo-completion--minibuffer-history-rank-table prefix)
      (nucleo-completion--corfu-history-rank-table)))

(defun nucleo-completion--history-ranking (prefix candidates)
  "Return (RANKS . TABLE) for CANDIDATES under PREFIX, or nil.
RANKS is parallel to CANDIDATES and contains integers for
history entries and nil for candidates not present in history.
TABLE maps candidate strings to their history ranks."
  (when (cdr candidates)
    (let ((table (nucleo-completion--history-rank-table prefix)))
      (when table
        (let (ranks any)
          (dolist (candidate candidates)
            (let ((rank (gethash
                         (nucleo-completion--history-candidate-key candidate)
                         table)))
              (when rank
                (setq any t))
              (push rank ranks)))
          (when any
            (cons (nreverse ranks) table)))))))

(defun nucleo-completion--history-rank-order
    (candidate-a candidate-b rank-table)
  "Return the history order between CANDIDATE-A and CANDIDATE-B.
The return value is `before' when CANDIDATE-A outranks
CANDIDATE-B in RANK-TABLE, `after' when CANDIDATE-B outranks
CANDIDATE-A, and nil when history does not order them."
  (let ((rank-a (gethash
                 (nucleo-completion--history-candidate-key candidate-a)
                 rank-table))
        (rank-b (gethash
                 (nucleo-completion--history-candidate-key candidate-b)
                 rank-table)))
    (cond
     ((and rank-a rank-b)
      (cond
       ((< rank-a rank-b) 'before)
       ((< rank-b rank-a) 'after)))
     (rank-a 'before)
     (rank-b 'after)
     (t nil))))

(defun nucleo-completion--history-sort-before-p
    (candidate-a score-a position-a candidate-b score-b position-b rank-table)
  "Return non-nil when A should sort before B for history tie sorting.
CANDIDATE-A, SCORE-A, and POSITION-A describe A.  CANDIDATE-B,
SCORE-B, and POSITION-B describe B.  RANK-TABLE maps candidates
to history ranks."
  (let ((score-a (or score-a 0))
        (score-b (or score-b 0)))
    (if (/= score-a score-b)
        (> score-a score-b)
      (let ((history-order
             (nucleo-completion--history-rank-order
              candidate-a candidate-b rank-table)))
        (cond
         ((eq history-order 'before) t)
         ((eq history-order 'after) nil)
         (t (< position-a position-b)))))))

(defun nucleo-completion--top-info-adjacent-score-tie-p (top-info)
  "Return non-nil if sorted TOP-INFO has an adjacent score tie."
  (let ((previous (nucleo-completion--top-info-score (car top-info)))
        (top-info (cdr top-info))
        tied)
    (while (and top-info (not tied))
      (let ((score (nucleo-completion--top-info-score (car top-info))))
        (when (equal previous score)
          (setq tied t))
        (setq previous score
              top-info (cdr top-info))))
    tied))

(defun nucleo-completion--sort-top-info-ties-by-history
    (top-info rank-table)
  "Sort TOP-INFO by score and history rank using RANK-TABLE."
  (if (not (nucleo-completion--top-info-adjacent-score-tie-p top-info))
      top-info
    (mapcar
     #'car
     (sort
      (cl-loop for entry in top-info
               for position from 0
               collect (list entry position))
      (lambda (a b)
        (let ((entry-a (car a))
              (entry-b (car b)))
          (nucleo-completion--history-sort-before-p
           (nucleo-completion--top-info-candidate entry-a)
           (nucleo-completion--top-info-score entry-a)
           (cadr a)
           (nucleo-completion--top-info-candidate entry-b)
           (nucleo-completion--top-info-score entry-b)
           (cadr b)
           rank-table)))))))

(defun nucleo-completion--candidate-adjacent-score-tie-p
    (candidates scores)
  "Return non-nil when sorted CANDIDATES have an adjacent score tie.
SCORES are parallel to CANDIDATES.  When SCORES is shorter than
CANDIDATES, missing scores are treated as nil."
  (let ((previous (car scores))
        (candidates (cdr candidates))
        (scores (cdr scores))
        tied)
    (while (and candidates (not tied))
      (let ((score (car scores)))
        (when (equal previous score)
          (setq tied t))
        (setq previous score
              candidates (cdr candidates))
        (when scores
          (setq scores (cdr scores)))))
    tied))

(defun nucleo-completion--history-sort-items (candidates full-scores)
  "Return history sort items for CANDIDATES and FULL-SCORES.
The result preserves all CANDIDATES even when FULL-SCORES is
shorter than the candidate list."
  (let ((scores full-scores)
        (position 0)
        result)
    (dolist (candidate candidates (nreverse result))
      (push (list candidate (car scores) position) result)
      (when scores
        (setq scores (cdr scores)))
      (setq position (1+ position)))))

(defun nucleo-completion--sort-bundle-ties-by-history
    (bundle rank-table)
  "Sort equal-score candidates in BUNDLE by history using RANK-TABLE.
This is used for older Rust modules that do not provide the
history-aware batch API.  BUNDLE must include FULL-SCORES."
  (pcase-let ((`(,candidates ,top-info ,full-scores) bundle))
    (if (or (null candidates)
            (null full-scores)
            (not (nucleo-completion--candidate-adjacent-score-tie-p
                  candidates full-scores)))
        bundle
      (let ((items
             (sort
              (nucleo-completion--history-sort-items
               candidates full-scores)
              (lambda (a b)
                (nucleo-completion--history-sort-before-p
                 (nth 0 a) (nth 1 a) (nth 2 a)
                 (nth 0 b) (nth 1 b) (nth 2 b)
                 rank-table)))))
        (list (mapcar #'car items)
              (nucleo-completion--sort-top-info-ties-by-history
               top-info rank-table)
              (mapcar #'cadr items))))))

(defun nucleo-completion--fallback-alphabetical-key (candidate)
  "Return CANDIDATE's alphabetical sort key for fallback sorting."
  (let ((key (substring-no-properties candidate)))
    (if completion-ignore-case
        (downcase key)
      key)))

(defun nucleo-completion--fallback-sort-before-p
    (item-a item-b rank-table)
  "Return non-nil when ITEM-A should sort before ITEM-B.
RANK-TABLE maps candidate strings to history ranks.  Items have
the form [CANDIDATE POSITION LENGTH ALPHABETICAL-KEY]."
  (let* ((candidate-a (aref item-a 0))
         (candidate-b (aref item-b 0))
         (position-a (aref item-a 1))
         (position-b (aref item-b 1))
         (length-a (aref item-a 2))
         (length-b (aref item-b 2))
         (key-a (aref item-a 3))
         (key-b (aref item-b 3))
         (history-order
          (and rank-table
               (nucleo-completion--history-rank-order
                candidate-a candidate-b rank-table))))
    (cond
     ((eq history-order 'before) t)
     ((eq history-order 'after) nil)
     ((and nucleo-completion-sort-ties-by-length
           (/= length-a length-b))
      (< length-a length-b))
     ((and nucleo-completion-sort-ties-alphabetically
           (not (string= key-a key-b)))
      (string< key-a key-b))
     (t
      (< position-a position-b)))))

(defun nucleo-completion--fallback-sort (candidates prefix)
  "Sort fallback CANDIDATES as equal-score matches under PREFIX."
  (if (or (null candidates) (null (cdr candidates)))
      candidates
    (let ((rank-table (nucleo-completion--history-rank-table prefix)))
      (if (not (or rank-table
                   nucleo-completion-sort-ties-by-length
                   nucleo-completion-sort-ties-alphabetically))
          candidates
        (mapcar
         (lambda (item) (aref item 0))
         (sort
          (cl-loop for candidate in candidates
                   for position from 0
                   collect
                   (vector candidate
                           position
                           (and nucleo-completion-sort-ties-by-length
                                (length candidate))
                           (and nucleo-completion-sort-ties-alphabetically
                                (nucleo-completion--fallback-alphabetical-key
                                 candidate))))
          (lambda (item-a item-b)
            (nucleo-completion--fallback-sort-before-p
             item-a item-b rank-table))))))))

(defun nucleo-completion--ascii-string-p (string)
  "Return non-nil if every Unicode character in STRING is ASCII.
Completion frontends may append internal disambiguation characters
above Unicode's maximum codepoint.  Those markers are not visible
text, so they should not promote otherwise ASCII regexp-only
candidates ahead of Nucleo-scored matches."
  (cl-loop for character across string
           never (<= #x80 character nucleo-completion--max-unicode-codepoint)))

(defun nucleo-completion--promote-regexp-only-candidate-p (candidate)
  "Return non-nil when regexp-only CANDIDATE should precede module matches."
  (pcase nucleo-completion-regexp-only-match-priority
    ('before t)
    ('after nil)
    ('non-ascii (not (nucleo-completion--ascii-string-p candidate)))
    (_ (not (nucleo-completion--ascii-string-p candidate)))))

(defun nucleo-completion--split-regexp-only-candidates (candidates)
  "Split regexp-only CANDIDATES into before- and after-module lists.
Return (BEFORE . AFTER)."
  (pcase nucleo-completion-regexp-only-match-priority
    ('before (cons candidates nil))
    ('after (cons nil candidates))
    (_
     (let (before after)
       (dolist (candidate candidates)
         (if (nucleo-completion--promote-regexp-only-candidate-p candidate)
             (push candidate before)
           (push candidate after)))
       (cons (nreverse before) (nreverse after))))))

(defun nucleo-completion--regexp-only-top-info (candidates score)
  "Return synthetic top-info entries for regexp-only CANDIDATES with SCORE."
  (mapcar (lambda (candidate) (list candidate score nil)) candidates))

(defun nucleo-completion--regexp-only-score-candidates
    (candidates score propertize-p)
  "Return (CANDIDATES . SCORES) for regexp-only CANDIDATES.
Every entry in SCORES is SCORE.  When PROPERTIZE-P is non-nil,
return copied candidates carrying SCORE as a text property;
otherwise preserve the original CANDIDATES list."
  (let (scores)
    (if propertize-p
        (let (propertized)
          (dolist (candidate candidates)
            (push (nucleo-completion--propertize-score candidate score)
                  propertized)
            (push score scores))
          (cons (nreverse propertized) (nreverse scores)))
      (dolist (_candidate candidates)
        (push score scores))
      (cons candidates (nreverse scores)))))

(defun nucleo-completion--merge-regexp-only-matches
    (needle scorable bundle include-top-info-p
            &optional precomputed-extra-p precomputed-extra)
  "Return BUNDLE merged with regexp-only matches from SCORABLE.
NEEDLE is the current completion pattern.
BUNDLE is (CANDIDATES TOP-INFO FULL-SCORES).  Return a new
bundle with the same shape.  When INCLUDE-TOP-INFO-P is non-nil,
each regexp-only candidate gets a synthetic top-info entry (CAND
MAX-SCORE nil) so the score-band highlighter still classifies
these matches in the high band.  FULL-SCORES, when present, is
extended with MAX-SCORE entries to keep the parallel-array
invariant.  MAX-SCORE is only computed when either extension is
needed.

When PRECOMPUTED-EXTRA-P is non-nil, use PRECOMPUTED-EXTRA even if
it is nil, instead of scanning SCORABLE.  Candidates are partitioned
according to `nucleo-completion-regexp-only-match-priority'."
  (pcase-let* ((`(,module-candidates ,top-info ,full-scores) bundle)
               (extra (if precomputed-extra-p precomputed-extra
                        (nucleo-completion--order-regexp-only-language-matches
                         needle
                         (nucleo-completion--regexp-only-candidates
                          needle scorable module-candidates)))))
    (if (null extra)
        bundle
      (let* ((max-score (when (or full-scores include-top-info-p)
                          (or (nucleo-completion--max-score
                               top-info full-scores)
                              1)))
             (split (nucleo-completion--split-regexp-only-candidates extra))
             (before (car split))
             (after (cdr split))
             before-scores
             after-scores)
        (when full-scores
          (pcase-let ((`(,scored-before . ,scores-before)
                       (nucleo-completion--regexp-only-score-candidates
                        before max-score
                        nucleo-completion-highlight-score-bands))
                      (`(,scored-after . ,scores-after)
                       (nucleo-completion--regexp-only-score-candidates
                        after max-score
                        nucleo-completion-highlight-score-bands)))
            (setq before scored-before
                  after scored-after
                  before-scores scores-before
                  after-scores scores-after)))
        (list (append before module-candidates after)
              (if include-top-info-p
                  (append
                   (nucleo-completion--regexp-only-top-info before max-score)
                   top-info
                   (nucleo-completion--regexp-only-top-info after max-score))
                top-info)
              (when full-scores
                (append before-scores full-scores after-scores)))))))

(provide 'nucleo-completion-ranking)
;;; nucleo-completion-ranking.el ends here
