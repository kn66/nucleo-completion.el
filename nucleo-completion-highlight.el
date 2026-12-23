;;; nucleo-completion-highlight.el --- Highlight Nucleo matches  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Eager and lazy candidate highlighting for nucleo-completion.

;;; Code:

(require 'cl-lib)
(require 'nucleo-completion-loader)
(require 'nucleo-completion-core)
(require 'nucleo-completion-language)
(require 'nucleo-completion-ranking)
(require 'nucleo-completion-native)

(declare-function nucleo-completion-grapheme-heads "ext:nucleo-completion-module"
                  (text offsets))

(defvar completion-lazy-hilit)
(defvar completion-lazy-hilit-fn)

(defcustom nucleo-completion-max-highlighted-completions 25
  "Number of top-ranking completions to highlight eagerly.
Large values can decrease performance."
  :type 'natnum
  :group 'nucleo-completion)

(defcustom nucleo-completion-high-score-ratio 0.85
  "Minimum ratio to the best score for high-score candidate highlighting.
Use a number between 0 and 1, inclusive.
For example, 0.85 means candidates whose score is at least 85% of
the best score are highlighted with
`nucleo-completion-high-score-face'.  Exact word matches are always
treated as high-scoring candidates."
  :type '(restricted-sexp
          :tag "Ratio (0 to 1)"
          :match-alternatives ((lambda (value)
                                 (and (numberp value) (<= 0 value 1)))))
  :group 'nucleo-completion)

(defcustom nucleo-completion-high-score-emphasis '(bold underline)
  "Additional emphasis faces for high-score candidate highlighting.
The value is a list containing `bold', `underline', both, or nil.
This option only affects high-score candidates when
`nucleo-completion-highlight-score-bands' is non-nil."
  :type '(set (const :tag "Bold" bold)
              (const :tag "Underline" underline))
  :group 'nucleo-completion)

(defface nucleo-completion-high-score-face
  '((t nil))
  "Face used for candidates in the high score band."
  :group 'nucleo-completion)

(defface nucleo-completion-low-score-face
  '((t (:inherit shadow)))
  "Face used for candidates below the high score band."
  :group 'nucleo-completion)

(defvar-local nucleo-completion--lazy-highlight nil
  "Pattern and callback for the minibuffer's lazy result, as (NEEDLE . FUNCTION).")

(defvar nucleo-completion--highlight-callbacks
  (make-hash-table :test #'eq :weakness 'key)
  "Nucleo callbacks that may still be installed when unloading.
A preview can restore an earlier callback.  Weak keys let Emacs
collect discarded callbacks and their completion caches.")

(defun nucleo-completion--highlight-limit ()
  "Return a sanitized value for eager or module highlight limits."
  (or (nucleo-completion--nonnegative-integer-or-nil
       nucleo-completion-max-highlighted-completions)
      0))

(defun nucleo-completion--top-info-hash (top-info)
  "Return a hash table mapping candidates in TOP-INFO to entries."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (entry top-info)
      (puthash (nucleo-completion--top-info-candidate entry) entry table))
    table))

(defun nucleo-completion--exact-word-regexps (needle)
  "Return regexps that match NEEDLE terms as complete words."
  (nucleo-completion--cached
   (cons 'exact-words needle)
   (lambda ()
     (mapcar (lambda (term)
               (rx (or string-start (not (any alnum "_")))
                   (literal term)
                   (or string-end (not (any alnum "_")))))
             (nucleo-completion--terms needle)))))

(defun nucleo-completion--exact-word-match-p (needle candidate)
  "Return non-nil when every NEEDLE term occurs as a word in CANDIDATE."
  (let ((case-fold-search completion-ignore-case))
    (cl-every (lambda (regexp)
                (string-match-p regexp candidate))
              (nucleo-completion--exact-word-regexps needle))))

(defun nucleo-completion--high-score-p
    (needle candidate score max-score)
  "Return non-nil if CANDIDATE belongs to NEEDLE's high score band.
SCORE is compared to MAX-SCORE."
  (or (and (numberp score)
           (numberp max-score)
           (> max-score 0)
           (>= score (* max-score (nucleo-completion--high-score-ratio))))
      (nucleo-completion--exact-word-match-p needle candidate)))

(defun nucleo-completion--high-score-ratio ()
  "Return `nucleo-completion-high-score-ratio' clamped to [0, 1]."
  (if (numberp nucleo-completion-high-score-ratio)
      (min 1.0 (max 0.0 nucleo-completion-high-score-ratio))
    0.85))

(defun nucleo-completion--score-band-face
    (needle candidate score max-score)
  "Return the score-band face for CANDIDATE matching NEEDLE.
SCORE is compared to MAX-SCORE."
  (if (nucleo-completion--high-score-p needle candidate score max-score)
      (append '(nucleo-completion-high-score-face)
              nucleo-completion-high-score-emphasis)
    'nucleo-completion-low-score-face))

(defun nucleo-completion--highlight-regexp (regexp haystack)
  "Highlight REGEXP matches in HAYSTACK."
  (let ((start 0))
    (while (and (<= start (length haystack))
                (string-match regexp haystack start))
      (let ((beg (match-beginning 0))
            (end (match-end 0)))
        (if (= beg end)
            (setq start (1+ end))
          (add-face-text-property beg end 'completions-common-part nil haystack)
          (setq start end))))))

(defun nucleo-completion--highlight-language (matcher haystack)
  "Highlight MATCHER's matches in HAYSTACK."
  (let ((start 0)
        match)
    (while (setq match (nucleo-completion--language-match matcher haystack start))
      (setq start (cdr match))
      (add-face-text-property (car match) start
                              'completions-common-part nil haystack))))

(defun nucleo-completion--subsequence-indices (term haystack)
  "Return positions only if all of TERM occurs in order in HAYSTACK."
  (cl-loop with start = 0
           for ch across term
           for match = (string-match-p (regexp-quote (char-to-string ch))
                                       haystack start)
           unless match return nil
           collect match
           do (setq start (1+ match))))

(defun nucleo-completion--folded-indices (term haystack)
  "Find the Emacs case alternative for TERM at original HAYSTACK positions."
  (let* ((clean (nucleo-completion--scrub-non-unicode-string haystack))
         (candidate (nucleo-completion-grapheme-heads clean t))
         (positions (cdr candidate))
         (indices (nucleo-completion--subsequence-indices
                   (nucleo-completion--case-matching-heads term)
                   (car candidate))))
    (when positions
      (setq indices (mapcar (lambda (i) (aref positions i)) indices)))
    (unless (eq clean haystack)
      (nucleo-completion--restore-indices haystack indices))
    indices))

(defconst nucleo-completion--compound-grapheme-regexp
  (rx (or (regexp "\\c^") "\u200D"
          (repeat 2 (any (?\U0001F1E6 . ?\U0001F1FF)))
          (any (?\U0001F3FB . ?\U0001F3FF))))
  "Combining marks, emoji joiners, regional indicator pairs and skin tones.
Nucleo matches the first character of a grapheme.  Literal lookup can
instead highlight an interior character or the base of a voiced kana.")

(defun nucleo-completion--highlight-indices (terms haystack)
  "Find fuzzy positions for TERMS in HAYSTACK.
Match terms independently because a language expansion can satisfy
one term without a Nucleo match for the whole query."
  (cl-loop with native = (nucleo-completion--native-matcher-p)
           with grapheme-regexp = nucleo-completion--compound-grapheme-regexp
           with compound = (and native (string-match-p grapheme-regexp haystack))
           ;; Only native fuzzy matching ignores buffer-specific case pairs.
           with fold-native = (and native completion-ignore-case
                                   (not (eq (current-case-table) (standard-case-table))))
           for term in terms
           for constraint = (and native
                                 (or compound
                                     (string-match-p grapheme-regexp term)
                                     (nucleo-completion--pattern-constraint-p term)))
           ;; Keep the earliest subsequence for ordinary fuzzy terms.
           for literal = (cond
                          (constraint nil)
                          (fold-native
                           (with-case-table (standard-case-table)
                             (nucleo-completion--subsequence-indices term haystack)))
                          (t (nucleo-completion--subsequence-indices term haystack)))
           append
           (or literal
               ;; Nucleo can normalize graphemes on either side of the match.
               (when (and native (or constraint
                                     (string-match-p "[^[:ascii:]]" term)
                                     (string-match-p "[^[:ascii:]]" haystack)))
                 (let* ((bundle (nucleo-completion--module-results
                                 term (list haystack) completion-ignore-case 1))
                        (info (car (nucleo-completion--bundle-top-info bundle))))
                   (and info (nucleo-completion--top-info-indices info))))
               ;; Only mixed scans accept Emacs case pairs on a native miss.
               (and native completion-ignore-case (cdr terms)
                    (nucleo-completion--regexp-expanders)
                    (not (nucleo-completion--pattern-constraint-p term))
                    (nucleo-completion--folded-indices term haystack)))))

(defun nucleo-completion-highlight (needle haystack &optional indices)
  "Highlight destructively the NEEDLE matches in HAYSTACK.
When INDICES is non-nil, highlight those precomputed match
positions instead of recomputing a subsequence match."
  (let* ((case-fold-search completion-ignore-case)
         (expanders (nucleo-completion--regexp-expanders))
         (terms (and (or (not indices) expanders)
                     (nucleo-completion--terms needle))))
    (dolist (index (or indices (nucleo-completion--highlight-indices terms haystack)))
      (when (and (integerp index)
                 (<= 0 index)
                 (< index (length haystack)))
        (add-face-text-property index (1+ index)
                                'completions-common-part nil haystack)))
    (when expanders
      (save-match-data
        (dolist (term terms)
          (dolist (matcher (nucleo-completion--regexp-function-regexps term))
            (if (stringp matcher)
                (nucleo-completion--highlight-regexp matcher haystack)
              (nucleo-completion--highlight-language matcher haystack)))))))
  haystack)

(defun nucleo-completion--highlight-candidate
    (needle haystack &optional score max-score indices)
  "Highlight HAYSTACK against NEEDLE with match and optional score-band faces.
SCORE is compared to MAX-SCORE when both are non-nil."
  (when (and nucleo-completion-highlight-score-bands score)
    (add-face-text-property
     0 (length haystack)
     (nucleo-completion--score-band-face needle haystack score max-score)
     t haystack))
  (nucleo-completion-highlight needle haystack indices))

(defun nucleo-completion--install-lazy-highlight
    (needle top-info max-score &optional ignore-scores)
  "Install lazy highlighting for NEEDLE.
TOP-INFO provides score and index lookup data.  MAX-SCORE is the best
score or `regexp-only' when all matches share the synthetic score of 1.
IGNORE-SCORES suppresses score properties from an older result reused
after an interruption.
The callback retains only this result's cache and settings."
  (let ((cache nucleo-completion--pass-cache)
        (languages (copy-sequence nucleo-completion-languages))
        (pinyin-initials nucleo-completion-pinyin-initials)
        (migemo-files (copy-sequence nucleo-completion-migemo-dictionary-files))
        (regexp-functions (copy-sequence nucleo-completion-regexp-functions))
        (minimum-term-length nucleo-completion-regexp-minimum-term-length)
        (ignore-case completion-ignore-case)
        (case-table (current-case-table))
        (shared-score (and (eq max-score 'regexp-only) 1))
        (score-bands nucleo-completion-highlight-score-bands)
        (score-ratio nucleo-completion-high-score-ratio)
        (score-emphasis (copy-sequence nucleo-completion-high-score-emphasis))
        (info-hash (and top-info
                        (nucleo-completion--top-info-hash top-info))))
    (setq completion-lazy-hilit-fn
          (lambda (candidate)
            (let* ((nucleo-completion--pass-cache cache)
                   (nucleo-completion-languages languages)
                   (nucleo-completion-pinyin-initials pinyin-initials)
                   (nucleo-completion-migemo-dictionary-files migemo-files)
                   (nucleo-completion-regexp-functions regexp-functions)
                   (nucleo-completion-regexp-minimum-term-length minimum-term-length)
                   (completion-ignore-case ignore-case)
                   (nucleo-completion-highlight-score-bands score-bands)
                   (nucleo-completion-high-score-ratio score-ratio)
                   (nucleo-completion-high-score-emphasis score-emphasis)
                   (info (and info-hash
                              (gethash candidate info-hash)))
                   (score (and (not ignore-scores)
                               (or shared-score
                                   (and info
                                        (nucleo-completion--top-info-score
                                         info))
                                   (nucleo-completion--candidate-score
                                    candidate))))
                   (indices (and info
                                 (nucleo-completion--top-info-indices
                                  info))))
              (with-case-table case-table
                (nucleo-completion--highlight-candidate
                 needle candidate score (or shared-score max-score) indices))))))
  (puthash completion-lazy-hilit-fn t nucleo-completion--highlight-callbacks)
  (when (and (bound-and-true-p completion-lazy-hilit) (minibufferp))
    (setq nucleo-completion--lazy-highlight
          (cons needle completion-lazy-hilit-fn))))

(defun nucleo-completion--highlight-completions
    (needle all top-info max-score highlight-limit lazy-hilit-p
            &optional ignore-scores)
  "Apply lazy or eager highlighting setup to ALL.
NEEDLE is the current completion pattern.  TOP-INFO and MAX-SCORE
describe matches as in `nucleo-completion--install-lazy-highlight'.
HIGHLIGHT-LIMIT bounds eager highlighting.  LAZY-HILIT-P
selects lazy highlighting.  IGNORE-SCORES skips scores from a
previous query when reusing interrupted results."
  ;; `completion-lazy-hilit' copies each string before calling the destructive
  ;; callback.  Eager highlighting must protect the table and snapshot itself.
  (nucleo-completion--install-lazy-highlight
   needle (and (or lazy-hilit-p (> highlight-limit 0)) top-info)
   max-score ignore-scores)
  (unless lazy-hilit-p
    (cl-loop for cell on all
             repeat highlight-limit
             do (setcar cell (funcall completion-lazy-hilit-fn
                                      (copy-sequence (car cell))))))
  all)

(defun nucleo-completion--clear-lazy-highlight ()
  "Forget the callback when the current completion result is discarded."
  (setq nucleo-completion--lazy-highlight nil)
  (when (boundp 'completion-lazy-hilit-fn)
    (setq completion-lazy-hilit-fn nil)))

(defun nucleo-completion--restore-minibuffer-highlight (pattern all lazy-hilit-p)
  "Restore the minibuffer callback after an eager preview of PATTERN.
ALL is the preview result and LAZY-HILIT-P is its highlighting mode."
  ;; Consult previews one line eagerly in the source buffer.  Even a
  ;; miss clears the global callback Icomplete needs for its cached list.
  (when-let* (((not lazy-hilit-p))
              ((null (cdr all)))
              (window (active-minibuffer-window))
              (saved (buffer-local-value 'nucleo-completion--lazy-highlight
                                         (window-buffer window)))
              ((equal pattern (car saved))))
    (setq completion-lazy-hilit-fn (cdr saved))))

(defun nucleo-completion-highlight-unload-function ()
  "Remove the active callback only if it belongs to Nucleo."
  (when (and (default-boundp 'completion-lazy-hilit-fn)
             (gethash (default-value 'completion-lazy-hilit-fn)
                      nucleo-completion--highlight-callbacks))
    (setq-default completion-lazy-hilit-fn nil))
  nil)

(provide 'nucleo-completion-highlight)

;;; nucleo-completion-highlight.el ends here
