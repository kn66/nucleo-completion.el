;;; nucleo-completion.el --- Nucleo-backed completion style  -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Nobu <https://github.com/kn66>
;; Assisted-by: OpenAI Codex:gpt-5
;; Version: 0.1.27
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
(declare-function nucleo-completion-module-version "ext:nucleo-completion-module")
(eval-when-compile (defvar nucleo-completion--loaded-module-file))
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
(require 'nucleo-completion-query-history)

(defmacro nucleo-completion--interruptible (completion interrupted)
  "Run COMPLETION, evaluating INTERRUPTED if input or Rust stops the scan."
  (declare (indent 1) (debug (form form)))
  ;; Wrap completed values because both an exact match and pending
  ;; input return t.  A quit from `while-no-input' still returns nil.
  `(let ((result (while-no-input
                   (list (catch 'nucleo-completion-interrupted ,completion)))))
     (if (or (eq result t)
             (eq (car-safe result) nucleo-completion--interrupted-sentinel))
         ,interrupted
       (car-safe result))))

(nucleo-completion--load-module)

;; Local checkouts can load the style without generated package autoloads.
(autoload 'nucleo-completion-install-module "nucleo-completion-install" nil t)
(autoload 'nucleo-completion-ensure-module "nucleo-completion-install" nil t)
(autoload 'nucleo-completion-isearch-mode "nucleo-completion-isearch" nil t)

(defun nucleo-completion--initial-completion-data (prefix table pred)
  "Return (CANDIDATES . BASE-SIZE) for PREFIX in TABLE with PRED.
Keep the caller's `completion-regexp-list'.  Generating a
fuzzy regexp here would let Emacs backtrack before the linear scan."
  (pcase-let ((`(,all . ,base-size)
               (if (and (string-empty-p prefix) (not pred)
                        (not completion-regexp-list)
                        (stringp (car-safe table)) (proper-list-p table)
                        (list-of-strings-p table))
                   (cons table nil)
                 (nucleo-completion--split-base-size
                  (all-completions prefix table pred)))))
    ;; Like Flex, score unquoted text without altering the table.
    (when (cl-some (lambda (s) (get-text-property 0 'completion--unquoted s)) all)
      (setq all (mapcar (lambda (s)
                          (or (get-text-property 0 'completion--unquoted s) s))
                        all)))
    (cons all base-size)))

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

(defun nucleo-completion--file-completion-p (table)
  "Recognize file completion even when TABLE is called outside a minibuffer."
  (or minibuffer-completing-file-name
      (memq table '(read-file-name-internal completion-file-name-table))))

(defun nucleo-completion--directory-completion-p (text table)
  "Return non-nil when TEXT ends a directory field in TABLE."
  (and (nucleo-completion--file-completion-p table) (directory-name-p text)))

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
         ;; A completed directory starts a new field.  Asking the file
         ;; table again here would also complete its first child.
         (completion (unless (nucleo-completion--directory-completion-p beforepoint table)
                       (try-completion beforepoint table pred))))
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

(defun nucleo-completion--intermediate-directory-p (prefix suffix table)
  "Whether the field between PREFIX and SUFFIX must name a directory in TABLE.
A field after `$' completes an environment variable even before a slash."
  (and (string-prefix-p "/" suffix)
       (nucleo-completion--file-completion-p table)
       (not (string-suffix-p "$" prefix))))

(defun nucleo-completion--field-state (string table pred point)
  "Return completion field data for STRING at POINT.
TABLE and PRED identify the completion table and predicate.
The result is (POINT PREFIX EXTERNAL-SUFFIX PATTERN PREDICATE).  PATTERN is
the entire field between PREFIX and EXTERNAL-SUFFIX.  The end
offset from `completion-boundaries' is relative to POINT.  PREDICATE
restricts intermediate path components to directories."
  (let* ((point (or point (length string)))
         (beforepoint (substring string 0 point))
         (afterpoint (substring string point))
         (bounds (completion-boundaries beforepoint table pred afterpoint))
         (prefix (substring beforepoint 0 (car bounds)))
         (end (+ point (cdr bounds)))
         (suffix (substring string end))
         ;; Restrict the table before Flex or Nucleo applies ignored extensions.
         (directories (nucleo-completion--intermediate-directory-p prefix suffix table)))
    (list point prefix suffix (substring string (car bounds) end)
          (cond
           ((not directories) pred)
           ;; Emacs treats `file-exists-p' like nil when listing files.
           ((or (null pred)
                (and (eq pred #'file-exists-p)
                     (memq table '(read-file-name-internal completion-file-name-table))))
            #'directory-name-p)
           (t (lambda (candidate)
                (and (directory-name-p candidate) (funcall pred candidate))))))))

(defun nucleo-completion--plain-unique-candidates (candidates)
  "Return distinct insertion strings without modifying ranked CANDIDATES."
  (delete-dups (mapcar #'substring-no-properties candidates)))

(defun nucleo-completion--combining-mark-at-p (candidate index)
  "Return non-nil if CANDIDATE has a Unicode combining mark at INDEX."
  (and (< index (length candidate))
       (> (aref candidate index) 127)
       (memq (get-char-code-property (aref candidate index) 'general-category)
             '(Mn Mc Me))))

(defconst nucleo-completion--operator-regexp
  (rx (or (seq (or bos " ") (any "!^'"))
          (seq "$" (or eos " "))))
  "Operators that can change the meaning of text inserted by TAB.")

(defun nucleo-completion--common-prefix-matches-p
    (common pattern candidates allow-native-scan)
  "Check COMMON against PATTERN and as the next query for CANDIDATES.
ALLOW-NATIVE-SCAN is nil during interrupted completion and Lisp fallback."
  (let ((native (or allow-native-scan (nucleo-completion--native-matcher-p)))
        (end (length common)))
    (cond
     ((nucleo-completion--flex-nospace-p common) nil)
     ;; TAB inserts literal text, but the next scan would parse operators.
     ((and native (string-match-p nucleo-completion--operator-regexp common)) nil)
     ;; Emacs can end a prefix between a kana and its voicing mark.
     ((cl-some (lambda (candidate) (nucleo-completion--combining-mark-at-p candidate end))
               candidates)
      nil)
     ;; An operator or normalization on either side needs the same matcher
     ;; as the original scan.  Never restart it after an interruption.
     ((and native
           (or (and completion-ignore-case
                    (not (eq (current-case-table) (standard-case-table))))
               (string-match-p "[^[:ascii:]]" pattern)
               (string-match-p "[^[:ascii:]]" common)
               (cl-some #'nucleo-completion--pattern-constraint-p
                        (nucleo-completion--terms pattern))))
      (and allow-native-scan
           (car (nucleo-completion--filter-completions
                 "" pattern (list common) t
                 (nucleo-completion--expanded-regexp-p pattern) 0 nil))))
     (t
      (or (string-prefix-p pattern common completion-ignore-case)
          (let ((case-fold-search completion-ignore-case))
            (nucleo-completion--regexp-match-p
             (nucleo-completion--term-regexp-groups pattern) common)))))))

(defun nucleo-completion--native-case-prefix (raw candidates allow-native-scan)
  "Keep the folded prefix RAW only if Nucleo still matches all CANDIDATES.
Emacs can know Unicode case pairs that Nucleo does not.  ASCII folding
is shared, so only a longer Unicode prefix needs a scan.  Never start
one during interrupted completion when ALLOW-NATIVE-SCAN is nil."
  (let ((ascii-prefix (with-case-table ascii-case-table
                        (try-completion "" candidates))))
    (if (or (equal raw ascii-prefix)
            (and allow-native-scan
                 (nucleo-completion--unicode-string-p raw)
                 (= (length candidates)
                    (length (car (nucleo-completion--module-completion-results
                                  "" raw candidates nil 0 nil))))))
        raw
      ascii-prefix)))

(defun nucleo-completion--possible-emoji-prefix-p (text end)
  "Return non-nil if TEXT up to END might end inside an emoji.
A modifier such as a skin tone can follow the character that owns
the composition rule, so check the whole trailing non-ASCII run."
  (cl-loop for i downfrom (1- end) to 0
           for char = (aref text i)
           while (> char 127)
           thereis (aref composition-function-table char)))

(defun nucleo-completion--whole-emoji-prefix (common candidates)
  "Trim a partial emoji from COMMON shared by CANDIDATES.
Use Emacs's forward composition rules directly.  Display-based glyph
splitting depends on the current window and font and can miss emoji
in undisplayed buffers.  A complete emoji may be shared by every row."
  (let ((end (length common))
        (start 0)
        (case-fold-search nil))
    (save-match-data
      (while (and (< start end)
                  (setq start (string-match "[^[:ascii:]]" common start)))
        (let ((next (1+ start)))
          ;; Check all rows: a base emoji in one may have a skin tone in another.
          (dolist (rule (aref composition-function-table (aref common start)))
            (when (and (zerop (aref rule 1)) (stringp (aref rule 0)))
              (dolist (candidate candidates)
                (when (eq start (string-match (aref rule 0) candidate start))
                  (setq next (max next (match-end 0)))))))
          (when (> next end)
            (setq end start))
          (setq start next))))
    (if (= end (length common)) common (substring common 0 end))))

(defun nucleo-completion--check-file-spelling-p (pattern table prefix suffix)
  "Whether PATTERN needs the original file candidates from TABLE.
Between PREFIX and a following slash in SUFFIX, an exact directory
lets TAB advance even when a longer sibling also matches.
Flex drops ignored names before checking exactness.  A directory can
match an ignored extension even before its slash has been typed."
  (and (nucleo-completion--file-completion-p table)
       (or completion-ignore-case
           (member pattern '("." ".."))
           (nucleo-completion--intermediate-directory-p prefix suffix table)
           (let ((directory (concat pattern "/")))
             (cl-some (lambda (extension)
                        (string-suffix-p extension
                                         (if (directory-name-p extension) directory pattern)
                                         case-fold-search))
                      completion-ignored-extensions)))))

(defun nucleo-completion--exact-file-spelling (pattern candidates)
  "Find PATTERN's spelling among CANDIDATES, ignoring directory markers.
Prefer a literal match.  Return :ambiguous for several case variants
without a literal match, or nil if no spelling matches."
  (let (spelling ambiguous)
    (cl-loop for candidate in candidates
             for name = (string-remove-suffix "/" candidate)
             when (string= pattern name) return pattern
             when (and completion-ignore-case (string-equal-ignore-case pattern name))
             do (if (and spelling (not (string= spelling name)))
                    ;; A later candidate may still match literally.
                    (setq ambiguous t)
                  (setq spelling (substring-no-properties name)))
             finally return (if ambiguous :ambiguous spelling))))

(defun nucleo-completion--insert-field (prefix text suffix table &optional original)
  "Join TEXT to PREFIX and SUFFIX for TABLE, returning the new input and point.
For a unique candidate, ORIGINAL enables the exact-match return value t."
  ;; Both a directory candidate and a common prefix can include the slash
  ;; already after the field.  Move past it even if the text stays the same.
  (let* ((merge-slash (and (string-prefix-p "/" suffix)
                           (nucleo-completion--directory-completion-p text table)))
         (completion (concat prefix text (if merge-slash (substring suffix 1) suffix))))
    (if (and (not merge-slash) (equal completion original))
        t
      (cons completion (+ (length prefix) (length text))))))

(defun nucleo-completion--try-result
    (string point prefix pattern suffix candidates table pred &optional module-p)
  "Return a `try-completion' result from filtered CANDIDATES.
TABLE and PRED allow the completion table to finalize the result.
STRING and POINT are the original completion input.  PREFIX and
SUFFIX are outside the completion field.  PATTERN is the full
completion field text used for filtering.  MODULE-P allows native
operator and normalization checks outside interrupted completion.
When multiple candidates exist but their common prefix does not
extend PATTERN, return STRING unchanged at POINT to indicate that
matches exist."
  (let* ((exact (and (or (cdr candidates) (member pattern '("." "..")))
                     (nucleo-completion--check-file-spelling-p pattern table prefix suffix)
                     (nucleo-completion--exact-file-spelling pattern candidates)))
         ;; Ignore extensions only for insertion, and never discard an
         ;; exact field in favor of a longer name.
         (plain-candidates
          (unless exact
            (nucleo-completion--plain-unique-candidates
             (nucleo-completion--insertion-candidates candidates)))))
    (cond
     ((eq exact :ambiguous)
      ;; Do not enter the next path component until a directory is chosen.
      (cons string (if (string-prefix-p "/" suffix) point
                     (+ (length prefix) (length pattern)))))
     ;; Keep "." available for hidden names, but enter the parent on "..".
     ((and (equal exact "..") (member "../" candidates))
      (nucleo-completion--insert-field prefix "../" suffix table))
     (exact
      (cons (concat prefix exact suffix)
            (+ (length prefix) (length exact) (if (string-prefix-p "/" suffix) 1 0))))
     ((null plain-candidates) nil)
     ((null (cdr plain-candidates))
      (let* ((name (car plain-candidates))
             (result (nucleo-completion--refine-try-result
                      (nucleo-completion--insert-field prefix name suffix table string)
                      string point table pred)))
        ;; Emacs strips text properties when inserting the completion.
        (when (and module-p (not non-essential)
                   nucleo-completion--saved-result (consp result)
                   (string-match-p nucleo-completion--operator-regexp name)
                   (equal (car result) (concat prefix name suffix)))
          (setf (nucleo-completion--result-literal-insertion
                 nucleo-completion--saved-result) (cons this-command name)))
        result))
     (t
      ;; Use standard case pairs to compute and refine the insertion.
      ;; Validate the original query in the buffer's own case table,
      ;; since mixed searches can rely on its additional case pairs.
      (let* ((native-case (and completion-ignore-case
                               (nucleo-completion--native-matcher-p)))
             (case-table (if native-case (standard-case-table) (current-case-table)))
             (fold-file-case (and completion-ignore-case
                                  (nucleo-completion--file-completion-p table)))
             ;; File names must share their spelling literally.
             (raw (with-case-table case-table
                    (let ((completion-ignore-case
                           (and completion-ignore-case (not fold-file-case))))
                      (try-completion "" plain-candidates))))
             (shared (if (and native-case (not fold-file-case) (stringp raw)
                              (> (length raw) (length pattern)))
                         (nucleo-completion--native-case-prefix raw plain-candidates module-p)
                       raw))
             (common (if (and (stringp shared)
                              (nucleo-completion--possible-emoji-prefix-p shared (length shared)))
                         (nucleo-completion--whole-emoji-prefix shared plain-candidates)
                       shared)))
        (if (and (stringp common)
                 (or (> (length common) (length pattern))
                     (and fold-file-case
                          (not (string= common pattern))
                          (with-case-table case-table
                            (string-equal-ignore-case common pattern))))
                 (nucleo-completion--common-prefix-matches-p
                  common pattern plain-candidates module-p))
            (let ((result (nucleo-completion--insert-field prefix common suffix table)))
              ;; Refinement could restore an unsafe case variant or partial emoji.
              (if (and (not fold-file-case) (equal raw common))
                  (with-case-table case-table
                    (nucleo-completion--refine-try-result result string point table pred))
                result))
          (cons string point)))))))

(defun nucleo-completion--rank-completions
    (prefix pattern table pred module-p expanded-regexp-p
            &optional highlight-limit need-full-scores)
  "Rank PATTERN under PREFIX in TABLE with PRED and save it for reuse.
MODULE-P and EXPANDED-REGEXP-P select the matching strategy.
HIGHLIGHT-LIMIT and NEED-FULL-SCORES request display data.
Return (BASE-SIZE CANDIDATES TOP-INFO MAX-SCORE) for highlighting."
  (pcase-let* ((key (and nucleo-completion-query-history-mode
                         (nucleo-completion--make-query-key prefix pattern table pred)))
               (context (nucleo-completion--completion-context
                         table pred completion-regexp-list key))
               (`(,all . ,base-size)
                (nucleo-completion--initial-completion-data prefix table pred)))
    (nucleo-completion--invalidate-changed-prefix prefix)
    (let* ((choices (nucleo-completion--context-choices context))
           (previous nucleo-completion--saved-result)
           (inserted (and previous (nucleo-completion--result-literal-insertion previous)))
           ;; For a repeat, use the live row so table edits and PRED still apply.
           (literal (and (nucleo-completion--literal-insertion-p inserted pattern)
                         (nucleo-completion--completion-context-matches-p
                          (nucleo-completion--result-context previous)
                          table pred completion-regexp-list
                          (nucleo-completion--context-settings context))
                         (car (member pattern all))))
           (bundle (if literal
                       (list (list literal) nil nil)
                     (nucleo-completion--filter-completions
                      prefix pattern all module-p expanded-regexp-p
                      (or highlight-limit 0) need-full-scores)))
           ;; Full scores are already attached to their rows.  Read the
           ;; original maximum before changing the display order.
           (scores (nucleo-completion--bundle-full-scores bundle))
           (top-info (nucleo-completion--bundle-top-info bundle))
           (max-score (if (and module-p expanded-regexp-p need-full-scores (null scores))
                          'regexp-only
                        (nucleo-completion--max-score top-info scores)))
           (ranked (nucleo-completion--bundle-candidates bundle))
           (matches (nucleo-completion--promote-choices choices ranked (and key pattern))))
      ;; A literal match and learned rows can move into the highlight
      ;; window.  Fetch missing indices together, keeping the original max.
      (when (and module-p (not (eq matches ranked)) (> (or highlight-limit 0) 0))
        (when-let* ((missing (cl-loop for row in matches
                                      repeat (min highlight-limit (1+ (length choices)))
                                      unless (assoc row top-info) collect row))
                    (extra (nucleo-completion--module-completion-results
                            prefix pattern missing nil (length missing) nil)))
          (setq top-info (append (nucleo-completion--bundle-top-info extra) top-info))))
      (if matches
          (nucleo-completion--record-current-result
           prefix pattern matches context base-size top-info
           (and literal inserted))
        (nucleo-completion--reset-completion-state))
      (list base-size matches top-info max-score))))

(defun nucleo-completion--flex-splits-mark-p (text start point candidates)
  "Check whether Flex left POINT before a mark in CANDIDATES.
The field in TEXT starts at START.  Flex can omit intervening text
and append a shared suffix, so POINT need not be a candidate offset."
  (let ((case-fold-search completion-ignore-case)
        (before (substring text start point))
        (boundary (rx (literal (substring text (1- point) point)) (not ascii))))
    (cl-loop for row in candidates
             for candidate = (or (get-text-property 0 'completion--unquoted row) row)
             thereis
             (cl-loop with pos = (1- (length before))
                      while (and (< pos (length candidate))
                                 (setq pos (string-match-p boundary candidate pos)))
                      do (setq pos (1+ pos))
                      thereis (and (nucleo-completion--combining-mark-at-p candidate pos)
                                   (nucleo-completion--subsequence-p
                                    before (substring candidate 0 pos)))))))

(defun nucleo-completion--try-completion-1 (string table pred point)
  "Implement `nucleo-completion-try-completion' for STRING.
TABLE, PRED, and POINT follow `completion-try-completion' semantics."
  (pcase-let ((`(,point ,prefix ,suffix ,pattern ,pred)
               (nucleo-completion--field-state string table pred point)))
    (cond
     ((nucleo-completion--flex-nospace-p pattern)
      (nucleo-completion--reset-completion-state))
     ;; Icomplete asks again using its single sorted match as the table.
     ;; Re-ranking it would discard the original source and reparse the name.
     ((and non-essential (eq table completion-all-sorted-completions)
           (not pred) (equal string (car-safe table)) (null (cdr table)))
      t)
     ((string-empty-p pattern)
      (nucleo-completion--reset-completion-state)
      (let* ((module-p (nucleo-completion--native-matcher-p))
             (result
              (if (nucleo-completion--file-completion-p table)
                  (let ((candidates (car (nucleo-completion--initial-completion-data
                                          prefix table pred))))
                    (nucleo-completion--try-result
                     string point prefix pattern suffix candidates table pred module-p))
                (nucleo-completion--refine-try-result
                 (completion-flex-try-completion string table pred point)
                 string point table pred))))
        ;; Empty fields bypass ranking, so there is no saved result to
        ;; carry an operator name across TABs.  Recheck it against the
        ;; live table on repeat, just like a name inserted after filtering.
        (when (and module-p (not non-essential) (consp result)
                   (> (cdr result) (length prefix))
                   (string-prefix-p prefix (car result)))
          (let ((name (substring-no-properties (car result) (length prefix) (cdr result))))
            (when (string-match-p nucleo-completion--operator-regexp name)
              (nucleo-completion--record-current-result
               prefix pattern (list name)
               (nucleo-completion--completion-context table pred completion-regexp-list)
               nil nil (cons this-command name)))))
        result))
     (t
      ;; Even plain ASCII can match accented candidates through Nucleo's
      ;; normalization.  Flex alone can miss those alternatives.
      (let* ((nucleo-completion--pass-cache (nucleo-completion--make-pass-cache pattern))
             (module-p (nucleo-completion--native-matcher-p))
             (expanded (nucleo-completion--expanded-regexp-p pattern))
             flex-candidates
             (flex-result
              ;; Flex treats separators literally and can insert a space
              ;; even when the next query would reject it.
              (unless (or module-p expanded (bound-and-true-p completion-flex-nospace)
                          (nucleo-completion--check-file-spelling-p pattern table prefix suffix)
                          (nucleo-completion--contains-whitespace-p pattern))
                ;; Long terms can exceed Emacs's regexp size limit.
                (ignore-error invalid-regexp
                  (completion-flex-try-completion
                   string
                   (lambda (input predicate action)
                     (let ((rows (complete-with-action action table input predicate)))
                       (when (eq action t) (setq flex-candidates rows))
                       rows))
                   pred point)))))
        (if (and flex-result
                 (not (and (consp flex-result)
                           (> (cdr flex-result) (length prefix))
                           (or (nucleo-completion--possible-emoji-prefix-p
                                (car flex-result) (cdr flex-result))
                               (nucleo-completion--flex-splits-mark-p
                                (car flex-result) (length prefix) (cdr flex-result)
                                flex-candidates)))))
            (progn
              (nucleo-completion--reset-completion-state t)
              (nucleo-completion--refine-try-result flex-result string point table pred))
          (pcase-let ((`(,_ ,matches . ,_)
                       (nucleo-completion--rank-completions
                        prefix pattern table pred module-p expanded)))
            (when matches
              (nucleo-completion--try-result
               string point prefix pattern suffix matches table pred module-p)))))))))

(defun nucleo-completion--try-completion-interrupted-result
    (string table pred point)
  "Try completing STRING in TABLE with PRED at POINT after interruption."
  (when-let* ((result nucleo-completion--saved-result)
              ((nucleo-completion--insertion-snapshot-matches-p result table)))
    (pcase-let ((`(,point ,prefix ,suffix ,pattern ,pred)
                 (nucleo-completion--field-state string table pred point)))
      (let ((nucleo-completion--pass-cache (nucleo-completion--make-pass-cache pattern)))
        (when-let* ((candidates (nucleo-completion--interrupted-candidates
                                 result prefix pattern table pred)))
          (nucleo-completion--try-result
           string point prefix pattern suffix candidates table pred))))))

(defun nucleo-completion--all-completions-interrupted-result
    (string table pred point)
  "List completions of STRING in TABLE with PRED at POINT after interruption."
  (when-let* ((result nucleo-completion--saved-result))
    (pcase-let ((`(,_point ,prefix ,_suffix ,pattern ,pred)
                 (nucleo-completion--field-state string table pred point)))
      (let ((nucleo-completion--pass-cache (nucleo-completion--make-pass-cache pattern)))
        (when-let* ((candidates (nucleo-completion--interrupted-candidates
                                 result prefix pattern table pred)))
          (let ((lazy-hilit-p (bound-and-true-p completion-lazy-hilit))
                (top-info
                 (when (string= pattern (nucleo-completion--result-pattern result))
                   (nucleo-completion--result-top-info result))))
            ;; Unchanged queries skip filtering, so prime the callback's
            ;; expansion cache before the frontend starts drawing rows.
            (when (and lazy-hilit-p (nucleo-completion--regexp-expanders))
              (mapc #'nucleo-completion--regexp-function-regexps
                    (nucleo-completion--terms pattern)))
            (nucleo-completion--highlight-completions
             pattern candidates top-info nil (nucleo-completion--highlight-limit)
             lazy-hilit-p t))
          (nucleo-completion--with-base-size
           prefix candidates (nucleo-completion--result-base-size result)))))))

;;;###autoload
(defun nucleo-completion-try-completion (string table pred point)
  "Try completing STRING in TABLE with the Nucleo completion style.
PRED and POINT follow `completion-try-completion' semantics."
  (let* ((request 'try)
         (completion
          (nucleo-completion--interruptible
              (nucleo-completion--try-completion-1 string table pred point)
            (progn
              (setq request 'interrupted-try)
              (nucleo-completion--try-completion-interrupted-result string table pred point)))))
    (nucleo-completion--capture-region-query request string table completion)))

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
  (pcase-let* ((module-p (nucleo-completion--native-matcher-p))
               (expanded (nucleo-completion--expanded-regexp-p pattern))
               (limit (nucleo-completion--highlight-limit))
               (lazy (bound-and-true-p completion-lazy-hilit))
               (full-scores (and lazy nucleo-completion-highlight-score-bands))
               (`(,base-size ,all ,top-info ,max-score)
                (nucleo-completion--rank-completions
                 prefix pattern table pred module-p expanded limit full-scores)))
    (when all
      (nucleo-completion--highlight-completions
       pattern all top-info max-score
       limit lazy))
    (nucleo-completion--restore-minibuffer-highlight pattern all lazy)
    (nucleo-completion--with-base-size prefix all base-size)))

(defun nucleo-completion--all-completions-1 (string table &optional pred point)
  "Get Nucleo completions of STRING in TABLE.
See `completion-all-completions' for the semantics of PRED and POINT."
  (pcase-let ((`(,_point ,prefix ,_suffix ,pattern ,pred)
               (nucleo-completion--field-state string table pred point)))
    (cond
     ((nucleo-completion--flex-nospace-p pattern)
      (nucleo-completion--reset-completion-state))
     ((string= pattern "")
      (nucleo-completion--all-completions-empty-pattern prefix table pred))
     (t
      (let ((nucleo-completion--pass-cache (nucleo-completion--make-pass-cache pattern)))
        (nucleo-completion--all-completions-filtered
         prefix pattern table pred))))))

;;;###autoload
(defun nucleo-completion-all-completions (string table &optional pred point)
  "Get Nucleo completions of STRING in TABLE.
PRED and POINT follow `completion-all-completions' semantics.
Wrap filtering with `while-no-input' so interactive typing can
interrupt expensive scoring."
  (nucleo-completion--capture-region-query
   'list string table
   (nucleo-completion--interruptible
       (nucleo-completion--all-completions-1 string table pred point)
     (nucleo-completion--all-completions-interrupted-result string table pred point))))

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
  (dolist (feature '(nucleo-completion-query-history
                     nucleo-completion-corfu
                     nucleo-completion-state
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

;;;###autoload
(defun nucleo-completion-diagnose ()
  "Show the current buffer's completion settings and Rust module status.
List candidate paths and errors from the last load attempt without
retrying installation or loading another module."
  (interactive)
  (let* ((source (current-buffer))
         (supported (nucleo-completion--dynamic-modules-supported-p))
         (loaded (featurep 'nucleo-completion-module))
         (version (and loaded (fboundp 'nucleo-completion-module-version)
                       (ignore-errors (nucleo-completion-module-version))))
         (nucleo-completion--module-version-warning-shown t)
         (ready (nucleo-completion--module-ready-p)))
    (with-help-window "*Nucleo Completion Diagnostics*"
      (with-current-buffer source
        (princ (format "Nucleo Completion in %s\n\n" (buffer-name)))
        (cl-flet ((row (label value) (princ (format "%-23s%s\n" label value))))
          (row "Emacs version" emacs-version)
          (row "Dynamic modules" (if supported "Supported" "Unsupported"))
          (row "Required version" nucleo-completion-required-module-version)
          (row "Loaded version" (or version (if loaded "Unknown" "Not loaded")))
          (when loaded
            (row "Loaded file" (or nucleo-completion--loaded-module-file "Unknown")))
          (row "Matcher" (if ready "Rust" "Lisp fallback"))
          (row "Configured languages"
               (if nucleo-completion-languages
                   (mapconcat #'symbol-name nucleo-completion-languages ", ")
                 "None"))
          (row "Query history" (if nucleo-completion-query-history-mode "Enabled" "Disabled"))
          (row "Corfu" (if (bound-and-true-p corfu-mode) "Enabled" "Disabled"))
          (row "Nucleo Isearch mode"
               (if (bound-and-true-p nucleo-completion-isearch-mode) "Enabled" "Disabled")))
        (princ "\nModule search paths\n")
        (dolist (file (or (nucleo-completion--module-candidates) '("None")))
          (princ (format "  %s\n" file)))
        (princ "\nLoad errors\n")
        (if nucleo-completion-module-load-errors
            (pcase-dolist (`(,file . ,reason) nucleo-completion-module-load-errors)
              (princ (format "  %s: %s\n" file reason)))
          (princ "  None\n"))
        (unless ready
          (princ (cond
                  ((not supported) "\nUse an Emacs build with dynamic module support.\n")
                  (nucleo-completion-module-file
                   "\nCheck nucleo-completion-module-file or set it to nil for automatic discovery.\n")
                  (t "\nRun M-x nucleo-completion-install-module to install the matching release.\n")))
          (when loaded
            (princ "Restart Emacs to replace the incompatible module.\n")))))))

(defvar nucleo-completion--module-install-prompted nil
  "Non-nil after an automatic module install prompt has been considered.")

(defun nucleo-completion--maybe-prompt-module-install ()
  "Prompt once to install the Rust module according to user policy."
  (when (and (eq nucleo-completion-module-install-policy 'prompt)
             (not nucleo-completion-module-file)
             (not nucleo-completion--module-install-prompted)
             (not noninteractive)
             (not (memq this-command '(nucleo-completion-install-module
                                       nucleo-completion-ensure-module
                                       nucleo-completion-diagnose)))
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
