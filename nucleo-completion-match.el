;;; nucleo-completion-match.el --- Build and evaluate Nucleo match groups  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Share fuzzy and language match groups between Lisp and Rust scans.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nucleo-completion-core)
(require 'nucleo-completion-language)

(defun nucleo-completion--term-fuzzy-regexp (term)
  "Return a fuzzy subsequence regexp for the native scan of TERM."
  (concat "\\`"
          (mapconcat
           (lambda (ch)
             ;; `rx' can emit [^z-a] for anything, which Rust rejects.
             (rx (* (or (regexp ".") "\n")) (literal (char-to-string ch))))
           term "")))

(defun nucleo-completion--subsequence-p (term candidate)
  "Return non-nil if TERM occurs in order in CANDIDATE.
Honor `case-fold-search'.  Taking the first match for each character
leaves the longest possible suffix and avoids regexp backtracking."
  (let ((matched 0)
        (index 0))
    (while (and (< matched (length term)) (< index (length candidate)))
      (when (char-equal (aref term matched) (aref candidate index))
        (setq matched (1+ matched)))
      (setq index (1+ index)))
    (= matched (length term))))

(defun nucleo-completion--term-regexp-groups (needle)
  "Return Lisp match alternatives for each term in NEEDLE.
Use a tagged term for fuzzy matching so only explicit regexp
expanders run through the Emacs regexp engine."
  (let ((expanders (nucleo-completion--regexp-expanders)))
    (cl-loop for term in (nucleo-completion--terms needle)
             collect (cons (cons 'subsequence term)
                           (and expanders
                                (nucleo-completion--regexp-function-regexps term))))))

(declare-function nucleo-completion-grapheme-heads "ext:nucleo-completion-module"
                  (text offsets))

(defun nucleo-completion--scrub-non-unicode-string (string)
  "Return STRING with non-Unicode characters removed.
Returns STRING itself when no character needs to be removed so
the caller can detect untouched candidates with `eq'."
  (if (nucleo-completion--unicode-string-p string)
      string
    (cl-remove-if-not #'nucleo-completion--unicode-scalar-p string)))

(defun nucleo-completion--case-matching-heads (text)
  "Use Nucleo's grapheme heads for Emacs case alternatives in TEXT.
A case alternative must not match inside a joined emoji or match
the unvoiced base of a decomposed kana."
  (if (string-match-p "[^[:ascii:]]" text)
      (car (nucleo-completion-grapheme-heads
            (nucleo-completion--scrub-non-unicode-string text) nil))
    text))

(defun nucleo-completion--folded-fuzzy (term equivalents)
  "Encode Emacs case EQUIVALENTS for each character of fuzzy TERM."
  (cons 'nucleo-completion--folded-fuzzy
        (cl-loop for character across (nucleo-completion--case-matching-heads term)
                 collect (let ((members (list character))
                               (next (aref equivalents character)))
                           (while (and (characterp next)
                                       (not (memq next members)))
                             (push next members)
                             (setq next (aref equivalents next)))
                           (apply #'string members)))))

(defun nucleo-completion--mixed-pattern-groups (terms compiled-only)
  "Build native alternatives for TERMS without losing Nucleo syntax.
When COMPILED-ONLY is non-nil, return nil for string regexps that
would need to be compiled for a small candidate list.
Fuzzy misses must match every term and use at least one expansion.
Reuse the same expansion objects so Rust can cache their results."
  (let ((equivalents (and completion-ignore-case
                          (char-table-extra-slot (current-case-table) 2)))
        groups expansions)
    (when (or (not completion-ignore-case) (char-table-p equivalents))
      ;; Try longer terms before common short ones such as "txt".  Only
      ;; the rejection order changes.  The original query still determines
      ;; scores and highlight positions.
      (dolist (term (sort (copy-sequence terms)
                          (lambda (a b) (> (length a) (length b)))))
        (let* ((expanded (nucleo-completion--regexp-function-regexps term))
               (alternatives expanded))
          (when (and equivalents (not (nucleo-completion--pattern-constraint-p term)))
            (push (nucleo-completion--folded-fuzzy term equivalents) alternatives))
          (push (cons (cons 'nucleo-completion--pattern term) alternatives) groups)
          (when expanded (push expanded expansions))))
      (let ((matchers (apply #'append (nreverse expansions))))
        (when (and matchers (or (not compiled-only) (cl-every #'user-ptrp matchers)))
          (append (nreverse groups) (list matchers)))))))

(defun nucleo-completion--regexp-only-regexp-groups (needle fuzzy-matcher)
  "Return match groups for NEEDLE that require an expansion match.
Each term can match fuzzily or through an expansion.  The module
has already scored purely fuzzy matches, so require a candidate
to also match at least one expansion.  FUZZY-MATCHER converts a
term to a matcher for the target scan, or is nil after per-term verification."
  (let* ((terms (nucleo-completion--terms needle))
         (expansions (mapcar #'nucleo-completion--regexp-function-regexps terms))
         (expanded (delq nil (copy-sequence expansions)))
         (multiple-expanded (cdr expanded)))
    ;; After the per-term scan only the expansion requirement remains.
    ;; Rechecking with subsequences here would lose normalized matches.
    (if (null fuzzy-matcher)
        (list (apply #'append expanded))
      (append (when multiple-expanded
                (list (apply #'append expanded)))
              (cl-mapcar (lambda (term alternatives)
                           (if (and alternatives (not multiple-expanded))
                               alternatives
                             (cons (funcall fuzzy-matcher term)
                                   alternatives)))
                         terms expansions)))))

(defun nucleo-completion--native-regexp-groups (needle &optional verified)
  "Build native groups for NEEDLE, omitting fuzzy checks when VERIFIED."
  (let ((equivalents (and completion-ignore-case
                          (char-table-extra-slot (current-case-table) 2))))
    (when (or (not completion-ignore-case) (char-table-p equivalents))
      (nucleo-completion--regexp-only-regexp-groups
       needle (unless verified
                (if equivalents
                    (lambda (term) (nucleo-completion--folded-fuzzy term equivalents))
                  #'nucleo-completion--term-fuzzy-regexp))))))

(defun nucleo-completion--regexp-match-p (regexp-groups candidate)
  "Return non-nil if CANDIDATE matches REGEXP-GROUPS."
  (cl-loop for alternatives in regexp-groups
           always (cl-loop for matcher in alternatives
                           thereis
                           (cond
                            ((eq (car-safe matcher) 'subsequence)
                             (nucleo-completion--subsequence-p (cdr matcher) candidate))
                            ((stringp matcher) (string-match-p matcher candidate))
                            (t (nucleo-completion--language-match matcher candidate 0))))))

(defun nucleo-completion--regexp-filter (needle candidates)
  "Filter CANDIDATES against NEEDLE with fuzzy and configured regexp matchers."
  (let ((case-fold-search completion-ignore-case)
        (regexp-groups (nucleo-completion--term-regexp-groups needle)))
    (cl-loop for candidate in candidates
             when (nucleo-completion--regexp-match-p
                   regexp-groups candidate)
             collect candidate)))

(defun nucleo-completion--regexp-only-candidates
    (needle scorable module-candidates &optional verified)
  "Rank SCORABLE matches for NEEDLE expansions absent from MODULE-CANDIDATES.
VERIFIED means every candidate already matched all individual terms."
  (when (< (length module-candidates) (length scorable))
    (let ((seen (make-hash-table :test #'equal))
          (case-fold-search completion-ignore-case)
          (groups (nucleo-completion--regexp-only-regexp-groups
                   needle (unless verified (lambda (term) (cons 'subsequence term))))))
      (dolist (candidate module-candidates)
        (puthash candidate t seen))
      (nucleo-completion--order-regexp-only-language-matches
       needle
       (cl-loop for candidate in scorable
                unless (gethash candidate seen)
                when (nucleo-completion--regexp-match-p groups candidate)
                collect candidate)))))

(provide 'nucleo-completion-match)
;;; nucleo-completion-match.el ends here
