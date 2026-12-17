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

(defun nucleo-completion--subsequence-regexp (needle)
  "Return a fuzzy subsequence regexp for NEEDLE."
  (nucleo-completion--cached
   nucleo-completion--subsequence-regexp-cache
   needle
   (lambda () (nucleo-completion--subsequence-regexp-1 needle))))

(defun nucleo-completion--subsequence-regexp-1 (needle)
  "Return an uncached fuzzy subsequence regexp for NEEDLE."
  (mapconcat
   (lambda (ch)
     ;; `rx' can emit [^z-a] for anything, which Rust rejects.
     (rx (* (or (regexp ".") "\n")) (literal (char-to-string ch))))
   needle
   ""))

(defun nucleo-completion--term-fuzzy-regexp (term)
  "Return the fuzzy subsequence regexp for TERM."
  (concat "\\`" (nucleo-completion--subsequence-regexp term)))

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

(defun nucleo-completion--folded-fuzzy (term equivalents)
  "Encode Emacs case EQUIVALENTS for each character of fuzzy TERM."
  (cons 'nucleo-completion--folded-fuzzy
        (cl-loop for character across term
                 collect (let ((members (list character))
                               (next (aref equivalents character)))
                           (while (and (characterp next)
                                       (not (memq next members)))
                             (push next members)
                             (setq next (aref equivalents next)))
                           (apply #'string members)))))

(defvar nucleo-completion--verified-mixed-terms nil
  "Terms already checked by Nucleo before the final expansion scan.")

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

(defun nucleo-completion--regexp-only-regexp-groups (needle &optional fuzzy-matcher)
  "Return match groups for NEEDLE that require an expansion match.
Each term can match fuzzily or through an expansion.  The module
has already scored purely fuzzy matches, so require a candidate
to also match at least one expansion.  FUZZY-MATCHER converts a
term to a matcher for the target scan.  The native case-sensitive
scan accepts a fuzzy regexp by default."
  (let* ((fuzzy-matcher (or fuzzy-matcher #'nucleo-completion--term-fuzzy-regexp))
         (terms (nucleo-completion--terms needle))
         (expansions (mapcar #'nucleo-completion--regexp-function-regexps terms))
         (expanded (delq nil (copy-sequence expansions)))
         (multiple-expanded (cdr expanded)))
    ;; After the per-term scan only the expansion requirement remains.
    ;; Rechecking with subsequences here would lose normalized matches.
    (if (and nucleo-completion--verified-mixed-terms
             (equal terms nucleo-completion--verified-mixed-terms))
        (list (apply #'append expanded))
      (append (when multiple-expanded
                (list (apply #'append expanded)))
              (cl-mapcar (lambda (term alternatives)
                           (if (and alternatives (not multiple-expanded))
                               alternatives
                             (cons (funcall fuzzy-matcher term)
                                   alternatives)))
                         terms expansions)))))

(defun nucleo-completion--native-regexp-groups (needle)
  "Return groups for the native scan of NEEDLE with the current case settings."
  (if completion-ignore-case
      (let ((equivalents (char-table-extra-slot (current-case-table) 2)))
        (when (char-table-p equivalents)
          (nucleo-completion--regexp-only-regexp-groups
           needle (lambda (term)
                    (nucleo-completion--folded-fuzzy term equivalents)))))
    (nucleo-completion--regexp-only-regexp-groups needle)))

(defun nucleo-completion--regexp-match-p (regexp-groups candidate)
  "Return non-nil if CANDIDATE matches REGEXP-GROUPS."
  (let ((groups regexp-groups)
        (matched t))
    (while (and matched groups)
      (let ((regexps (car groups))
            group-matched)
        (while (and (not group-matched) regexps)
          (let ((matcher (car regexps)))
            (when (cond
                   ((eq (car-safe matcher) 'subsequence)
                    (nucleo-completion--subsequence-p (cdr matcher) candidate))
                   ((stringp matcher) (string-match-p matcher candidate))
                   (t (nucleo-completion--language-match matcher candidate 0)))
              (setq group-matched t)))
          (setq regexps (cdr regexps)))
        (setq matched group-matched
              groups (cdr groups))))
    matched))

(defun nucleo-completion--regexp-filter (needle candidates)
  "Filter CANDIDATES against NEEDLE with fuzzy and configured regexp matchers."
  (let ((case-fold-search completion-ignore-case)
        (regexp-groups (nucleo-completion--term-regexp-groups needle)))
    (cl-loop for candidate in candidates
             when (nucleo-completion--regexp-match-p
                   regexp-groups candidate)
             collect candidate)))

(defun nucleo-completion--at-least-as-many-candidates-p
    (candidates reference)
  "Return non-nil when CANDIDATES has at least as many items as REFERENCE."
  (let ((candidates candidates)
        (reference reference))
    (while (and candidates reference)
      (setq candidates (cdr candidates)
            reference (cdr reference)))
    (null reference)))

(defun nucleo-completion--regexp-only-candidates
    (needle scorable module-candidates)
  "Return SCORABLE candidates not in MODULE-CANDIDATES that match NEEDLE regexps."
  (unless (nucleo-completion--at-least-as-many-candidates-p
           module-candidates scorable)
    (let ((seen (and module-candidates (make-hash-table :test #'equal)))
          (case-fold-search completion-ignore-case)
          (groups (nucleo-completion--regexp-only-regexp-groups
                   needle (lambda (term) (cons 'subsequence term)))))
      (dolist (candidate module-candidates)
        (puthash candidate t seen))
      (cl-loop for candidate in scorable
               unless (and seen (gethash candidate seen))
               when (nucleo-completion--regexp-match-p groups candidate)
               collect candidate))))

(provide 'nucleo-completion-match)
;;; nucleo-completion-match.el ends here
