;;; nucleo-completion-filter.el --- Filter Nucleo completion candidates  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Build match groups and filter candidates with Rust or Emacs Lisp.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nucleo-completion-loader)
(require 'nucleo-completion-core)
(require 'nucleo-completion-language)
(require 'nucleo-completion-match)
(require 'nucleo-completion-ranking)
(require 'nucleo-completion-native)

(defun nucleo-completion--fallback-filter
    (needle candidates &optional prefix)
  "Filter CANDIDATES against NEEDLE and sort fallback ties.
PREFIX is used to interpret minibuffer history entries.  The
fallback does not compute scores, so every filtered candidate is
treated as equal-scoring for tie sorting."
  (nucleo-completion--fallback-sort
   (nucleo-completion--regexp-filter needle candidates)
   prefix))

(defun nucleo-completion--module-filter (needle candidates ignore-case)
  "Filter and sort CANDIDATES against NEEDLE with the Rust module.
Honor IGNORE-CASE."
  (let ((completion-ignore-case ignore-case))
    (car (nucleo-completion--module-completion-results
          "" needle candidates nil 0 nil))))

(defun nucleo-completion--module-filter-with-scores
    (needle candidates ignore-case)
  "Filter CANDIDATES against NEEDLE with the Rust module and keep scores.
Honor IGNORE-CASE.  The result is an alist of (CANDIDATE . SCORE)."
  (let ((completion-ignore-case ignore-case))
    (pcase-let ((`(,cands ,_bundle ,_top-info ,scores)
                 (nucleo-completion--module-completion-results
                  "" needle candidates nil 0 t)))
      (nucleo-completion--candidates-with-scores cands scores))))

(defun nucleo-completion--common-literal-p (term candidates)
  "Return non-nil if all CANDIDATES already contain plain TERM.
For example, a shared file extension cannot narrow the list.  Only
accept printable ASCII starting at a known grapheme boundary, since
Nucleo matches the first character of each grapheme."
  (and (not (nucleo-completion--pattern-constraint-p term))
       (let ((case-fold-search nil))
         (not (string-match-p "[^!-~]" term)))
       (cl-loop for candidate in candidates
                for start = (string-search term candidate)
                always (and start (or (zerop start)
                                      (< (aref candidate (1- start)) 128))))))

(defun nucleo-completion--mixed-term-candidates (terms candidates)
  "Keep CANDIDATES matching every term in TERMS, in source order.
A language match can supply one term while Nucleo normalizes another.
Skip terms that cannot narrow the list.  The final full-pattern scan
still uses all terms for ranking and highlighting."
  (let ((nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically nil)
        (nucleo-completion-sort-ties-by-history nil)
        (case-fold-search completion-ignore-case)
        (matches (make-hash-table :test #'equal)))
    (while (and candidates terms)
      (let ((term (pop terms)))
        (unless (nucleo-completion--common-literal-p term candidates)
          (let* ((fold-case (and completion-ignore-case
                                 (not (nucleo-completion--pattern-constraint-p term))))
                 (expanded (nucleo-completion--regexp-function-regexps term))
                 (hits (car (nucleo-completion--module-completion-results
                             "" term candidates expanded 0 nil))))
            (clrhash matches)
            (dolist (hit hits)
              (puthash hit t matches))
            (setq candidates
                  (cl-loop for candidate in candidates
                           when (or (gethash candidate matches)
                                    ;; Custom Emacs case pairs are unknown to Rust.
                                    (and fold-case
                                         (nucleo-completion--subsequence-p
                                          term candidate)))
                           collect candidate))))))
    candidates))

(defun nucleo-completion--filter-completions
    (prefix needle all module-p expanded-regexp-p
            highlight-limit need-full-scores)
  "Return filtered completion data for NEEDLE and ALL.
PREFIX is used to interpret minibuffer history entries.  MODULE-P
selects the Rust module path.  EXPANDED-REGEXP-P, HIGHLIGHT-LIMIT,
and NEED-FULL-SCORES are passed through when the module path is used.
The return value has the shape (ALL BUNDLE TOP-INFO FULL-SCORES)."
  (cond
   ((or (null all) (string= needle ""))
    (list all nil nil nil))
   (module-p
    (let* ((terms (and expanded-regexp-p (nucleo-completion--terms needle)))
           ;; The grouped subsequence scan is sufficient for plain ASCII.
           (mixed (and (cdr terms)
                       (or (cl-some #'nucleo-completion--pattern-constraint-p terms)
                           (cl-some (lambda (candidate)
                                      (string-match-p "[^[:ascii:]]" candidate))
                                    all))))
           ;; Choose the scan once, before the first term narrows the table.
           (threshold nucleo-completion--native-regexp-minimum-candidates)
           (nucleo-completion--native-regexp-minimum-candidates
            (if (and mixed (length> all (1- threshold))) 1 threshold))
           (native (and mixed nucleo-completion--native-pattern-groups
                        (nucleo-completion--native-completion-results
                         prefix needle all expanded-regexp-p highlight-limit
                         need-full-scores terms))))
      (if (consp native)
          native
        (let ((matches (if mixed (nucleo-completion--mixed-term-candidates terms all) all))
              (nucleo-completion--verified-mixed-terms (and mixed terms)))
          (nucleo-completion--module-completion-results
           prefix needle matches expanded-regexp-p highlight-limit need-full-scores)))))
   (t
    (list (nucleo-completion--fallback-filter needle all prefix)
          nil nil nil))))

(provide 'nucleo-completion-filter)
;;; nucleo-completion-filter.el ends here
