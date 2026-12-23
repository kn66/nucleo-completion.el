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

(defconst nucleo-completion--native-regexp-minimum-candidates 4096
  "Minimum table size worth compiling string regexps for a native scan.")

(defun nucleo-completion--mixed-term-candidates (terms candidates use-native-regexp)
  "Keep CANDIDATES matching every term in TERMS, in source order.
A language match can supply one term while Nucleo normalizes another.
USE-NATIVE-REGEXP follows the original table size even as matches narrow.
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
          (let* ((folded-term (and completion-ignore-case
                                   (not (nucleo-completion--pattern-constraint-p term))
                                   (nucleo-completion--compose-for-case-matching term)))
                 (expanded (nucleo-completion--regexp-function-regexps term))
                 (hits (car (nucleo-completion--module-completion-results
                             "" term candidates (and expanded 'expand) 0 nil
                             (and expanded use-native-regexp
                                  (nucleo-completion--native-regexp-groups term))))))
            (clrhash matches)
            (dolist (hit hits)
              (puthash hit t matches))
            (setq candidates
                  (cl-loop for candidate in candidates
                           when (or (gethash candidate matches)
                                    ;; Custom Emacs case pairs are unknown to Rust.
                                    (and folded-term
                                         (nucleo-completion--subsequence-p
                                          folded-term
                                          (nucleo-completion--compose-for-case-matching candidate))))
                           collect candidate))))))
    candidates))

(defun nucleo-completion--filter-completions
    (prefix needle all module-p expanded-regexp-p
            highlight-limit need-full-scores)
  "Return filtered completion data for NEEDLE and ALL.
PREFIX is used to interpret minibuffer history entries.  MODULE-P
selects the Rust module path.  EXPANDED-REGEXP-P enables additional
matchers.  HIGHLIGHT-LIMIT and NEED-FULL-SCORES select display data.
Return a (CANDIDATES TOP-INFO FULL-SCORES) bundle."
  (cond
   ((or (null all) (string= needle ""))
    (list all nil nil))
   (module-p
    (let* ((terms (and expanded-regexp-p (nucleo-completion--terms needle)))
           ;; Nucleo can normalize graphemes in the query even when
           ;; every candidate is ASCII.
           (mixed (and (cdr terms)
                       (or (string-match-p "[^[:ascii:]]" needle)
                           (cl-some #'nucleo-completion--pattern-constraint-p terms)
                           (cl-some (lambda (candidate)
                                      (string-match-p "[^[:ascii:]]" candidate))
                                    all))))
           (built-in (and expanded-regexp-p nucleo-completion-languages
                          (null nucleo-completion-regexp-functions)))
           (use-native-regexp
            (and built-in
                 (length> all (1- nucleo-completion--native-regexp-minimum-candidates))))
           (mixed-groups (and mixed built-in
                              (nucleo-completion--mixed-pattern-groups
                               terms (not use-native-regexp)))))
      (if (not mixed)
          (nucleo-completion--module-completion-results
           prefix needle all (and expanded-regexp-p 'expand) highlight-limit need-full-scores
           (and use-native-regexp (nucleo-completion--native-regexp-groups needle)))
        (or (and mixed-groups
                 (nucleo-completion--module-completion-results
                  prefix needle all 'mixed highlight-limit need-full-scores mixed-groups))
            (let ((matches (nucleo-completion--mixed-term-candidates
                            terms all use-native-regexp)))
              (nucleo-completion--module-completion-results
               prefix needle matches 'verified highlight-limit need-full-scores
               (and use-native-regexp matches
                    (nucleo-completion--native-regexp-groups needle t))))))))
   (t
    ;; Without native scores every match is tied.
    (list (nucleo-completion--fallback-sort
           (nucleo-completion--regexp-filter needle all) prefix)
          nil nil))))

(provide 'nucleo-completion-filter)
;;; nucleo-completion-filter.el ends here
