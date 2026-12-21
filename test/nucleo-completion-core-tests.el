;;; nucleo-completion-core-tests.el --- Term parsing tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-terms-test ()
  (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () nil)))
    (should (equal (nucleo-completion--terms "  foo\tbar  baz\n")
                   '("foo" "bar" "baz"))))
  (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t)))
    (should (equal (nucleo-completion--terms "  foo\tbar  baz\n foo\\ bar")
                   '("foo\tbar" "baz\n" "foo\\ bar"))))
  (should (equal (nucleo-completion--terms "   ") nil)))

(ert-deftest nucleo-completion-pass-cache-keeps-matchers-distinct-test ()
  "The same input can be a split query, an expansion and a whole word."
  (let ((nucleo-completion--pass-cache (make-hash-table :test #'equal))
        (nucleo-completion-regexp-functions (list (lambda (_) "日本"))))
    (should (equal (nucleo-completion--terms "nihon") '("nihon")))
    (should (equal (nucleo-completion--regexp-function-regexps "nihon") '("日本")))
    (should (nucleo-completion--exact-word-match-p "nihon" "go nihon"))
    (should-not (nucleo-completion--exact-word-match-p "nihon" "nihongo"))))

(ert-deftest nucleo-completion-flex-nospace-test ()
  (let ((completion-flex-nospace t)
        (completion-ignore-case nil)
        (table '("foo/bar" "bar/foo" "foobar")))
    (should-not (nucleo-completion-all-completions
                 "foo bar" table nil 7))
    (should-not (nucleo-completion-try-completion
                 "foo bar" table nil 7))))

(ert-deftest nucleo-completion-flex-nospace-rejects-whitespace-test ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (let ((completion-flex-nospace t))
      (dolist (input '("foo\tbar" "foo\nbar" "foo\rbar" "foo\u2003bar"))
        ;; A literal match would succeed if the separator went undetected.
        (should-not (nucleo-completion-all-completions
                     input (list input) nil (length input)))
        (should-not (nucleo-completion-try-completion
                     input (list input) nil (length input)))))))

(ert-deftest nucleo-completion-fallback-splits-whitespace-in-lisp-mode-test ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (let ((completion-flex-nospace nil)
            (table '("foo\nbar" "bar/foo")))
        (should (member "bar/foo" (nucleo-completion-all-completions
                                   "foo\nbar" table nil 7)))
        ;; Flex alone sees only the literal match and reports it as unique.
        (should (equal (nucleo-completion-try-completion "foo\nbar" table nil 7)
                       '("foo\nbar" . 7)))))))

(ert-deftest nucleo-completion-pattern-preserves-match-data-test ()
  "Splitting terms and exclusions must preserve the caller's match."
  (let ((completion-styles '(nucleo))
        (completion-flex-nospace nil)
        (nucleo-completion-regexp-functions '(regexp-quote))
        (table '("foobar" "foobaz")))
    (dolist (query (if (nucleo-completion--module-ready-p)
                       '("foo bar" "foo !baz")
                     '("foo bar")))
      (dolist (fn '(completion-all-completions completion-try-completion))
        (string-match "b" "abc")
        (let* ((result (funcall fn query table nil (length query)))
               (match (match-data)))
          (should result)
          (should (equal match '(1 2))))))))

(provide 'nucleo-completion-core-tests)
;;; nucleo-completion-core-tests.el ends here
