;;; nucleo-completion-match-tests.el --- Match group tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-subsequence-regexp-test ()
  (let ((case-fold-search nil)
        (regexp (nucleo-completion--term-fuzzy-regexp "f.b")))
    (should (string-match-p regexp "foo.bar"))
    (should-not (string-match-p regexp "foo-baz"))))

(ert-deftest nucleo-completion-subsequence-regexp-native-newline-test ()
  (skip-unless (fboundp 'nucleo-completion-scan))
  (let* ((regexp (nucleo-completion--term-fuzzy-regexp "f.b"))
         (bundle (nucleo-completion-scan
                  "unmatched" '("f\n.b" "f-b") nil nil nil 0 nil nil
                  (list (list regexp)) 'before nil)))
    (should (equal (car bundle) '("f\n.b")))))

(ert-deftest nucleo-completion-fallback-independent-terms-test ()
  (let ((completion-regexp-list '("keep"))
        (nucleo-completion-regexp-functions
         (list (lambda (term) (when (equal term "nihon") "日本")))))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "nihon fb" '("f-b日本keep" "日本keep" "fb日本drop")))
                     '("f-b日本keep"))))))

(ert-deftest nucleo-completion-regexp-only-candidates-require-an-expansion-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (cdr (assoc term '(("nihon" . "日本") ("rpt" . "報告"))))))))
    (should (equal (nucleo-completion--regexp-only-candidates
                    "nihon rpt"
                    '("日本-report" "n-i-h-o-n報告" "日本報告"
                      "n-i-h-o-n report" "日本-notes")
                    nil)
                   '("日本-report" "n-i-h-o-n報告" "日本報告")))))

(ert-deftest nucleo-completion-regexp-only-candidates-omit-module-matches-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon") "日本")))))
    (should (equal (nucleo-completion--regexp-only-candidates
                    "nihon go"
                    '("日本-go" "日本-gone" "日本" "nihon-go")
                    (list (propertize "日本-go" 'face 'bold)))
                   '("日本-gone")))))

(provide 'nucleo-completion-match-tests)
;;; nucleo-completion-match-tests.el ends here
