;;; nucleo-completion-match-tests.el --- Match group tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-subsequence-regexp-test ()
  (let ((case-fold-search nil)
        (regexp (concat "\\`" (nucleo-completion--subsequence-regexp "f.b"))))
    (should (string-match-p regexp "foo.bar"))
    (should-not (string-match-p regexp "foo-baz"))))

(ert-deftest nucleo-completion-subsequence-regexp-native-newline-test ()
  (skip-unless (fboundp 'nucleo-completion-candidates-with-regexp-groups))
  (let* ((regexp (nucleo-completion--term-fuzzy-regexp "f.b"))
         (bundle (nucleo-completion-candidates-with-regexp-groups
                  "unmatched" '("f\n.b" "f-b") nil nil nil nil 0 nil
                  (list (list regexp)))))
    (should (equal (nth 3 bundle) '("f\n.b")))))

(ert-deftest nucleo-completion-subsequence-regexp-cache-test ()
  (let ((nucleo-completion--subsequence-regexp-cache
         (make-hash-table :test #'equal)))
    (should (eq (nucleo-completion--subsequence-regexp "fb")
                (nucleo-completion--subsequence-regexp "fb")))))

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

(ert-deftest nucleo-completion-regexp-only-groups-skip-expanded-fuzzy-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本")))))
    (should (equal (nucleo-completion--regexp-only-regexp-groups "nihon go")
                   (list '("日本")
                         (list (concat "\\`"
                                       (nucleo-completion--subsequence-regexp
                                        "go"))))))))

(ert-deftest nucleo-completion-regexp-only-groups-require-an-expansion-test ()
  (let* ((nucleo-completion-languages nil)
         (nucleo-completion-regexp-functions
          (list (lambda (term)
                  (cdr (assoc term '(("nihon" . "日本") ("rpt" . "報告")))))))
         (groups (nucleo-completion--regexp-only-regexp-groups "nihon rpt")))
    (should (nucleo-completion--regexp-match-p groups "日本-report"))
    (should (nucleo-completion--regexp-match-p groups "n-i-h-o-n報告"))
    (should (nucleo-completion--regexp-match-p groups "日本報告"))
    (should-not (nucleo-completion--regexp-match-p groups "n-i-h-o-n report"))
    (should-not (nucleo-completion--regexp-match-p groups "日本-notes"))))

(ert-deftest nucleo-completion-regexp-only-empty-module-skips-seen-table-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本")))))
    (cl-letf (((symbol-function 'make-hash-table)
               (lambda (&rest _)
                 (error "Empty module results need no seen table"))))
      (should (equal (nucleo-completion--regexp-only-candidates
                      "nihon" '("roman-nihon" "日本" "miss") nil)
                     '("日本"))))))

(ert-deftest nucleo-completion-regexp-only-seen-table-skips-size-scan-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本"))))
        (original-make-hash-table (symbol-function 'make-hash-table)))
    (cl-letf (((symbol-function 'make-hash-table)
               (lambda (&rest args)
                 (should-not (memq :size args))
                 (apply original-make-hash-table args))))
      (should (equal (nucleo-completion--regexp-only-candidates
                      "nihon"
                      '("roman-nihon" "日本" "miss")
                      '("roman-nihon"))
                     '("日本"))))))

(provide 'nucleo-completion-match-tests)
;;; nucleo-completion-match-tests.el ends here
