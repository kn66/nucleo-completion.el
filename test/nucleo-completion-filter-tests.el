;;; nucleo-completion-filter-tests.el --- Candidate filtering tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-filter-standalone-test ()
  "Filtering works before the completion style loads or registers itself."
  (with-temp-buffer
    (let ((status
           (call-process
            (expand-file-name invocation-name invocation-directory)
            nil t nil "-Q" "--batch" "-L" nucleo-completion--directory
            "-l" "ert" "--eval"
            (prin1-to-string
             '(progn
                (setq load-prefer-newer t)
                (require 'nucleo-completion-filter)
                (let ((nucleo-completion-languages nil)
                      (nucleo-completion-regexp-functions
                       (list (lambda (term) (when (equal term "fo") "alt"))))
                      (nucleo-completion-sort-ties-alphabetically t))
                  (should (equal (nucleo-completion--fallback-filter
                                  "fo ba" '("foo-baz" "foo" "alt-bar" "bar"))
                                 '("alt-bar" "foo-baz"))))
                (should-not (featurep 'nucleo-completion))
                (should-not (featurep 'nucleo-completion-module))
                (should-not (assq 'nucleo completion-styles-alist))
                (require 'nucleo-completion)
                (should (equal (nucleo-completion-all-completions
                                "fo ba" '("foo" "foo-bar" "bar"))
                               '("foo-bar"))))))))
      (unless (equal status 0)
        (ert-fail (buffer-string))))))

(ert-deftest nucleo-completion-filter-test ()
  (let ((completion-ignore-case nil))
    (should (equal (nucleo-completion-tests--plain
                    (nucleo-completion-all-completions
                     "fb" '("foobar" "fxxx" "foo-baz" "" "fb")))
                   (if (nucleo-completion--module-ready-p)
                       '("fb" "foo-baz" "foobar")
                     '("foobar" "foo-baz" "fb"))))))

(ert-deftest nucleo-completion-native-mixed-parity-test ()
  "Compare small-table native results with the per-term scan."
  (skip-unless (bound-and-true-p nucleo-completion--native-pattern-groups))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages '(japanese))
        (nucleo-completion-highlight-score-bands t)
        (completion-lazy-hilit-fn nil)
        (table '("検索café" "kensakucafé" "検索CAFE" "foo検索" "検索foo"
                 "検索foo bar" "検索foo-bar" "検索!baz" "検索bar" "検索.txt"
                 "kensaku.txt" "検索-report.txt" "kensaku-report.txt" "other.txt")))
    (cl-labels ((complete (query)
                  (let ((rows (completion-all-completions query table nil (length query))))
                    (list (if completion-lazy-hilit
                              (mapcar (lambda (row)
                                        (funcall completion-lazy-hilit-fn (copy-sequence row)))
                                      rows)
                            rows)
                          (completion-try-completion query table nil (length query))))))
      (dolist (completion-ignore-case '(nil t))
        (dolist (completion-lazy-hilit '(nil t))
          (dolist (nucleo-completion-sort-ties-by-length '(nil t))
            (dolist (query '("kensaku cafe" "cafe kensaku" "^foo kensaku" "kensaku foo$"
                             "kensaku foo\\ bar" "kensaku !bar" "txt report kensaku"
                             "kensaku txt" "kensaku absent"))
              (ert-info ((format "%S, fold %S, lazy %S" query completion-ignore-case
                                 completion-lazy-hilit))
                (let ((expected (let ((nucleo-completion--native-pattern-groups nil))
                                  (complete query))))
                  (cl-letf (((symbol-function 'nucleo-completion--mixed-term-candidates)
                             (lambda (&rest _) (error "Unexpected per-term scan"))))
                    (should (equal-including-properties (complete query) expected))))))))))))

(ert-deftest nucleo-completion-native-mixed-unsupported-test ()
  "A rejected group must retry all terms before merging expansions."
  (skip-unless (bound-and-true-p nucleo-completion--native-pattern-groups))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages '(japanese))
        (nucleo-completion--native-regexp-minimum-candidates 1)
        (scan (symbol-function 'nucleo-completion-candidates-with-options))
        (query "kensaku cafe")
        (table '("検索café" "検索tea" "tea café")))
    (cl-letf (((symbol-function 'nucleo-completion-candidates-with-options)
               (lambda (pattern &rest args)
                 ;; Only grouped scans can reject a regexp.  The retry
                 ;; without groups still provides normal fuzzy scores.
                 (if (and (equal pattern query) (nth 7 args))
                     'nucleo-completion-unsupported-regexp
                   (apply scan pattern args)))))
      (should (equal (completion-all-completions query table nil (length query))
                     '("検索café"))))))

(ert-deftest nucleo-completion-mixed-common-term-test ()
  "A shared extension must not change reading matches or their order."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-regexp)))
  (let ((completion-styles '(nucleo))
        (nucleo-completion--native-pattern-groups nil)
        (nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-only-match-priority 'before))
    (dolist (nucleo-completion--native-regexp-minimum-candidates '(1 4096))
      (dolist (query '("txt kensaku" "kensaku txt"))
        (let ((table '("kensaku.txt" "検索.txt" "notes.txt")))
          (should (equal (completion-all-completions query table nil (length query))
                         '("検索.txt" "kensaku.txt")))
          (should (equal (completion-try-completion query table nil (length query))
                         (cons query (length query)))))
        ;; A single exception must still be checked, including fuzzy hits.
        (let ((table '("notes.txt" "検索.txt" "検索.t-x-t" "検索.org")))
          (should (equal (completion-all-completions query table nil (length query))
                         '("検索.txt" "検索.t-x-t")))))
      (should-not (completion-all-completions
                   "^foo kensaku" '("x^foo検索" "y^foo検索") nil 12)))))

(ert-deftest nucleo-completion-case-sensitivity-test ()
  (let ((candidates '("alpha" "Alpha" "ALPHA")))
    (let ((completion-ignore-case nil))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions "A" candidates))
                     '("Alpha" "ALPHA"))))
    (let ((completion-ignore-case t))
      (should (equal (sort (nucleo-completion-tests--plain
                            (nucleo-completion-all-completions "A" candidates))
                           #'string<)
                     '("ALPHA" "Alpha" "alpha"))))))

(ert-deftest nucleo-completion-fallback-repeated-term-test ()
  "Long fuzzy terms must work even beyond the Emacs regexp size limit."
  (let* ((run (make-string 5000 ?a))
         (query (concat run "b"))
         (match (concat run "\nB"))
         (completion-ignore-case t)
         (nucleo-completion-max-highlighted-completions 0)
         (table (list run match)))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (dolist (source (list table (completion-table-dynamic (lambda (_) table))))
        (should (equal (nucleo-completion-all-completions query source)
                       (list match))))
      (should-not (nucleo-completion-try-completion
                   query (list run) nil (length query))))))

(ert-deftest nucleo-completion-space-separated-test ()
  (let* ((completion-styles '(nucleo))
         (table '("foo/bar" "bar/foo" "foobar" "foo-qux" "bar-baz"))
         (md (completion-metadata "foo bar" table nil))
         (all (completion-all-completions "foo bar" table nil 7 md)))
    (setcdr (last all) nil)
    (should (equal (nucleo-completion-tests--plain all)
                   '("foo/bar" "bar/foo" "foobar")))))

(ert-deftest nucleo-completion-module-skips-regexp-filter-for-module-matches-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本"))))
        seen)
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  (cl-loop for candidate in candidates
                           when (string-match-p "roman" candidate)
                           collect (list candidate 128 nil))
                  return-all-scores)))
              ((symbol-function 'nucleo-completion--regexp-match-p)
               (lambda (regexp-groups candidate)
                 (push candidate seen)
                 (cl-every (lambda (regexps)
                             (cl-some (lambda (regexp)
                                        (string-match-p regexp candidate))
                                      regexps))
                           regexp-groups))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "nihon" '("roman-nihon" "日本語" "miss")))
                     '("日本語" "roman-nihon")))
      (should (equal (nreverse seen) '("日本語" "miss"))))))

(ert-deftest nucleo-completion-module-skips-regexp-only-pass-when-complete-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本")))))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  (mapcar (lambda (candidate)
                            (list candidate 128 nil))
                          candidates)
                  return-all-scores)))
              ((symbol-function 'nucleo-completion--regexp-match-p)
               (lambda (&rest _)
                 (error "complete module results need no regexp-only pass")))
              ((symbol-function 'nucleo-completion--regexp-only-regexp-groups)
               (lambda (&rest _)
                 (error "complete module results need no regexp-only regexps"))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "nihon" '("roman-nihon" "nihon-roman")))
                     '("roman-nihon" "nihon-roman"))))))

(ert-deftest nucleo-completion-module-filter-with-scores-keeps-short-score-extra-test ()
  (cl-letf (((symbol-function 'nucleo-completion-candidates)
             (lambda (_needle _candidates _ignore-case _by-length
                              _alphabetically _limit
                              &optional return-all-scores)
               (should return-all-scores)
               '(("foo" "bar") nil (100)))))
    (should (equal (nucleo-completion--module-filter-with-scores
                    "f" '("foo" "bar") nil)
                   '(("foo" . 100) ("bar"))))))

(provide 'nucleo-completion-filter-tests)
;;; nucleo-completion-filter-tests.el ends here
