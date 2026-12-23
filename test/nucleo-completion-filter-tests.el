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
                  (should (equal (car (nucleo-completion--filter-completions
                                       "" "fo ba" '("foo-baz" "foo" "alt-bar" "bar")
                                       nil t 0 nil))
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

(ert-deftest nucleo-completion-mixed-keycap-ascii-table-test ()
  "A fullwidth reading and a keycap match even on an ASCII-only table."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages '(japanese))
        (threshold nucleo-completion--native-regexp-minimum-candidates)
        (query "ｆｏｏ 1️⃣"))
    (dolist (size (list 2 (1- threshold) threshold))
      (dolist (other '("bar" "無関係"))
        (let ((table (cons "foo1" (cons other (make-list (- size 2) "foo2")))))
          (ert-info ((format "Table size %d, unrelated row %S" size other))
            (should (equal (completion-all-completions query table nil (length query))
                           '("foo1")))
            (should (equal (completion-try-completion query table nil (length query))
                           '("foo1" . 4)))))))))

(ert-deftest nucleo-completion-mixed-combining-regexp-test ()
  "A custom expansion can satisfy one term while Nucleo normalizes another."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages nil)
        (nucleo-completion-regexp-functions
         (list (lambda (term) (when (equal term "zz") "foo"))))
        (table '("xbfoo" "xb" "foo")))
    (dolist (query '("x\u0301b zz" "zz x\u0301b"))
      (should (equal (completion-all-completions query table nil (length query))
                     '("xbfoo")))
      (should (equal (completion-try-completion query table nil (length query))
                     '("xbfoo" . 5))))))

(ert-deftest nucleo-completion-mixed-emoji-test ()
  "A laptop only matches outside the joined emoji, even in a per-term scan."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages '(japanese))
        (completion-ignore-case t)
        (query "kensaku 💻")
        (valid "検索👩‍💻💻"))
    (dolist (nucleo-completion-regexp-functions '(nil (ignore)))
      (dolist (other (list "other" (concat "other" (string #x200000))))
        (let ((table (list "検索👩‍💻" other)))
          (should-not (completion-try-completion query table nil (length query)))
          (should (equal (completion-all-completions
                          query (cons valid table) nil (length query))
                         (list valid))))))))

(ert-deftest nucleo-completion-mixed-voicing-marks-test ()
  "Case folding must not match a kana inside a voiced grapheme."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages '(japanese))
        (completion-ignore-case t))
    ;; Adding a custom expander selects the per-term scan.
    (dolist (nucleo-completion-regexp-functions '(nil (ignore)))
      (dolist (query '("kensaku か" "か kensaku"))
        (let ((table '("検索が" "検索か\u3099" "検索か\u3099くか")))
          (should (equal (completion-all-completions query table nil (length query))
                         '("検索か\u3099くか")))
          (should-not (completion-try-completion
                       query '("検索か\u3099") nil (length query)))))
      (should-not (completion-all-completions
                   "kensaku は" '("検索ぱ" "検索は\u309a") nil 9))
      (dolist (query '("kensaku が" "kensaku か\u3099"))
        (string-match "b" "abc")
        (let* ((hits (completion-all-completions
                      query '("検索が" "検索か\u3099" "検索か") nil (length query)))
               (saved-match (match-data)))
          (should (equal hits '("検索が" "検索か\u3099")))
          (should (equal saved-match '(1 2))))))))

(ert-deftest nucleo-completion-native-mixed-parity-test ()
  "Compare small-table native results with the per-term scan."
  (skip-unless (nucleo-completion--module-ready-p))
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
                (let ((expected (cl-letf (((symbol-function 'nucleo-completion--mixed-pattern-groups) #'ignore))
                                  (complete query))))
                  (cl-letf (((symbol-function 'nucleo-completion--mixed-term-candidates)
                             (lambda (&rest _) (error "Unexpected per-term scan"))))
                    (should (equal-including-properties (complete query) expected))))))))))))

(ert-deftest nucleo-completion-native-mixed-unsupported-test ()
  "A rejected group must retry all terms before merging expansions."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages '(japanese))
        (nucleo-completion--native-regexp-minimum-candidates 1)
        (scan (symbol-function 'nucleo-completion-scan))
        (query "kensaku cafe")
        (table '("検索café" "検索tea" "tea café")))
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (pattern &rest args)
                 ;; Only grouped scans can reject a regexp.  The retry
                 ;; without groups still provides normal fuzzy scores.
                 (if (and (equal pattern query) (nth 7 args))
                     'nucleo-completion-unsupported-regexp
                   (apply scan pattern args)))))
      (should (equal (completion-all-completions query table nil (length query))
                     '("検索café"))))))

(ert-deftest nucleo-completion-mixed-retry-retains-scan-threshold-test ()
  "A selective first term must not switch the remaining scans to Lisp."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion-languages '(japanese))
        (nucleo-completion--native-regexp-minimum-candidates 3)
        (scan (symbol-function 'nucleo-completion-scan))
        (query "cafe kensaku")
        (table '("検索café" "other" "unrelated"))
        grouped-retries)
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (pattern rows &rest args)
                 (let ((groups (nth 6 args)))
                   (if (and (equal pattern query) (eq rows table) groups)
                       'nucleo-completion-unsupported-regexp
                     (when (and groups (equal rows '("検索café")))
                       (push pattern grouped-retries))
                     (apply scan pattern rows args))))))
      (should (equal (car (nucleo-completion--filter-completions
                           "" query table t t 0 nil))
                     '("検索café")))
      (should (equal (nreverse grouped-retries) (list "kensaku" query))))))

(ert-deftest nucleo-completion-mixed-common-term-test ()
  "A shared extension must not change reading matches or their order."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-regexp)))
  (let ((completion-styles '(nucleo))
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

(ert-deftest nucleo-completion-expansion-keeps-overlapping-matches-once-test ()
  "An expansion can match both a fuzzy hit and an additional candidate."
  (let ((nucleo-completion-regexp-only-match-priority 'before)
        (nucleo-completion-regexp-functions
         (list (lambda (_) "日本\\|roman"))))
    (nucleo-completion-tests--with-mock-candidates '(("roman-nihon" 128 nil))
      (dolist (table '(("roman-nihon") ("roman-nihon" "日本語" "miss")))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions "nihon" table))
                       (if (cdr table) '("日本語" "roman-nihon") table)))))))

(ert-deftest nucleo-completion-short-score-list-keeps-extra-candidates-test ()
  (cl-letf (((symbol-function 'nucleo-completion-scan)
             (lambda (_needle _candidates _ignore-case _by-length
                              _alphabetically _limit
                              return-all-scores &rest _options)
               (should return-all-scores)
               '(("foo" "bar") nil (100)))))
    (let* ((bundle (nucleo-completion--module-completion-results
                    "" "f" '("foo" "bar") nil 0 t))
           (candidates (nucleo-completion--bundle-candidates bundle)))
      (should (equal candidates '("foo" "bar")))
      (should (equal (mapcar #'nucleo-completion--candidate-score candidates)
                     '(100 nil))))))

(provide 'nucleo-completion-filter-tests)
;;; nucleo-completion-filter-tests.el ends here
