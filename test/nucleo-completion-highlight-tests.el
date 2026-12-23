;;; nucleo-completion-highlight-tests.el --- Candidate highlighting tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-unicode-path-boundary-test ()
  "Prefer the start of the file name even with a Japanese suffix."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-lazy-hilit nil))
    (dolist (completion-ignore-case '(nil t))
      (pcase-dolist (`(,query ,name ,expected)
                     '(("a" "data/archive-日本.txt" (5))
                       ("'ar" "share/archive-日.txt" (6 7))))
        (let ((row (car (completion-all-completions query (list name) nil (length query)))))
          (should (equal row name))
          (should (equal (cl-loop for i below (length row)
                                  when (get-text-property i 'face row) collect i)
                         expected)))))))

(ert-deftest nucleo-completion-lazy-highlight-dynamic-binding-test ()
  (let ((completion-lazy-hilit t)
        (completion-lazy-hilit-fn nil))
    (let ((candidate (car (nucleo-completion-all-completions "fo" '("foo")))))
      (should-not (get-text-property 0 'face candidate))
      (should (get-text-property 0 'face
                                 (funcall completion-lazy-hilit-fn
                                          (copy-sequence candidate)))))))

(ert-deftest nucleo-completion-highlight-after-grapheme-test ()
  "A multi-character grapheme before the match must not shift its face."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-lazy-hilit nil))
    (dolist (text '("がb1" "か\u3099b1" "a\u0301b1" "👩‍💻b1"))
      (let ((row (car (completion-all-completions "b" (list text) nil 1))))
        (should (equal row text))
        (should (equal (cl-loop for i below (length row)
                                when (get-text-property i 'face row) collect i)
                       (list (string-search "b" text))))))))

(ert-deftest nucleo-completion-mixed-grapheme-highlight-test ()
  "A mixed query highlights the standalone letter outside the first grapheme."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages '(japanese))
        (completion-ignore-case nil))
    (dolist (completion-lazy-hilit '(nil t))
      ;; A Hangul vowel after an initial and a letter after a prepend
      ;; character both belong to the preceding grapheme.
      (dolist (example '(("nihon \u1161" "日本\u1100\u1161-\u1161")
                         ("nihon a" "日本\u0600a-a")))
        (pcase-let* ((`(,query ,candidate) example)
                     (completion-lazy-hilit-fn nil)
                     (row (car (completion-all-completions
                                query (list candidate) nil (length query)))))
          (should (equal row candidate))
          (when completion-lazy-hilit
            (setq row (funcall completion-lazy-hilit-fn (copy-sequence row))))
          (should (equal (cl-loop for i below (length row)
                                  when (get-text-property i 'face row) collect i)
                         '(0 1 5))))))))

(ert-deftest nucleo-completion-highlight-scrubbed-marker-test ()
  "Precomputed positions refer to the original candidate."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((marker (string #x110000))
        (completion-styles '(nucleo))
        (completion-lazy-hilit nil))
    (dolist (nucleo-completion-scrub-non-unicode-candidates '(nil t))
      (dolist (example `(("fb" ,(concat "f" marker "bar") (0 2))
                         ("^foo" ,(concat marker "foo") (1 2 3))))
        (pcase-let* ((`(,query ,candidate ,expected) example)
                     (row (car (completion-all-completions
                                query (list candidate) nil (length query)))))
          (should (equal row candidate))
          (should (equal (cl-loop for i below (length row)
                                  when (get-text-property i 'face row) collect i)
                         expected)))))))

(ert-deftest nucleo-completion-lazy-highlight-scrubbed-marker-test ()
  "Suffix matches ignore markers even without precomputed positions."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-lazy-hilit t)
        (completion-lazy-hilit-fn nil)
        (nucleo-completion-max-highlighted-completions 0)
        (marker (string #x110000)))
    (dolist (prefix (list "" marker))
      (let* ((candidate (concat prefix "foo" marker))
             (row (car (completion-all-completions "foo$" (list candidate) nil 4)))
             (display (funcall completion-lazy-hilit-fn (copy-sequence row))))
        (should (equal display candidate))
        (should (equal (cl-loop for i below (length display)
                                when (get-text-property i 'face display) collect i)
                       (if (string-empty-p prefix) '(0 1 2) '(1 2 3))))))))

(ert-deftest nucleo-completion-lazy-highlight-decomposed-kana-test ()
  "A literal kana elsewhere must not override a normalized match."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-lazy-hilit t)
        (completion-lazy-hilit-fn nil))
    (dolist (nucleo-completion-max-highlighted-completions '(25 0))
      (dolist (query '("か" "が"))
        (let* ((candidate (concat "か\u3099く" query))
               (row (car (completion-all-completions query (list candidate) nil 1)))
               (display (funcall completion-lazy-hilit-fn (copy-sequence row))))
          (should (equal display candidate))
          (should (equal (cl-loop for i below (length display)
                                  when (get-text-property i 'face display) collect i)
                         (if (equal query "か") '(3) '(0)))))))))

(ert-deftest nucleo-completion-lazy-highlight-beyond-limit-test ()
  "Rows after the precomputed positions still follow Nucleo syntax."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-lazy-hilit t)
        (completion-lazy-hilit-fn nil)
        (nucleo-completion-max-highlighted-completions 1))
    (dolist (example '(("^foo" "foobar" (0 1 2)) ("cafe" "café" (0 1 2 3))
                       ("x\u0301b" "xb" (0 1))
                       ("💻" "👩‍💻💻" (3))
                       ("🇵" "🇯🇵🇵" (2))
                       ("👩‍💻" "👩‍💻" (0))
                       ("👋🏻" "👋🏻" (0))
                       ("🇯🇵" "🇯🇵" (0))))
      (pcase-let* ((`(,query ,stem ,expected) example)
                   (table (list (concat stem "1") (concat stem "2")))
                   (rows (completion-all-completions query table nil (length query))))
        (should (= (length rows) 2))
        (dolist (row rows)
          (let ((display (funcall completion-lazy-hilit-fn (copy-sequence row))))
            (should (equal (cl-loop for i below (length display)
                                    when (get-text-property i 'face display) collect i)
                           expected))))))))

(ert-deftest nucleo-completion-lazy-highlight-native-case-test ()
  "Only native fuzzy positions ignore the buffer's custom case pairs."
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let ((completion-styles '(nucleo))
          (completion-ignore-case t)
          (completion-lazy-hilit t)
          (completion-lazy-hilit-fn nil)
          (nucleo-completion-max-highlighted-completions 1)
          (case-table (copy-case-table (standard-case-table))))
      (set-case-syntax-pair ?x ?q case-table)
      (set-case-table case-table)
      (let ((rows (completion-all-completions "q" '("xQ1" "xQ2") nil 1)))
        (should (= (length rows) 2))
        (dolist (row rows)
          (let ((display (funcall completion-lazy-hilit-fn (copy-sequence row))))
            (should-not (get-text-property 0 'face display))
            (should (get-text-property 1 'face display)))))
      (let ((nucleo-completion-regexp-functions (list (lambda (_) "q"))))
        (should (get-text-property
                 0 'face (nucleo-completion-highlight "zz" (copy-sequence "x")))))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) #'ignore))
        (should (get-text-property
                 0 'face (nucleo-completion-highlight "q" (copy-sequence "x"))))))))

(ert-deftest nucleo-completion-mixed-case-highlight-test ()
  "Mixed matches retain the original case pairs and character offsets."
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let ((completion-styles '(nucleo))
          (nucleo-completion-languages '(japanese))
          (completion-ignore-case t)
          (case-table (copy-case-table (standard-case-table)))
          (query "nihon q"))
      (set-case-syntax-pair ?☃ ?q case-table)
      (dolist (completion-lazy-hilit '(nil t))
        (dolist (candidate (list "日本👩‍💻☃" (concat "日本👩‍💻" (string #x200000) "☃")))
          (set-case-table case-table)
          (let* ((completion-lazy-hilit-fn nil)
                 (row (car (completion-all-completions
                            query (list candidate) nil (length query)))))
            (should (equal row candidate))
            (when completion-lazy-hilit
              (set-case-table (standard-case-table))
              (setq row (funcall completion-lazy-hilit-fn (copy-sequence row))))
            (should (equal (cl-loop for i below (length row)
                                    when (get-text-property i 'face row) collect i)
                           (list 0 1 (1- (length row)))))))))))

(ert-deftest nucleo-completion-highlight-limit-sanitizes-test ()
  (let ((nucleo-completion-max-highlighted-completions 3))
    (should (= (nucleo-completion--highlight-limit) 3)))
  (let ((nucleo-completion-max-highlighted-completions -1))
    (should (= (nucleo-completion--highlight-limit) 0)))
  (let ((nucleo-completion-max-highlighted-completions 'invalid))
    (should (= (nucleo-completion--highlight-limit) 0))))

(ert-deftest nucleo-completion-high-score-ratio-sanitizes-test ()
  (let ((nucleo-completion-high-score-ratio 0.5))
    (should (= (nucleo-completion--high-score-ratio) 0.5)))
  (let ((nucleo-completion-high-score-ratio -1))
    (should (= (nucleo-completion--high-score-ratio) 0.0)))
  (let ((nucleo-completion-high-score-ratio 2))
    (should (= (nucleo-completion--high-score-ratio) 1.0)))
  (let ((nucleo-completion-high-score-ratio 'invalid))
    (should (= (nucleo-completion--high-score-ratio) 0.85))))

(ert-deftest nucleo-completion-high-score-exact-word-tolerates-missing-score-test ()
  (let ((nucleo-completion-high-score-ratio 0.85))
    (should (nucleo-completion--high-score-p "foo" "foo-bar" nil 100))
    (should (nucleo-completion--high-score-p "foo" "foo-bar" 'bad 100))))

(ert-deftest nucleo-completion-japanese-highlight-ranges-test ()
  "Highlight complete matches, including Nucleo terms alongside Migemo."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-regexp)))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages '(japanese))
        (completion-lazy-hilit-fn nil))
    (dolist (completion-lazy-hilit '(nil t))
      (dolist (example '(("kensaku" "検索k" (0 1))
                         ("kensaku cafe" "検索café" (0 1 2 3 4 5))
                         ("^foo kensaku" "foo検索" (0 1 2 3 4))
                         ("kensaku !bar" "検索!baz" (0 1))
                         ("kensaku foo\\ bar" "検索foo bar" (0 1 2 3 4 5 6 7 8))))
        (pcase-let* ((`(,query ,candidate ,expected) example)
                     (row (car (completion-all-completions
                                query (list candidate) nil (length query))))
                     (highlighted
                      (if completion-lazy-hilit
                          (funcall completion-lazy-hilit-fn (copy-sequence row))
                        row)))
          (ert-info ((format "Query %S, lazy %S" query completion-lazy-hilit))
            (should (equal highlighted candidate))
            (should
             (equal (cl-loop for i below (length highlighted)
                             for face = (get-text-property i 'face highlighted)
                             when (memq 'completions-common-part (ensure-list face))
                             collect i)
                    expected))))))))

(ert-deftest nucleo-completion-high-score-ratio-customize-test ()
  (require 'wid-edit)
  (let ((widget (widget-convert
                 (get 'nucleo-completion-high-score-ratio 'custom-type))))
    (dolist (value '(0 0.85 1))
      (should (widget-apply widget :match value)))
    (dolist (value '(-1 1.1 85 "0.85"))
      (should-not (widget-apply widget :match value)))))

(ert-deftest nucleo-completion-highlight-test ()
  (should (equal-including-properties
           (nucleo-completion-highlight "fb" "foo-baz")
           #("foo-baz" 0 1 (face completions-common-part)
             4 5 (face completions-common-part)))))

(ert-deftest nucleo-completion-highlight-incomplete-subsequence-test ()
  "An expansion can match even when the literal term only partly matches."
  (let ((nucleo-completion-regexp-functions
         '(nucleo-completion-tests--nihon-regexp)))
    (should (equal-including-properties
             (nucleo-completion-highlight "nihon" (copy-sequence "日本ni"))
             #("日本ni" 0 2 (face completions-common-part))))))

(ert-deftest nucleo-completion-highlight-preserves-match-data-test ()
  (let ((nucleo-completion-regexp-functions nil))
    (string-match "foo" "xxfoo")
    (nucleo-completion-highlight "fo" (copy-sequence "food"))
    (should (equal (match-data) '(2 5)))))

(ert-deftest nucleo-completion-lazy-highlight-preserves-match-data-test ()
  (let ((completion-lazy-hilit t)
        (completion-lazy-hilit-fn nil)
        (nucleo-completion-regexp-functions (list (lambda (_) "oo"))))
    (nucleo-completion-all-completions "fo" '("food"))
    (string-match "foo" "xxfoo")
    (let ((result (funcall completion-lazy-hilit-fn (copy-sequence "food"))))
      (should (equal (match-data) '(2 5)))
      (should (get-text-property 2 'face result)))))

(ert-deftest nucleo-completion-highlight-handles-zero-width-regexp-matches-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (_) "^\\|oo\\|$"))))
    (should (equal-including-properties
             (nucleo-completion-highlight "unmatched" (copy-sequence "food"))
             #("food" 1 3 (face completions-common-part))))))

(ert-deftest nucleo-completion-precomputed-highlight-test ()
  (should (equal-including-properties
           (nucleo-completion--highlight-candidate
            "fb" (copy-sequence "foo-baz") nil nil '(4 5))
           #("foo-baz" 4 6 (face completions-common-part)))))

(ert-deftest nucleo-completion-precomputed-highlight-ignores-invalid-indices-test ()
  (should (equal-including-properties
           (nucleo-completion--highlight-candidate
            "fb" (copy-sequence "foo-baz") nil nil '(-1 4 bad 99))
           #("foo-baz" 4 5 (face completions-common-part)))))

(ert-deftest nucleo-completion-score-band-highlight-disabled-test ()
  (let ((nucleo-completion-highlight-score-bands nil))
    (let ((faces (ensure-list
                  (get-text-property
                   0 'face
                   (nucleo-completion--highlight-candidate
                    "foo" (copy-sequence "foo-bar") 100 100)))))
      (should-not (memq 'nucleo-completion-high-score-face faces))
      (should-not (memq 'nucleo-completion-low-score-face faces)))))

(ert-deftest nucleo-completion-score-band-highlight-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-high-score-ratio 0.85))
    (should (nucleo-completion-tests--high-score-face-p
             (get-text-property
              0 'face
              (nucleo-completion--highlight-candidate
               "foo" (copy-sequence "foo-bar") 10 100))))
    (should (memq 'nucleo-completion-low-score-face
                  (ensure-list
                   (get-text-property
                    0 'face
                    (nucleo-completion--highlight-candidate
                     "fb" (copy-sequence "foo-bar") 10 100)))))))

(ert-deftest nucleo-completion-high-score-emphasis-precedes-match-face-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-high-score-ratio 0.85)
        (nucleo-completion-high-score-emphasis '(bold underline)))
    (should (equal
             (get-text-property
              0 'face
              (nucleo-completion--highlight-candidate
               "foo" (copy-sequence "foo") 100 100))
             '(completions-common-part
               nucleo-completion-high-score-face
               bold
               underline)))))

(ert-deftest nucleo-completion-high-score-emphasis-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-high-score-ratio 0.85))
    (let ((nucleo-completion-high-score-emphasis '(bold underline)))
      (should (equal (nucleo-completion--score-band-face "foo" "foo-bar" 10 100)
                     '(nucleo-completion-high-score-face bold underline))))
    (let ((nucleo-completion-high-score-emphasis '(bold)))
      (should (equal (nucleo-completion--score-band-face "foo" "foo-bar" 10 100)
                     '(nucleo-completion-high-score-face bold))))
    (let ((nucleo-completion-high-score-emphasis '(underline)))
      (should (equal (nucleo-completion--score-band-face "foo" "foo-bar" 10 100)
                     '(nucleo-completion-high-score-face underline))))
    (let ((nucleo-completion-high-score-emphasis nil))
      (should (equal (nucleo-completion--score-band-face "foo" "foo-bar" 10 100)
                     '(nucleo-completion-high-score-face))))))

(ert-deftest nucleo-completion-all-completions-score-band-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit-fn nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-high-score-ratio 0.85)
        (nucleo-completion-max-highlighted-completions 10)
        (candidates '("foobar" "foo-bar" "foo_bar" "foo/bar")))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t)))
      (nucleo-completion-tests--with-mock-candidates
          '(("foobar" 100 (0 1)) ("foo-bar" 20 (0 1))
            ("foo_bar" 15 (0 1)) ("foo/bar" 10 (0 1)))
        (dolist (completion-lazy-hilit '(nil t))
          (let ((all (nucleo-completion-all-completions "foo bar" candidates)))
            (should (equal (nucleo-completion-tests--plain all) candidates))
            (cl-loop for candidate in all
                     for high-score-p in '(t t nil t)
                     do
                     (when completion-lazy-hilit
                       (should-not (get-text-property 0 'face candidate))
                       (setq candidate (funcall completion-lazy-hilit-fn
                                                (copy-sequence candidate))))
                     (let ((faces (ensure-list
                                   (get-text-property 0 'face candidate))))
                       (if high-score-p
                           (should (nucleo-completion-tests--high-score-face-p
                                    faces))
                         (should (memq 'nucleo-completion-low-score-face
                                       faces)))))))))))

(ert-deftest nucleo-completion-eager-highlight-limit-test ()
  (let ((completion-lazy-hilit nil))
    (nucleo-completion-tests--with-mock-candidates
        '(("foo" 100 (0 1)) ("fob" 50 (0 1)))
      (dolist (nucleo-completion-max-highlighted-completions '(0 1 2 3))
        (let ((all (nucleo-completion-all-completions
                    "fo" '("foo" "fob" "bar"))))
          (should (equal (nucleo-completion-tests--plain all) '("foo" "fob")))
          (should (equal (cl-loop for candidate in all
                                  when (text-property-not-all
                                        0 (length candidate) 'face nil candidate)
                                  collect candidate)
                         (take nucleo-completion-max-highlighted-completions
                               '("foo" "fob")))))))))

(ert-deftest nucleo-completion-lazy-highlight-keeps-candidate-properties-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (nucleo-completion-highlight-score-bands nil)
        (nucleo-completion-max-highlighted-completions 10))
    (nucleo-completion-tests--with-mock-candidates '(("fofo" 100 (2 3)))
      (nucleo-completion-all-completions "fo" '("fofo" "bar"))
      (let ((candidate (propertize "fofo" 'help-echo "Candidate details")))
        (should (equal-including-properties
                 (funcall completion-lazy-hilit-fn candidate)
                 #("fofo" 0 2 (help-echo "Candidate details")
                   2 4 (help-echo "Candidate details"
                        face completions-common-part))))))))

(ert-deftest nucleo-completion-lazy-highlight-does-not-mutate-snapshot-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (nucleo-completion-max-highlighted-completions 10))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                return-all-scores &rest _options)
                 (nucleo-completion-tests--bundle
                  '(("foo" 100 (0 1)) ("fob" 90 (0 1)))
                  return-all-scores))))
      (let* ((all (nucleo-completion-all-completions
                   "fo" '("foo" "fob" "bar") nil nil))
             (display-string (copy-sequence (car all)))
             (highlighted (funcall completion-lazy-hilit-fn display-string)))
        (should (eq highlighted display-string))
        (should (get-text-property 0 'face highlighted))
        (should-not (get-text-property 0 'face (car all)))
        (should-not (get-text-property
                     0 'face (car (nucleo-completion--result-candidates
                                   nucleo-completion--saved-result))))))))

(ert-deftest nucleo-completion-lazy-highlight-survives-eager-preview-test ()
  (skip-unless (and (fboundp 'completion-lazy-hilit)
                    (nucleo-completion--module-ready-p)))
  (let* ((completion-styles '(nucleo))
         (completion-lazy-hilit t)
         (completion-lazy-hilit-fn nil)
         (nucleo-completion-highlight-score-bands t)
         (window (minibuffer-window))
         (all (with-current-buffer (window-buffer window)
                (seq-take (completion-all-completions
                           "req" '("request" "r---req" "rxxe----q") nil 3)
                          3)))
         (before (mapcar #'completion-lazy-hilit all)))
    ;; The best match skips the first r.  Greedy matching would use it.
    (should-not (memq 'completions-common-part
                      (ensure-list (get-text-property 0 'face (cadr before)))))
    (should (memq 'completions-common-part
                  (ensure-list (get-text-property 4 'face (cadr before)))))
    (should (memq 'nucleo-completion-low-score-face
                  (ensure-list (get-text-property 0 'face (caddr before)))))
    ;; Batch Emacs has a minibuffer window but no interactive reader.
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () window)))
      (with-temp-buffer
        (dolist (line '("request" "rxxe----q"))
          (let ((completion-lazy-hilit nil))
            (should (completion-all-completions "req" (list line) nil 3)))
          (should (equal-including-properties
                   before (mapcar #'completion-lazy-hilit all))))
        (let ((completion-lazy-hilit nil))
          (should-not (completion-all-completions "req" '("zzz") nil 3)))
        (should (equal-including-properties
                 before (mapcar #'completion-lazy-hilit all)))))))

(ert-deftest nucleo-completion-eager-highlight-registers-current-pattern-test ()
  (skip-unless (fboundp 'completion-lazy-hilit))
  (with-temp-buffer
    (let ((completion-styles '(nucleo))
          (completion-lazy-hilit-fn nil)
          (completion-lazy-hilit nil))
      (completion-all-completions "q" '("req") nil 1)
      (let* ((completion-lazy-hilit t)
             (candidate (completion-lazy-hilit "req")))
        (should-not (get-text-property 0 'face candidate))
        (should (memq 'completions-common-part
                      (ensure-list (get-text-property 2 'face candidate))))))))

(ert-deftest nucleo-completion-lazy-score-bands-cover-all-candidates-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-high-score-ratio 0.85))
    (dolist (nucleo-completion-max-highlighted-completions '(0 1))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
                ((symbol-function 'nucleo-completion-scan)
                 (lambda (_needle _candidates _ignore-case _by-length
                                  _alphabetically limit
                                  return-all-scores &rest _options)
                   (list '("foo" "fob")
                         (when (> limit 0) '(("foo" 100 (0 1))))
                         (when return-all-scores '(100 50))))))
        (let ((all (nucleo-completion-all-completions "fo" '("foo" "fob" "bar"))))
          (should (equal (nucleo-completion-tests--plain all) '("foo" "fob")))
          (let ((high (funcall completion-lazy-hilit-fn (copy-sequence (car all))))
                (low (funcall completion-lazy-hilit-fn (copy-sequence (cadr all)))))
            (should (nucleo-completion-tests--high-score-face-p
                     (get-text-property 0 'face high)))
            (should (memq 'nucleo-completion-low-score-face
                          (ensure-list (get-text-property 0 'face low))))))))))

(ert-deftest nucleo-completion-japanese-only-score-bands-test ()
  "All language matches share the high band when no fuzzy match exists."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-regexp)))
  (let ((nucleo-completion-languages '(japanese))
        (nucleo-completion-highlight-score-bands t)
        (completion-lazy-hilit-fn nil))
    (dolist (nucleo-completion--native-regexp-minimum-candidates '(1 10))
      (dolist (completion-lazy-hilit '(nil t))
        (dolist (nucleo-completion-max-highlighted-completions
                 (if completion-lazy-hilit '(1 0) '(1)))
          (let* ((row (car (nucleo-completion-all-completions "kensaku" '("検索"))))
                 (candidate (if completion-lazy-hilit
                                (funcall completion-lazy-hilit-fn (copy-sequence row))
                              row))
                 (faces (ensure-list (get-text-property 0 'face candidate))))
            (should (memq 'completions-common-part faces))
            (should (nucleo-completion-tests--high-score-face-p faces))))))))

(ert-deftest nucleo-completion-fallback-has-no-score-band-test ()
  (let ((completion-lazy-hilit t)
        (completion-lazy-hilit-fn nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-regexp-functions '(nucleo-completion-tests--nihon-regexp)))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) #'ignore))
      (let* ((row (car (nucleo-completion-all-completions "nihon" '("日本"))))
             (candidate (funcall completion-lazy-hilit-fn (copy-sequence row)))
             (faces (ensure-list (get-text-property 0 'face candidate))))
        (should (memq 'completions-common-part faces))
        (should-not (nucleo-completion-tests--high-score-face-p faces))
        (should-not (memq 'nucleo-completion-low-score-face faces))))))

(ert-deftest nucleo-completion-regexp-only-match-highlighting-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-high-score-ratio 0.85)
        (nucleo-completion-max-highlighted-completions 10)
        (nucleo-completion-regexp-only-match-priority 'before)
        (nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon") "日本")))))
    (nucleo-completion-tests--with-mock-candidates
        '(("roman-nihon" 128 (6 7 8 9 10)))
      (dolist (completion-lazy-hilit '(nil t))
        (dolist (nucleo-completion-highlight-score-bands '(nil t))
          (let* ((all (nucleo-completion-all-completions
                       "nihon" '("日本語" "roman-nihon")))
                 (candidate (if completion-lazy-hilit
                                (funcall completion-lazy-hilit-fn
                                         (copy-sequence (car all)))
                              (car all)))
                 (faces (ensure-list (get-text-property 0 'face candidate))))
            (should (equal (nucleo-completion-tests--plain all)
                           '("日本語" "roman-nihon")))
            (should (memq 'completions-common-part faces))
            (should (eq (and (nucleo-completion-tests--high-score-face-p faces)
                             t)
                        nucleo-completion-highlight-score-bands))
            (should-not (memq 'nucleo-completion-low-score-face faces))))))))

(ert-deftest nucleo-completion-space-separated-highlight-test ()
  (should (equal-including-properties
           (nucleo-completion-highlight "foo bar" "foo/bar")
           #("foo/bar" 0 3 (face completions-common-part)
             4 7 (face completions-common-part)))))

(ert-deftest nucleo-completion-regexp-function-highlight-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (pcase term
                   ("nihon" "日本")
                   ("go" "語"))))))
    (should (equal-including-properties
             (nucleo-completion-highlight "nihon" "日本語")
             #("日本語" 0 2 (face completions-common-part))))
    (should (equal-including-properties
             (nucleo-completion-highlight "nihon go" "日本語")
             #("日本語" 0 3 (face completions-common-part))))))


(ert-deftest nucleo-completion-lazy-highlight-keeps-each-results-expansions-test ()
  (let ((completion-lazy-hilit t)
        (completion-ignore-case nil)
        (nucleo-completion-regexp-functions
         (list (lambda (term)
                 (cdr (assoc term '(("nihon" . "日本") ("go" . "語"))))))))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (nucleo-completion-all-completions "nihon" '("日本語" "nihon"))
      (let ((first completion-lazy-hilit-fn))
        (nucleo-completion-all-completions "nihon go" '("日本語" "nihon-go"))
        (let ((second completion-lazy-hilit-fn)
              (nucleo-completion-regexp-functions nil)
              (completion-ignore-case t))
          (with-temp-buffer
            (should (equal-including-properties
                     (funcall first (copy-sequence "日本語"))
                     #("日本語" 0 2 (face completions-common-part))))
            (should (equal-including-properties
                     (funcall second (copy-sequence "日本語"))
                     #("日本語" 0 3 (face completions-common-part))))
            (should-not (get-text-property
                         0 'face (funcall first (copy-sequence "NIHON"))))))))))

(ert-deftest nucleo-completion-interrupted-lazy-highlight-keeps-expansions-test ()
  (let ((completion-lazy-hilit t)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon") "日本"))))
        (table '("日本語" "日本史" "nihon")))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (nucleo-completion-all-completions "nihon" table)
      (let ((unread-command-events (list ?x)))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions "nihon" table))
                       table)))
      (let* ((nucleo-completion-regexp-functions nil)
             (candidate (propertize "日本語" 'nucleo-completion-score 100))
             (result (funcall completion-lazy-hilit-fn candidate))
             (faces (ensure-list (get-text-property 0 'face result))))
        (should (memq 'completions-common-part faces))
        (should-not (memq 'nucleo-completion-high-score-face faces))))))

(provide 'nucleo-completion-highlight-tests)
;;; nucleo-completion-highlight-tests.el ends here
