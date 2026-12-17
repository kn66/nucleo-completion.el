;;; nucleo-completion-highlight-tests.el --- Candidate highlighting tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-lazy-highlight-dynamic-binding-test ()
  (let ((completion-lazy-hilit t)
        (completion-lazy-hilit-fn nil))
    (let ((candidate (car (nucleo-completion-all-completions "fo" '("foo")))))
      (should-not (get-text-property 0 'face candidate))
      (should (get-text-property 0 'face
                                 (funcall completion-lazy-hilit-fn
                                          (copy-sequence candidate)))))))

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

(ert-deftest nucleo-completion-high-score-skips-exact-word-for-high-score-test ()
  (let ((nucleo-completion-high-score-ratio 0.85))
    (cl-letf (((symbol-function 'nucleo-completion--exact-word-match-p)
               (lambda (&rest _)
                 (error "High scores need no exact-word regexp"))))
      (should (nucleo-completion--high-score-p
               "needle" "candidate" 90 100)))))

(ert-deftest nucleo-completion-high-score-exact-word-tolerates-missing-score-test ()
  (let ((nucleo-completion-high-score-ratio 0.85))
    (should (nucleo-completion--high-score-p "foo" "foo-bar" nil 100))
    (should (nucleo-completion--high-score-p "foo" "foo-bar" 'bad 100))))

(ert-deftest nucleo-completion-exact-word-regexps-cache-test ()
  (let ((nucleo-completion--exact-word-regexp-cache
         (make-hash-table :test #'equal)))
    (should (eq (nucleo-completion--exact-word-regexps "foo bar")
                (nucleo-completion--exact-word-regexps "foo bar")))))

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

(ert-deftest nucleo-completion-highlight-skips-repeated-empty-match-test ()
  ;; A zero-width match at the end must not rescan the intervening text.
  (let ((search (symbol-function 'string-match))
        (candidate (copy-sequence "food"))
        (hits 0))
    (cl-letf (((symbol-function 'string-match)
               (lambda (regexp string &optional start &rest args)
                 (when (eq string candidate) (cl-incf hits))
                 (apply search regexp string start args))))
      (nucleo-completion--highlight-regexp "$" candidate))
    (should (= hits 1))
    (should (equal-including-properties candidate "food"))))

(ert-deftest nucleo-completion-highlight-splits-terms-once-test ()
  (let ((nucleo-completion-regexp-functions nil)
        (calls 0))
    (cl-letf (((symbol-function 'nucleo-completion--terms)
               (lambda (_needle)
                 (setq calls (1+ calls))
                 '("fb"))))
      (should (equal-including-properties
               (nucleo-completion-highlight "fb" (copy-sequence "foo-baz"))
               #("foo-baz" 0 1 (face completions-common-part)
                 4 5 (face completions-common-part))))
      (should (= calls 1)))))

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

(ert-deftest nucleo-completion-precomputed-highlight-skips-terms-without-functions-test ()
  (let ((nucleo-completion-regexp-functions nil))
    (cl-letf (((symbol-function 'nucleo-completion--terms)
               (lambda (_needle)
                 (error "Precomputed fuzzy highlight needs no term split"))))
      (should (equal-including-properties
               (nucleo-completion-highlight
                "fb" (copy-sequence "foo-baz") '(0 4))
               #("foo-baz" 0 1 (face completions-common-part)
                 4 5 (face completions-common-part)))))))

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
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-high-score-ratio 0.85)
        (nucleo-completion-max-highlighted-completions 10))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("foo" 100 (0 1)) ("fob" 50 (0 1)))
                  return-all-scores))))
      (let ((all (nucleo-completion-all-completions
                  "fo" '("foo" "fob" "bar"))))
        (should (equal (nucleo-completion-tests--plain all)
                       '("foo" "fob")))
        (should (nucleo-completion-tests--high-score-face-p
                 (get-text-property 0 'face (car all))))
        (should (memq 'nucleo-completion-low-score-face
                      (ensure-list (get-text-property 0 'face (cadr all)))))))))

(ert-deftest nucleo-completion-skips-highlight-tables-when-unused-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-max-highlighted-completions 0)
        (completion-lazy-hilit nil))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("foo" 100 (0 1)) ("fob" 50 (0 1)))
                  return-all-scores)))
              ((symbol-function 'nucleo-completion--top-info-hash)
               (lambda (_top-info)
                 (error "Top-info hash must not be built"))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "fo" '("foo" "fob" "bar")))
                     '("foo" "fob"))))))

(ert-deftest nucleo-completion-top-info-hash-skips-size-scan-test ()
  (let ((original-make-hash-table (symbol-function 'make-hash-table)))
    (cl-letf (((symbol-function 'make-hash-table)
               (lambda (&rest args)
                 (should-not (memq :size args))
                 (apply original-make-hash-table args))))
      (let ((table (nucleo-completion--top-info-hash
                    '(("foo" 100 nil) ("bar" 50 nil)))))
        (should (equal (nucleo-completion--top-info-score
                        (gethash "foo" table))
                       100))))))

(ert-deftest nucleo-completion-eager-score-band-skips-exact-cache-for-high-score-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-high-score-ratio 0.85)
        (nucleo-completion-max-highlighted-completions 10)
        (make-hash-table-calls 0)
        (original-make-hash-table (symbol-function 'make-hash-table)))
    (cl-letf (((symbol-function 'make-hash-table)
               (lambda (&rest args)
                 (setq make-hash-table-calls (1+ make-hash-table-calls))
                 (apply original-make-hash-table args)))
              ((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("foo" 100 (0 1)))
                  return-all-scores))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "fo" '("foo" "bar")))
                     '("foo")))
      (should (= make-hash-table-calls 3)))))

(ert-deftest nucleo-completion-no-highlight-skips-exact-word-cache-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-max-highlighted-completions 0)
        (nucleo-completion-regexp-functions nil)
        (make-hash-table-calls 0)
        (original-make-hash-table (symbol-function 'make-hash-table)))
    (cl-letf (((symbol-function 'make-hash-table)
               (lambda (&rest args)
                 (setq make-hash-table-calls (1+ make-hash-table-calls))
                 (apply original-make-hash-table args)))
              ((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("foo" 100 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "fo" '("foo" "bar")))
                     '("foo")))
      (should (= make-hash-table-calls 2)))))

(ert-deftest nucleo-completion-no-result-skips-exact-word-cache-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-max-highlighted-completions 10)
        (nucleo-completion-regexp-functions nil)
        (make-hash-table-calls 0)
        (original-make-hash-table (symbol-function 'make-hash-table)))
    (cl-letf (((symbol-function 'make-hash-table)
               (lambda (&rest args)
                 (setq make-hash-table-calls (1+ make-hash-table-calls))
                 (apply original-make-hash-table args)))
              ((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _)
                 '(nil nil nil))))
      (should-not (nucleo-completion-all-completions
                   "fo" '("foo" "bar")))
      (should (= make-hash-table-calls 2)))))

(ert-deftest nucleo-completion-lazy-highlight-avoids-key-allocation-test ()
  "Avoid allocating stripped keys during lazy highlighting.
Hash tables keyed on candidate strings rely on the `equal' test,
which already compares string contents independently of text
properties.  The lazy highlight lambda must therefore avoid
allocating a stripped key with `substring-no-properties' on each
invocation."
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (nucleo-completion-max-highlighted-completions 10)
        (calls 0))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle '(("foo" 100 (0 1)))
                                                  return-all-scores)))
              ((symbol-function 'substring-no-properties)
               (lambda (string &optional start end)
                 (setq calls (1+ calls))
                 (if (or start end)
                     (substring string (or start 0) end)
                   (copy-sequence string)))))
      (nucleo-completion-all-completions "fo" '("foo" "bar"))
      (setq calls 0)
      (funcall completion-lazy-hilit-fn (copy-sequence "foo"))
      (should (= calls 0)))))

(ert-deftest nucleo-completion-lazy-highlight-does-not-mutate-snapshot-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (nucleo-completion-max-highlighted-completions 10))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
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
                     0 'face (car nucleo-completion--current-result)))))))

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

(ert-deftest nucleo-completion-lazy-score-band-uses-score-property-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-high-score-ratio 0.85)
        (nucleo-completion-max-highlighted-completions 1))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (list '("foo" "fob")
                       '(("foo" 100 (0 1)))
                       (when return-all-scores '(100 50))))))
      (let* ((all (nucleo-completion-all-completions
                   "fo" '("foo" "fob" "bar")))
             (highlighted (funcall completion-lazy-hilit-fn
                                   (copy-sequence (cadr all)))))
        (should (equal (nucleo-completion-tests--plain all)
                       '("foo" "fob")))
        (should (equal (nucleo-completion--candidate-score
                        (cadr all))
                       50))
        (should (memq 'nucleo-completion-low-score-face
                      (ensure-list
                       (get-text-property 0 'face highlighted))))))))

(ert-deftest nucleo-completion-lazy-score-band-uses-full-score-max-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-high-score-ratio 0.85)
        (nucleo-completion-max-highlighted-completions 0))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (list '("foo" "fob")
                       nil
                       (when return-all-scores '(100 50))))))
      (let* ((all (nucleo-completion-all-completions
                   "fo" '("foo" "fob" "bar")))
             (highlighted (funcall completion-lazy-hilit-fn
                                   (copy-sequence (car all)))))
        (should (equal (nucleo-completion-tests--plain all)
                       '("foo" "fob")))
        (should (equal (nucleo-completion--candidate-score
                        (car all))
                       100))
        (should (nucleo-completion-tests--high-score-face-p
                 (get-text-property 0 'face highlighted)))))))

(ert-deftest nucleo-completion-lazy-score-band-skips-exact-cache-for-high-score-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-high-score-ratio 0.85)
        (nucleo-completion-max-highlighted-completions 0)
        (make-hash-table-calls 0)
        (original-make-hash-table (symbol-function 'make-hash-table)))
    (cl-letf (((symbol-function 'make-hash-table)
               (lambda (&rest args)
                 (setq make-hash-table-calls (1+ make-hash-table-calls))
                 (apply original-make-hash-table args)))
              ((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (list '("foo")
                       nil
                       (when return-all-scores '(100))))))
      (let ((all (nucleo-completion-all-completions
                  "fo" '("foo" "bar"))))
        (should (= make-hash-table-calls 2))
        (setq make-hash-table-calls 0)
        (funcall completion-lazy-hilit-fn (copy-sequence (car all)))
        (should (= make-hash-table-calls 0))))))

(ert-deftest nucleo-completion-lazy-score-band-caches-exact-word-regexps-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-max-highlighted-completions 0)
        (calls 0)
        (original-exact-word-regexps-1
         (symbol-function 'nucleo-completion--exact-word-regexps-1)))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (list '("foo-top" "bar-one" "bar-two")
                       nil
                       (when return-all-scores '(100 10 9)))))
              ((symbol-function 'nucleo-completion--exact-word-regexps-1)
               (lambda (needle)
                 (setq calls (1+ calls))
                 (funcall original-exact-word-regexps-1 needle))))
      (let ((all (nucleo-completion-all-completions
                  "foo" '("foo-top" "bar-one" "bar-two"))))
        (funcall completion-lazy-hilit-fn (copy-sequence (cadr all)))
        (funcall completion-lazy-hilit-fn (copy-sequence (caddr all)))
        (should (= calls 1))))))

(ert-deftest nucleo-completion-regexp-only-match-is-high-score-highlighted-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-high-score-ratio 0.85)
        (nucleo-completion-max-highlighted-completions 10)
        (nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本")))))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  (cl-loop for candidate in candidates
                           when (string= candidate "roman-nihon")
                           collect (list candidate 128 '(0 1)))
                  return-all-scores))))
      (let* ((all (nucleo-completion-all-completions
                   "nihon" '("日本語" "roman-nihon")))
             (plain (nucleo-completion-tests--plain all))
             (regexp-only (nth (cl-position "日本語" plain :test #'equal) all))
             (module-match (nth (cl-position "roman-nihon" plain :test #'equal)
                                all))
             (regexp-only-faces (ensure-list
                                 (get-text-property 0 'face regexp-only)))
             (module-faces (ensure-list
                            (get-text-property 0 'face module-match))))
        (should (equal plain '("日本語" "roman-nihon")))
        (should (memq 'completions-common-part regexp-only-faces))
        (should (nucleo-completion-tests--high-score-face-p regexp-only-faces))
        (should-not (memq 'nucleo-completion-low-score-face regexp-only-faces))
        (should (nucleo-completion-tests--high-score-face-p module-faces))))))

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


(ert-deftest nucleo-completion-lazy-expansion-cache-is-per-result-test ()
  (let ((completion-lazy-hilit t)
        (completion-ignore-case nil)
        (nucleo-completion-tests--regexp-calls 0)
        (nucleo-completion-regexp-functions
         (list #'nucleo-completion-tests--nihon-regexp)))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () nil)))
      (nucleo-completion-all-completions "nihon" '("日本語" "日本史" "nihon"))
      (let ((first completion-lazy-hilit-fn))
        (should (= nucleo-completion-tests--regexp-calls 1))
        (dolist (candidate '("日本語" "日本史" "nihon"))
          (funcall first (copy-sequence candidate)))
        (should (= nucleo-completion-tests--regexp-calls 1))
        (nucleo-completion-all-completions "nihon go" '("日本語" "nihon-go"))
        (let ((second completion-lazy-hilit-fn)
              (calls nucleo-completion-tests--regexp-calls))
          (should (> calls 1))
          (let ((nucleo-completion-regexp-functions nil)
                (nucleo-completion-regexp-minimum-term-length 100)
                (completion-ignore-case t))
            (with-temp-buffer
              (should (get-text-property 0 'face (funcall first (copy-sequence "日本語"))))
              (should (get-text-property 0 'face (funcall second (copy-sequence "日本語"))))
              (should-not (get-text-property 0 'face (funcall first (copy-sequence "NIHON"))))))
          (should (= nucleo-completion-tests--regexp-calls calls)))))))

(ert-deftest nucleo-completion-interrupted-lazy-expansion-cache-test ()
  (let ((completion-lazy-hilit t)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-tests--regexp-calls 0)
        (nucleo-completion-regexp-functions
         (list #'nucleo-completion-tests--nihon-regexp))
        (table '("日本語" "日本史" "nihon")))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () nil)))
      (nucleo-completion-all-completions "nihon" table)
      (let ((old-callback completion-lazy-hilit-fn)
            (unread-command-events (list ?x)))
        (should (nucleo-completion-all-completions "nihon" table))
        (should-not (eq old-callback completion-lazy-hilit-fn)))
      (let ((calls nucleo-completion-tests--regexp-calls)
            (candidate (propertize "日本語" 'nucleo-completion-score 100)))
        (dolist (_ (number-sequence 1 3))
          (let ((result (funcall completion-lazy-hilit-fn (copy-sequence candidate))))
            (should (get-text-property 0 'face result))
            (should-not (memq 'nucleo-completion-high-score-face
                              (ensure-list (get-text-property 0 'face result))))))
        (should (= calls nucleo-completion-tests--regexp-calls))))))

(provide 'nucleo-completion-highlight-tests)
;;; nucleo-completion-highlight-tests.el ends here
