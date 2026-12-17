;;; nucleo-completion-ranking-tests.el --- Candidate ranking tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-regexp-only-match-priority-test ()
  (let ((nucleo-completion-regexp-only-match-priority 'non-ascii))
    (should (nucleo-completion--promote-regexp-only-candidate-p "日本語"))
    (should-not
     (nucleo-completion--promote-regexp-only-candidate-p "org-unrelated")))
  (let ((nucleo-completion-regexp-only-match-priority 'before))
    (should
     (nucleo-completion--promote-regexp-only-candidate-p "org-unrelated")))
  (let ((nucleo-completion-regexp-only-match-priority 'after))
    (should-not (nucleo-completion--promote-regexp-only-candidate-p "日本語"))))

(ert-deftest nucleo-completion-regexp-only-priority-ignores-tofu-test ()
  "Internal disambiguation characters must not make ASCII candidates prominent."
  (let ((nucleo-completion-regexp-only-match-priority 'non-ascii)
        (tofu (string #x200000)))
    (should-not
     (nucleo-completion--promote-regexp-only-candidate-p
      (concat "org-unrelated" tofu)))
    (should
     (nucleo-completion--promote-regexp-only-candidate-p
      (concat "日本語" tofu)))))

(ert-deftest nucleo-completion-regexp-only-split-skips-fixed-priority-test ()
  (dolist (priority '(before after))
    (let ((nucleo-completion-regexp-only-match-priority priority)
          (candidates '("日本語" "org-readable")))
      (cl-letf (((symbol-function
                  'nucleo-completion--promote-regexp-only-candidate-p)
                 (lambda (_candidate)
                   (error "Fixed regexp-only priority needs no split"))))
        (pcase-let ((`(,before . ,after)
                     (nucleo-completion--split-regexp-only-candidates
                      candidates)))
          (if (eq priority 'before)
              (progn
                (should (eq before candidates))
                (should-not after))
            (should-not before)
            (should (eq after candidates))))))))

(ert-deftest nucleo-completion-fallback-keeps-input-order-without-sort-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-sort-ties-by-history nil)
        (nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-max-highlighted-completions 10))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _)
                 (error "Fallback must not call the Rust candidate API"))))
      (let ((all (nucleo-completion-all-completions
                  "fb" '("foo-baz" "fb" "foobar" "bar"))))
        (should (equal (nucleo-completion-tests--plain all)
                       '("foo-baz" "fb" "foobar")))
        (dolist (candidate all)
          (let ((faces (ensure-list (get-text-property 0 'face candidate))))
            (should-not (memq 'nucleo-completion-high-score-face faces))
            (should-not (memq 'nucleo-completion-low-score-face faces))))))))

(ert-deftest nucleo-completion-fallback-sort-ties-by-length-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-sort-ties-by-history nil)
        (nucleo-completion-sort-ties-by-length t)
        (nucleo-completion-sort-ties-alphabetically nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _)
                 (error "Fallback must not call the Rust candidate API"))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "fb" '("foo-baz" "fb" "foobar" "bar")))
                     '("fb" "foobar" "foo-baz"))))))

(ert-deftest nucleo-completion-fallback-sort-ties-alphabetically-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-sort-ties-by-history nil)
        (nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically t))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _)
                 (error "Fallback must not call the Rust candidate API"))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "a" '("beta" "alpha" "aardvark")))
                     '("aardvark" "alpha" "beta"))))))

(ert-deftest nucleo-completion-fallback-sort-skips-singleton-work-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (nucleo-completion-sort-ties-by-length t)
        (nucleo-completion-sort-ties-alphabetically t))
    (cl-letf (((symbol-function 'nucleo-completion--history-rank-table)
               (lambda (_prefix)
                 (error "singleton fallback results do not need history")))
              ((symbol-function 'nucleo-completion--fallback-alphabetical-key)
               (lambda (_candidate)
                 (error "singleton fallback results do not need sort keys"))))
      (should (equal (nucleo-completion--fallback-sort '("foo") "")
                     '("foo")))
      (should-not (nucleo-completion--fallback-sort nil "")))))

(ert-deftest nucleo-completion-fallback-sort-ties-history-before-length-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-sort-ties-by-history t)
        (nucleo-completion-sort-ties-by-length t)
        (nucleo-completion-sort-ties-alphabetically t)
        (minibuffer-history-variable 'nucleo-completion-tests-history)
        (nucleo-completion-tests-history '("alphabet" "alpha")))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil))
              ((symbol-function 'minibufferp)
               (lambda (&rest _) t))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _)
                 (error "Fallback must not call the Rust candidate API"))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "alp" '("alpaca" "alpha" "alphabet")))
                     '("alphabet" "alpha" "alpaca"))))))

(ert-deftest nucleo-completion-fallback-sort-ties-by-corfu-history-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-sort-ties-by-history t)
        (nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically nil)
        (corfu-history-mode t)
        (corfu-history '("alpha" "beta")))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil))
              ((symbol-function 'minibufferp)
               (lambda (&rest _) nil))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _)
                 (error "Fallback must not call the Rust candidate API"))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "a" '("beta" "alpha" "aardvark")))
                     '("alpha" "beta" "aardvark"))))))

(ert-deftest nucleo-completion-ensure-score-properties-fills-partial-test ()
  (let* ((scored (nucleo-completion--propertize-score "foo" 100))
         (plain "bar")
         (bundle (list (list scored plain) nil '(100 50)))
         (returned (nucleo-completion--bundle-candidates
                    (nucleo-completion--ensure-score-properties bundle))))
    (should (eq (car returned) scored))
    (should (equal (nucleo-completion--candidate-score (car returned))
                   100))
    (should (equal (nucleo-completion--candidate-score (cadr returned))
                   50))))

(ert-deftest nucleo-completion-ensure-score-properties-scans-once-test ()
  (let* ((scored (nucleo-completion--propertize-score "foo" 100))
         (plain "bar")
         (bundle (list (list scored plain) nil '(100 50)))
         (candidate-score (symbol-function 'nucleo-completion--candidate-score))
         (calls 0))
    (cl-letf (((symbol-function 'nucleo-completion--candidate-score)
               (lambda (candidate)
                 (setq calls (1+ calls))
                 (funcall candidate-score candidate))))
      (let ((returned (nucleo-completion--bundle-candidates
                       (nucleo-completion--ensure-score-properties bundle))))
        (should (eq (car returned) scored))
        (should (equal (nucleo-completion--candidate-score (cadr returned))
                       50))
        (should (= calls 3))))))

(ert-deftest nucleo-completion-ensure-score-properties-keeps-extra-candidates-test ()
  (let* ((bundle (list '("foo" "bar") nil '(100)))
         (returned (nucleo-completion--bundle-candidates
                    (nucleo-completion--ensure-score-properties bundle))))
    (should (equal (nucleo-completion-tests--plain returned)
                   '("foo" "bar")))
    (should (equal (nucleo-completion--candidate-score (car returned))
                   100))
    (should-not (nucleo-completion--candidate-score (cadr returned)))))

(ert-deftest nucleo-completion-sort-with-module-keeps-regexp-only-matches-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本")))))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  (cl-loop for candidate in candidates
                           when (string-match-p "roman" candidate)
                           collect (list candidate 128 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "nihon" '("日本語" "roman-nihon" "日本史")))
                     '("日本語" "日本史" "roman-nihon"))))))

(ert-deftest nucleo-completion-sort-with-module-appends-ascii-regexp-only-matches-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "ba")
                   "readable")))))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("org-babel-execute" 128 nil)
                    ("org-table-align" 96 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "org ba"
                       '("save-place-forget-unreadable-files"
                         "org-babel-execute"
                         "org-table-align")))
                     '("org-babel-execute"
                       "org-table-align"
                       "save-place-forget-unreadable-files"))))))

(ert-deftest nucleo-completion-regexp-only-merge-skips-work-without-extra-test ()
  (let ((bundle '(("roman-nihon") (("roman-nihon" 128 nil)) (128))))
    (cl-letf (((symbol-function 'nucleo-completion--regexp-only-candidates)
               (lambda (&rest _)
                 nil))
              ((symbol-function 'nucleo-completion--max-score)
               (lambda (&rest _)
                 (error "No regexp-only matches need no score lookup")))
              ((symbol-function 'nucleo-completion--split-regexp-only-candidates)
               (lambda (&rest _)
                 (error "No regexp-only matches need no split"))))
      (should (eq (nucleo-completion--merge-regexp-only-matches
                   "nihon" '("roman-nihon" "日本") bundle t)
                  bundle)))))

(ert-deftest nucleo-completion-regexp-only-merge-skips-unused-score-test ()
  (let ((nucleo-completion-highlight-score-bands nil)
        (bundle '(("roman-nihon") nil nil)))
    (cl-letf (((symbol-function 'nucleo-completion--regexp-only-candidates)
               (lambda (&rest _)
                 '("日本")))
              ((symbol-function 'nucleo-completion--max-score)
               (lambda (&rest _)
                 (error "Regexp-only merge needs no unused score"))))
      (pcase-let ((`(,candidates ,top-info ,full-scores)
                   (nucleo-completion--merge-regexp-only-matches
                    "nihon" '("roman-nihon" "日本") bundle nil)))
        (should (equal candidates '("日本" "roman-nihon")))
        (should-not top-info)
        (should-not full-scores)))))

(ert-deftest nucleo-completion-regexp-only-skips-score-property-without-score-band-test ()
  (let ((nucleo-completion-highlight-score-bands nil)
        (bundle '(("roman-nihon") (("roman-nihon" 128 nil)) (128))))
    (cl-letf (((symbol-function 'nucleo-completion--regexp-only-candidates)
               (lambda (&rest _)
                 '("日本")))
              ((symbol-function 'nucleo-completion--propertize-score)
               (lambda (&rest _)
                 (error "Score properties are only needed for score bands"))))
      (pcase-let ((`(,candidates ,_top-info ,full-scores)
                   (nucleo-completion--merge-regexp-only-matches
                    "nihon" '("roman-nihon" "日本") bundle nil)))
        (should (equal candidates '("日本" "roman-nihon")))
        (should (equal full-scores '(128 128)))))))

(ert-deftest nucleo-completion-regexp-only-score-candidates-test ()
  (pcase-let ((`(,candidates . ,scores)
               (nucleo-completion--regexp-only-score-candidates
                '("日本" "仮名") 7 t)))
    (should (equal (nucleo-completion-tests--plain candidates)
                   '("日本" "仮名")))
    (should (equal (nucleo-completion--candidate-score (car candidates))
                   7))
    (should (equal (nucleo-completion--candidate-score (cadr candidates))
                   7))
    (should (equal scores '(7 7))))
  (let ((original '("日本" "仮名")))
    (pcase-let ((`(,candidates . ,scores)
                 (nucleo-completion--regexp-only-score-candidates
                  original 7 nil)))
      (should (eq candidates original))
      (should (equal scores '(7 7))))))

(ert-deftest nucleo-completion-regexp-only-lazy-score-band-skips-top-info-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-max-highlighted-completions 10)
        (nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本")))))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("roman-nihon" 128 nil))
                  return-all-scores)))
              ((symbol-function 'nucleo-completion--regexp-only-top-info)
               (lambda (&rest _)
                 (error "Lazy score-band uses score properties"))))
      (let* ((all (nucleo-completion-all-completions
                   "nihon" '("roman-nihon" "日本")))
             (highlighted (funcall completion-lazy-hilit-fn
                                   (copy-sequence (car all)))))
        (should (equal (nucleo-completion-tests--plain all)
                       '("日本" "roman-nihon")))
        (should (nucleo-completion--candidate-score (car all)))
        (should (nucleo-completion-tests--high-score-face-p
                 (get-text-property 0 'face highlighted)))))))

(ert-deftest nucleo-completion-regexp-only-skips-top-info-when-unhighlighted-test ()
  (let ((nucleo-completion-max-highlighted-completions 0)
        (nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本")))))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("roman-nihon" 128 nil))
                  return-all-scores)))
              ((symbol-function 'nucleo-completion--regexp-only-top-info)
               (lambda (&rest _)
                 (error "Unhighlighted regexp-only matches need no top-info"))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "nihon" '("roman-nihon" "日本")))
                     '("日本" "roman-nihon"))))))

(ert-deftest nucleo-completion-regexp-only-skips-top-info-without-score-band-test ()
  (let ((nucleo-completion-highlight-score-bands nil)
        (nucleo-completion-max-highlighted-completions 10)
        (nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本")))))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("roman-nihon" 128 nil))
                  return-all-scores)))
              ((symbol-function 'nucleo-completion--regexp-only-top-info)
               (lambda (&rest _)
                 (error "Regexp-only top-info is only needed for score bands"))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "nihon" '("roman-nihon" "日本")))
                     '("日本" "roman-nihon"))))))

(ert-deftest nucleo-completion-sort-with-module-scores-regexp-only-matches-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本")))))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("roman-nihon" 128 nil) ("nihon-tail" 110 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "nihon" '("roman-nihon" "nihon-tail" "日本")))
                     '("日本" "roman-nihon" "nihon-tail"))))))

(ert-deftest nucleo-completion-sort-ties-by-length-test ()
  (let ((nucleo-completion-sort-ties-by-length t)
        (nucleo-completion-sort-ties-alphabetically nil))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (needle candidates ignore-case by-length alphabetically
                               limit &optional return-all-scores)
                 (should (equal needle "alp"))
                 (should (equal candidates '("alphabet" "alpha" "alpaca")))
                 (should-not ignore-case)
                 (should by-length)
                 (should-not alphabetically)
                 (should (= limit 0))
                 (nucleo-completion-tests--bundle
                  '(("alpaca" 11 nil) ("alpha" 10 nil) ("alphabet" 10 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion--module-filter
                      "alp" '("alphabet" "alpha" "alpaca") nil)
                     '("alpaca" "alpha" "alphabet"))))))

(ert-deftest nucleo-completion-sort-ties-alphabetically-test ()
  (let ((nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically t))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (needle candidates ignore-case by-length alphabetically
                               limit &optional return-all-scores)
                 (should (equal needle "a"))
                 (should (equal candidates '("beta" "alpha" "aardvark")))
                 (should-not ignore-case)
                 (should-not by-length)
                 (should alphabetically)
                 (should (= limit 0))
                 (nucleo-completion-tests--bundle
                  '(("alpha" 10 nil) ("beta" 10 nil) ("aardvark" 9 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion--module-filter
                      "a" '("beta" "alpha" "aardvark") nil)
                     '("alpha" "beta" "aardvark"))))))

(ert-deftest nucleo-completion-sort-ties-length-before-alphabetical-test ()
  (let ((nucleo-completion-sort-ties-by-length t)
        (nucleo-completion-sort-ties-alphabetically t))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (needle candidates ignore-case by-length alphabetically
                               limit &optional return-all-scores)
                 (should (equal needle "a"))
                 (should (equal candidates '("bbb" "aa" "ccc" "aaa")))
                 (should-not ignore-case)
                 (should by-length)
                 (should alphabetically)
                 (should (= limit 0))
                 (nucleo-completion-tests--bundle
                  '(("aa" 10 nil) ("aaa" 10 nil)
                    ("bbb" 10 nil) ("ccc" 10 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion--module-filter
                      "a" '("bbb" "aa" "ccc" "aaa") nil)
                     '("aa" "aaa" "bbb" "ccc"))))))

(ert-deftest nucleo-completion-history-ranking-strips-prefix-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (minibuffer-history-variable 'nucleo-completion-tests-history)
        (nucleo-completion-tests-history
         '("/tmp/alpha" 42 "/var/beta" "/tmp/alpha" "/tmp/gamma")))
    (cl-letf (((symbol-function 'minibufferp)
               (lambda (&rest _) t)))
      (should (equal (car (nucleo-completion--history-ranking
                           "/tmp/" '("beta" "gamma" "alpha")))
                     '(nil 1 0))))))

(ert-deftest nucleo-completion-history-ranking-uses-equal-string-key-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (rank-table (make-hash-table :test #'equal))
        (candidate (propertize "alpha" 'face 'bold)))
    (puthash "alpha" 0 rank-table)
    (cl-letf (((symbol-function 'nucleo-completion--history-rank-table)
               (lambda (_prefix) rank-table))
              ((symbol-function 'substring-no-properties)
               (lambda (&rest _)
                 (error "History lookup should not copy candidate keys"))))
      (should (equal (car (nucleo-completion--history-ranking
                           "" (list candidate "beta")))
                     '(0 nil))))))

(ert-deftest nucleo-completion-history-ranking-noops-outside-minibuffer-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (minibuffer-history-variable 'nucleo-completion-tests-history)
        (nucleo-completion-tests-history '("alpha")))
    (cl-letf (((symbol-function 'minibufferp)
               (lambda (&rest _) nil)))
      (should-not (nucleo-completion--history-ranking
                   "" '("alpha"))))))

(ert-deftest nucleo-completion-history-ranking-skips-singleton-test ()
  (let ((nucleo-completion-sort-ties-by-history t))
    (cl-letf (((symbol-function 'nucleo-completion--history-rank-table)
               (lambda (_prefix)
                 (error "singleton results do not need history ranks"))))
      (should-not (nucleo-completion--history-ranking "" nil))
      (should-not (nucleo-completion--history-ranking "" '("alpha"))))))

(ert-deftest nucleo-completion-history-rank-table-skips-empty-entries-test ()
  (cl-letf (((symbol-function 'make-hash-table)
             (lambda (&rest _)
               (error "Empty history entries need no hash table"))))
    (should-not (nucleo-completion--history-rank-table-from-entries nil))
    (should-not (nucleo-completion--history-rank-table-from-entries nil ""))))

(ert-deftest nucleo-completion-history-rank-table-skips-unusable-entries-test ()
  (cl-letf (((symbol-function 'make-hash-table)
             (lambda (&rest _)
               (error "Unusable history entries need no hash table"))))
    (should-not
     (nucleo-completion--history-rank-table-from-entries
      '(nil 42 "/var/beta")
      "/tmp/"))))

(ert-deftest nucleo-completion-history-rank-table-skips-size-scan-test ()
  (let ((original-make-hash-table (symbol-function 'make-hash-table)))
    (cl-letf (((symbol-function 'make-hash-table)
               (lambda (&rest args)
                 (should-not (memq :size args))
                 (apply original-make-hash-table args))))
      (should (nucleo-completion--history-rank-table-from-entries
               '("alpha" "beta"))))))

(ert-deftest nucleo-completion-history-ranking-uses-corfu-history-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (corfu-history-mode t)
        (corfu-history '("alpha" "beta")))
    (cl-letf (((symbol-function 'minibufferp)
               (lambda (&rest _) nil)))
      (should (equal (car (nucleo-completion--history-ranking
                           "" (list "beta"
                                    (propertize "alpha" 'face 'bold)
                                    "aardvark")))
                     '(1 0 nil))))))

(ert-deftest nucleo-completion-sort-ties-by-history-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically nil)
        (minibuffer-history-variable 'nucleo-completion-tests-history)
        (nucleo-completion-tests-history '("alpha" "beta")))
    (cl-letf (((symbol-function 'nucleo-completion--native-completion-results)
               (lambda (&rest _) 'nucleo-completion-unsupported-regexp))
              ((symbol-function 'nucleo-completion--module-supports-history-p)
               (lambda () t))
              ((symbol-function 'minibufferp)
               (lambda (&rest _) t))
              ((symbol-function 'nucleo-completion-candidates-with-history)
               (lambda (needle candidates ignore-case by-length alphabetically
                               history-ranks limit &optional return-all-scores)
                 (should (equal needle "a"))
                 (should (equal candidates '("beta" "alpha" "aardvark")))
                 (should-not ignore-case)
                 (should-not by-length)
                 (should-not alphabetically)
                 (should (equal history-ranks '(1 0 nil)))
                 (should (= limit 0))
                 (nucleo-completion-tests--bundle
                  '(("alpha" 10 nil) ("beta" 10 nil) ("aardvark" 9 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion--module-filter
                      "a" '("beta" "alpha" "aardvark") nil)
                     '("alpha" "beta" "aardvark"))))))

(ert-deftest nucleo-completion-sort-ties-by-corfu-history-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically nil)
        (corfu-history-mode t)
        (corfu-history '("alpha" "beta")))
    (cl-letf (((symbol-function 'nucleo-completion--native-completion-results)
               (lambda (&rest _) 'nucleo-completion-unsupported-regexp))
              ((symbol-function 'nucleo-completion--module-supports-history-p)
               (lambda () t))
              ((symbol-function 'minibufferp)
               (lambda (&rest _) nil))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _)
                 (error "Expected history-aware module call")))
              ((symbol-function 'nucleo-completion-candidates-with-history)
               (lambda (needle candidates ignore-case by-length alphabetically
                               history-ranks limit &optional return-all-scores)
                 (should (equal needle "a"))
                 (should (equal candidates '("beta" "alpha" "aardvark")))
                 (should-not ignore-case)
                 (should-not by-length)
                 (should-not alphabetically)
                 (should (equal history-ranks '(1 0 nil)))
                 (should (= limit 0))
                 (nucleo-completion-tests--bundle
                  '(("alpha" 10 nil) ("beta" 10 nil) ("aardvark" 9 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion--module-filter
                      "a" '("beta" "alpha" "aardvark") nil)
                     '("alpha" "beta" "aardvark"))))))

(ert-deftest nucleo-completion-sort-ties-by-history-old-module-fallback-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically nil)
        (minibuffer-history-variable 'nucleo-completion-tests-history)
        (nucleo-completion-tests-history '("aardvark" "alpha" "beta")))
    (cl-letf (((symbol-function 'nucleo-completion--native-completion-results)
               (lambda (&rest _) 'nucleo-completion-unsupported-regexp))
              ((symbol-function 'nucleo-completion--module-supports-history-p)
               (lambda () nil))
              ((symbol-function 'minibufferp)
               (lambda (&rest _) t))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (needle candidates ignore-case by-length alphabetically
                               limit &optional return-all-scores)
                 (should (equal needle "a"))
                 (should (equal candidates '("beta" "alpha" "aardvark")))
                 (should-not ignore-case)
                 (should-not by-length)
                 (should-not alphabetically)
                 (should (= limit 0))
                 (should return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("beta" 10 nil) ("alpha" 10 nil) ("aardvark" 9 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion--module-filter
                      "a" '("beta" "alpha" "aardvark") nil)
                     '("alpha" "beta" "aardvark"))))))

(ert-deftest nucleo-completion-sort-bundle-history-skips-unique-scores-test ()
  (let ((rank-table (make-hash-table :test #'equal))
        (bundle '(("beta" "alpha" "aardvark")
                  (("beta" 30 nil) ("alpha" 20 nil) ("aardvark" 10 nil))
                  (30 20 10))))
    (puthash "aardvark" 0 rank-table)
    (puthash "alpha" 1 rank-table)
    (puthash "beta" 2 rank-table)
    (cl-letf (((symbol-function 'sort)
               (lambda (&rest _)
                 (error "Unique scores need no history tie sort"))))
      (should (eq (nucleo-completion--sort-bundle-ties-by-history
                   bundle rank-table)
                  bundle)))))

(ert-deftest nucleo-completion-sort-top-info-history-skips-unique-scores-test ()
  (let ((rank-table (make-hash-table :test #'equal))
        (top-info '(("beta" 30 nil) ("alpha" 20 nil) ("aardvark" 10 nil))))
    (puthash "aardvark" 0 rank-table)
    (puthash "alpha" 1 rank-table)
    (puthash "beta" 2 rank-table)
    (cl-letf (((symbol-function 'sort)
               (lambda (&rest _)
                 (error "Unique top-info scores need no history tie sort"))))
      (should (eq (nucleo-completion--sort-top-info-ties-by-history
                   top-info rank-table)
                  top-info)))))

(ert-deftest nucleo-completion-sort-bundle-history-keeps-short-score-extra-test ()
  (let ((rank-table (make-hash-table :test #'equal))
        (bundle '(("beta" "alpha" "aardvark") nil (10 10))))
    (puthash "alpha" 0 rank-table)
    (puthash "beta" 1 rank-table)
    (should (equal (nucleo-completion--sort-bundle-ties-by-history
                    bundle rank-table)
                   '(("alpha" "beta" "aardvark") nil (10 10 nil))))))

(ert-deftest nucleo-completion-sort-bundle-history-sorts-missing-score-ties-test ()
  (let ((rank-table (make-hash-table :test #'equal))
        (bundle '(("beta" "alpha" "zeta" "aardvark")
                  nil
                  (30 20))))
    (puthash "aardvark" 0 rank-table)
    (puthash "zeta" 1 rank-table)
    (should (equal (nucleo-completion--sort-bundle-ties-by-history
                    bundle rank-table)
                   '(("beta" "alpha" "aardvark" "zeta")
                     nil
                     (30 20 nil nil))))))

(ert-deftest nucleo-completion-history-sort-before-reuses-rank-lookups-test ()
  (let ((rank-table (make-hash-table :test #'equal))
        (calls 0)
        (original-key
         (symbol-function 'nucleo-completion--history-candidate-key)))
    (puthash "alpha" 1 rank-table)
    (puthash "beta" 0 rank-table)
    (cl-letf (((symbol-function 'nucleo-completion--history-candidate-key)
               (lambda (candidate)
                 (setq calls (1+ calls))
                 (funcall original-key candidate))))
      (should-not
       (nucleo-completion--history-sort-before-p
        "alpha" 10 0 "beta" 10 1 rank-table))
      (should (= calls 2)))))

(ert-deftest nucleo-completion-sort-ties-with-scores-uses-module-test ()
  (let ((nucleo-completion-sort-ties-by-length t)
        (nucleo-completion-sort-ties-alphabetically t))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (needle candidates ignore-case by-length alphabetically
                               limit &optional return-all-scores)
                 (should (equal needle "a"))
                 (should (equal candidates '("bbb" "aa" "ccc" "aaa")))
                 (should-not ignore-case)
                 (should by-length)
                 (should alphabetically)
                 (should (= limit 0))
                 (should return-all-scores)
                 (nucleo-completion-tests--bundle
                  '(("aa" 10 nil) ("aaa" 10 nil)
                    ("bbb" 10 nil) ("ccc" 10 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion--module-filter-with-scores
                      "a" '("bbb" "aa" "ccc" "aaa") nil)
                     '(("aa" . 10) ("aaa" . 10)
                       ("bbb" . 10) ("ccc" . 10)))))))

(provide 'nucleo-completion-ranking-tests)
;;; nucleo-completion-ranking-tests.el ends here
