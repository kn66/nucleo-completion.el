;;; nucleo-completion-ranking-tests.el --- Candidate ranking tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-regexp-only-match-priority-test ()
  (let* ((nucleo-completion-regexp-functions
          (list (lambda (term)
                  (when (string= term "nihon") "日本\\|readable"))))
         (ascii (concat "readable" (string #x200000)))
         (table (list ascii "roman-nihon" "日本")))
    (nucleo-completion-tests--with-mock-candidates '(("roman-nihon" 128 nil))
      (dolist (case (list (list 'non-ascii "日本" "roman-nihon" ascii)
                          (list 'before ascii "日本" "roman-nihon")
                          (list 'after "roman-nihon" ascii "日本")))
        (let ((nucleo-completion-regexp-only-match-priority (car case)))
          (should (equal (nucleo-completion-tests--plain
                          (nucleo-completion-all-completions "nihon" table))
                         (cdr case))))))))

(ert-deftest nucleo-completion-fallback-keeps-input-order-without-sort-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-sort-ties-by-history nil)
        (nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-max-highlighted-completions 10))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil))
              ((symbol-function 'nucleo-completion-scan)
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
              ((symbol-function 'nucleo-completion-scan)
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
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (error "Fallback must not call the Rust candidate API"))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "a" '("beta" "alpha" "aardvark")))
                     '("aardvark" "alpha" "beta"))))))

(ert-deftest nucleo-completion-fallback-sort-stable-ties-test ()
  (let ((completion-ignore-case t)
        (nucleo-completion-sort-ties-by-history nil)
        (nucleo-completion-sort-ties-by-length t)
        (nucleo-completion-sort-ties-alphabetically t)
        (candidates (list "Zoo" "ant" "ox" "ANT" "ape")))
    (should (equal (nucleo-completion--fallback-sort candidates "")
                   '("ox" "ant" "ANT" "ape" "Zoo")))
    (should (equal candidates '("Zoo" "ant" "ox" "ANT" "ape")))
    (should (equal (nucleo-completion--fallback-sort '("foo") "") '("foo")))
    (should-not (nucleo-completion--fallback-sort nil ""))))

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
              ((symbol-function 'nucleo-completion-scan)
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
              ((symbol-function 'nucleo-completion-scan)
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
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                return-all-scores &rest _options)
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
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                return-all-scores &rest _options)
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

(ert-deftest nucleo-completion-sort-native-score-ties-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-ignore-case nil)
        (nucleo-completion-sort-ties-by-history nil)
        (table '("alpc" "alpaaaa" "alpb" "miss")))
    (dolist (case '((nil nil "alpc" "alpaaaa" "alpb")
                    (t nil "alpc" "alpb" "alpaaaa")
                    (nil t "alpaaaa" "alpb" "alpc")
                    (t t "alpb" "alpc" "alpaaaa")))
      (let ((nucleo-completion-sort-ties-by-length (car case))
            (nucleo-completion-sort-ties-alphabetically (cadr case)))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions "alp" table))
                       (cddr case)))))))

(ert-deftest nucleo-completion-history-ranking-strips-prefix-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (minibuffer-history-variable 'nucleo-completion-tests-history)
        (nucleo-completion-tests-history
         '("/tmp/alpha" 42 "/var/beta" "/tmp/alpha" "/tmp/gamma")))
    (cl-letf (((symbol-function 'minibufferp)
               (lambda (&rest _) t)))
      (should (equal (nucleo-completion--history-ranking
                      (nucleo-completion--history-rank-table "/tmp/")
                      '("beta" "gamma" "alpha"))
                     '(nil 1 0))))))

(ert-deftest nucleo-completion-history-ranking-noops-outside-minibuffer-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (corfu-history-mode nil)
        (minibuffer-history-variable 'nucleo-completion-tests-history)
        (nucleo-completion-tests-history '("alpha")))
    (with-temp-buffer
      (should-not (nucleo-completion--history-ranking
                   (nucleo-completion--history-rank-table "")
                   '("alpha" "beta"))))))

(ert-deftest nucleo-completion-history-ranking-ignores-unusable-entries-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (corfu-history-mode t)
        (corfu-history '(nil 42 "/var/beta")))
    (with-temp-buffer
      (should-not (nucleo-completion--history-ranking
                   (nucleo-completion--history-rank-table "/tmp/")
                   '("alpha" "beta"))))))

(ert-deftest nucleo-completion-history-ranking-uses-corfu-history-test ()
  (let ((nucleo-completion-sort-ties-by-history t)
        (corfu-history-mode t)
        (corfu-history '("alpha" "beta")))
    (cl-letf (((symbol-function 'minibufferp)
               (lambda (&rest _) nil)))
      (should (equal (nucleo-completion--history-ranking
                      (nucleo-completion--history-rank-table "")
                      (list "beta"
                            (propertize "alpha" 'face 'bold)
                            "aardvark"))
                     '(1 0 nil))))))

(ert-deftest nucleo-completion-sort-native-ties-by-minibuffer-history-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion-sort-ties-by-history t)
        (nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically nil)
        (minibuffer-history-variable 'nucleo-completion-tests-history)
        (nucleo-completion-tests-history '("zig-alp" "alpb" "alpc")))
    (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t)))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "alp" '("alpc" "alpb" "zig-alp")))
                     '("alpb" "alpc" "zig-alp"))))))

(ert-deftest nucleo-completion-sort-native-ties-by-corfu-history-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion-sort-ties-by-history t)
        (nucleo-completion-sort-ties-by-length nil)
        (nucleo-completion-sort-ties-alphabetically nil)
        (corfu-history-mode t)
        (corfu-history '("zig-alp" "alpb" "alpc")))
    (with-temp-buffer
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "alp" '("alpc" "alpb" "zig-alp")))
                     '("alpb" "alpc" "zig-alp"))))))

(ert-deftest nucleo-completion-native-filter-keeps-scores-in-candidate-order-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let* ((nucleo-completion-sort-ties-by-history nil)
         (nucleo-completion-sort-ties-by-length t)
         (nucleo-completion-sort-ties-alphabetically t)
         (completion-ignore-case nil)
         (bundle (nucleo-completion--module-completion-results
                  "" "alp" '("zig-alp" "alpc" "alpaaaa" "alpb" "miss") nil 0 t))
         (candidates (nucleo-completion--bundle-candidates bundle))
         (scores (nucleo-completion--bundle-full-scores bundle)))
    (should (equal candidates '("alpb" "alpc" "alpaaaa" "zig-alp")))
    (should (equal scores (mapcar #'nucleo-completion--candidate-score candidates)))
    (should (= (nth 0 scores) (nth 1 scores) (nth 2 scores)))
    (should (> (car scores) (nth 3 scores)))))

(provide 'nucleo-completion-ranking-tests)
;;; nucleo-completion-ranking-tests.el ends here
