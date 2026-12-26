;;; nucleo-completion-main-tests.el --- Completion style and lifecycle tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-operator-repeat-tab-test ()
  "A name inserted by TAB must not become a new operator query."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (this-command 'completion-at-point)
        (last-command 'completion-at-point))
    (dolist (name '("!foo" "^foo" "foo$" "a !foo"))
      (let* ((table (list name "bar"))
             (first (completion-try-completion "fo" table nil 2))
             ;; Emacs normally removes text properties on insertion.
             (input (substring-no-properties (car first)))
             (pos (cdr first)))
        (should (equal first (cons name (length name))))
        (should (eq t (completion-try-completion input table nil pos)))
        (should (equal (completion-all-completions input table nil pos)
                       (list name)))
        (should (eq t (completion-try-completion input table nil pos)))))))

(ert-deftest nucleo-completion-empty-operator-repeat-tab-test ()
  "TAB from an empty field keeps a unique operator name literal."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (this-command 'completion-at-point)
        (last-command 'self-insert-command))
    (dolist (name '("!foo" "^foo" "foo$" "a !foo"))
      (let* ((table (list name))
             (first (completion-try-completion "" table nil 0)))
        (should (equal first (cons name (length name))))
        (let ((last-command this-command))
          (should (eq t (completion-try-completion (car first) table nil (cdr first))))
          (should (equal (completion-all-completions name table nil (length name))
                         table)))
        (should-not (completion-try-completion name table nil (length name)))))))

(ert-deftest nucleo-completion-icomplete-operator-repeat-tab-test ()
  "Icomplete's preview between TABs must keep the inserted name literal."
  (skip-unless (nucleo-completion--module-ready-p))
  (require 'icomplete)
  (with-temp-buffer
    (let* ((completion-styles '(nucleo))
           (table (list "!foo" "bar"))
           (this-command 'completion-at-point)
           (last-command 'self-insert-command)
           (first (completion-try-completion "fo" table nil 2)))
      (insert (car first))
      ;; Icomplete runs in post-command-hook before last-command changes.
      (let ((completion-in-region--data (list (point-min) (point-max) table nil))
            (completion-all-sorted-completions nil)
            (icomplete-vertical-mode nil)
            (non-essential t))
        (icomplete-completions (buffer-string) table nil t)
        (should (equal (car completion-all-sorted-completions) "!foo")))
      (let ((last-command this-command))
        (should (eq t (completion-try-completion (buffer-string) table nil 4)))))))

(ert-deftest nucleo-completion-interrupted-retyped-operator-test ()
  "An interrupted search must not treat retyped operators as a TAB insertion."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((table (list "!foo" "bar"))
        (this-command 'completion-at-point)
        (last-command 'completion-at-point))
    (should (equal (nucleo-completion-try-completion "fo" table nil 2) '("!foo" . 4)))
    (should (eq t (nucleo-completion-try-completion "!foo" table nil 4)))
    (dolist (pending '(t nil))
      (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) pending))
                ((symbol-function 'nucleo-completion-scan)
                 (lambda (&rest _) '(nucleo-completion-interrupted))))
        (should (eq t (nucleo-completion-try-completion "!foo" table nil 4)))
        (let ((last-command 'self-insert-command))
          (should-not (nucleo-completion-try-completion "!foo" table nil 4))
          (should-not (nucleo-completion-all-completions "!foo" table nil 4)))))
    (let ((last-command 'self-insert-command))
      (should (equal (nucleo-completion-try-completion "!foo" table nil 4)
                     '("bar" . 3))))))

(ert-deftest nucleo-completion-retyped-operator-test ()
  "Typing the same name again starts a new query even without live completion."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (table '("!foo" "bar"))
        (this-command 'completion-at-point)
        (last-command 'self-insert-command))
    (should (equal (completion-try-completion "fo" table nil 2) '("!foo" . 4)))
    (let ((last-command 'completion-at-point))
      (should (eq t (completion-try-completion "!foo" table nil 4))))
    (should (equal (completion-try-completion "!foo" table nil 4) '("bar" . 3)))))

(ert-deftest nucleo-completion-operator-query-after-table-change-test ()
  "Typed operators still apply, including after the inserted name disappears."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (this-command 'completion-at-point)
        (last-command 'completion-at-point)
        (table (list "!foo" "bar")))
    (should (equal (completion-all-completions "!foo" table nil 4) '("bar")))
    (should (equal (completion-try-completion "fo" table nil 2) '("!foo" . 4)))
    (should (equal (completion-try-completion "!foo" (copy-sequence table) nil 4)
                   '("bar" . 3)))
    (should (equal (completion-try-completion "fo" table nil 2) '("!foo" . 4)))
    (setcar table "foobar")
    (should (equal (completion-try-completion "!foo" table nil 4) '("bar" . 3)))))

(ert-deftest nucleo-completion-raw-byte-repeat-tab-test ()
  "A filename inserted by TAB must still be a valid completion query."
  (let* ((completion-styles '(nucleo))
         (name (concat "foo" (string #x3fffff) "bar.txt"))
         (table (list name)))
    (dolist (nucleo-completion-scrub-non-unicode-candidates '(nil t))
      (let ((first (completion-try-completion "fb" table nil 2)))
        (should (equal first (cons name (length name))))
        (should (eq t (completion-try-completion
                       (car first) table nil (cdr first))))))))

(ert-deftest nucleo-completion-raw-byte-filter-test ()
  "Keep distinct filename bytes even when candidate scrubbing is enabled."
  (let* ((completion-styles '(nucleo))
         (nucleo-completion-languages '(japanese))
         (query (concat "foo" (string #x3fffff)))
         (name (concat query "bar.txt"))
         (table (list (concat "foo" (string #x3ffffe) "bar.txt") name)))
    (dolist (nucleo-completion-scrub-non-unicode-candidates '(nil t))
      (let ((matches (completion-all-completions query table nil (length query))))
        (should (equal matches (list name))))
      (should (equal (completion-try-completion query table nil (length query))
                     (cons name (length name)))))))

(ert-deftest nucleo-completion-raw-byte-lazy-highlight-test ()
  "A delayed callback must still treat the caret as a literal filename byte."
  (let* ((completion-styles '(nucleo))
         (completion-lazy-hilit t)
         (completion-lazy-hilit-fn nil)
         (query (concat "^" (string #x3fffff)))
         (name (concat query ".txt"))
         (matches (completion-all-completions query (list name) nil 2))
         (row (funcall completion-lazy-hilit-fn (copy-sequence (car matches)))))
    (should (equal row name))
    (should (get-text-property 0 'face row))
    (should (get-text-property 1 'face row))))

(ert-deftest nucleo-completion-native-reload-test ()
  "Reload the Lisp package without initializing the native module again."
  (skip-unless (and nucleo-completion--loaded-module-file
                    (nucleo-completion--module-ready-p)))
  (with-temp-buffer
    (let ((status
           (call-process
            (expand-file-name invocation-name invocation-directory)
            nil t nil "-Q" "--batch" "-L" nucleo-completion--directory
            "-l" "ert" "--eval"
            (prin1-to-string
             `(progn
                (setq load-prefer-newer t
                      nucleo-completion-module-file ,nucleo-completion--loaded-module-file)
                (require 'nucleo-completion)
                (should (nucleo-completion--module-ready-p))
                (let ((file nucleo-completion--loaded-module-file)
                      (matcher (symbol-function 'nucleo-completion-scan)))
                  (dotimes (_ 2)
                    (unload-feature 'nucleo-completion)
                    (setq nucleo-completion-module-file file)
                    (require 'nucleo-completion)
                    (should-not nucleo-completion-module-load-errors)
                    (should (featurep 'nucleo-completion-module))
                    (should (eq matcher (symbol-function 'nucleo-completion-scan)))
                    (should (equal file nucleo-completion--loaded-module-file))
                    (let ((nucleo-completion-languages '(japanese chinese korean)))
                      (dolist (pair '(("kensaku" "検索") ("zhongguo" "中国") ("ㄱㅅ" "감사")))
                        (should (equal (nucleo-completion-all-completions
                                        (car pair) (list "other" (cadr pair)))
                                       (cdr pair)))))
                    (should (nucleo-completion--module-ready-p))
                    (should (equal (nucleo-completion-all-completions
                                    "^foo" '("foo" "xfoo"))
                                   '("foo"))))))))))
      (unless (equal status 0)
        (ert-fail (buffer-string))))))

(ert-deftest nucleo-completion-unload-test ()
  ;; Unloading here would remove definitions used by the remaining tests.
  (with-temp-buffer
    (let ((status
           (call-process
            (expand-file-name invocation-name invocation-directory)
            nil t nil "-Q" "--batch" "-L" nucleo-completion--directory
            "--eval" "(setq load-prefer-newer t)"
            "-l" "nucleo-completion" "-l" "ert" "--eval"
            (prin1-to-string
             '(progn
                (should-not (featurep 'nucleo-completion-install))
                (should-not (featurep 'nucleo-completion-isearch))
                (nucleo-completion-query-history-mode 1)
                (should-not (featurep 'corfu))
                (nucleo-completion-isearch-mode 1)
                (should (featurep 'nucleo-completion-isearch))
                (should-not (featurep 'nucleo-completion-install))
                (cl-letf (((symbol-function 'nucleo-completion--dynamic-modules-supported-p)
                           (lambda () nil)))
                  (should-error (nucleo-completion-install-module) :type 'user-error))
                (should (featurep 'nucleo-completion-install))
                (setq completion-lazy-hilit t)
                (with-temp-buffer
                  (nucleo-completion-all-completions "fo" '("foo")))
                (should (functionp completion-lazy-hilit-fn))
                ;; A preview can restore an older callback before unloading.
                (let ((saved completion-lazy-hilit-fn))
                  (nucleo-completion-all-completions "ba" '("bar"))
                  (should-not (eq saved completion-lazy-hilit-fn))
                  (setq completion-lazy-hilit-fn saved))
                (let ((search-ring nil)
                      (isearch-regexp nil)
                      (isearch-forward t)
                      (isearch-regexp-function #'word-search-regexp))
                  (isearch-update-ring "bar")
                  (setq isearch-regexp-function #'nucleo-completion--isearch-regexp)
                  (isearch-update-ring "foo")
                  (unload-feature 'nucleo-completion)
                  (should-not isearch-regexp-function)
                  (isearch-update-from-string-properties (cadr search-ring))
                  (should (eq isearch-regexp-function #'word-search-regexp))
                  ;; A stale function makes Isearch fall back to word search.
                  (isearch-update-from-string-properties (car search-ring))
                  (with-temp-buffer
                    (insert "foobar foo")
                    (goto-char (point-min))
                    (should (= (funcall (isearch-search-fun-default)
                                        "foo" (point-max) t)
                               4))))
                (should-not (get 'nucleo-completion--isearch-regexp
                                 'isearch-message-prefix))
                (should (bound-and-true-p completion-lazy-hilit))
                (should-not completion-lazy-hilit-fn)
                (when (fboundp 'completion-lazy-hilit)
                  (should (equal (completion-lazy-hilit "foo") "foo")))
                (should-not (featurep 'nucleo-completion))
                (should-not (featurep 'nucleo-completion-filter))
                (should-not (featurep 'nucleo-completion-native))
                (should-not (fboundp 'nucleo-completion--filter-completions))
                (should-not (fboundp 'nucleo-completion--module-results))
                (should-not (featurep 'nucleo-completion-query-history))
                (should-not (featurep 'nucleo-completion-corfu))
                (should-not (advice-member-p 'nucleo-completion--read-query 'completing-read))
                (should-not (advice-member-p 'nucleo-completion--region-query 'completion-in-region))
                (should-not (advice-member-p 'nucleo-completion--corfu-compute 'corfu--compute))
                (should-not (advice-member-p 'nucleo-completion--corfu-setup 'corfu--setup))
                (should-not (advice-member-p 'nucleo-completion--corfu-insert 'corfu--insert))
                (should-not (advice-member-p 'nucleo-completion--corfu-exit 'corfu--exit-function))
                (should-not (featurep 'nucleo-completion-state))
                (should-not (fboundp 'nucleo-completion--record-current-result))
                (should-not (featurep 'nucleo-completion-highlight))
                (should-not (featurep 'nucleo-completion-ranking))
                (should-not (featurep 'nucleo-completion-match))
                (should-not (featurep 'nucleo-completion-core))
                (should-not (fboundp 'nucleo-completion--candidate-score))
                (should-not (featurep 'nucleo-completion-language))
                (should-not (fboundp 'nucleo-completion--regexp-expanders))
                (should-not (featurep 'nucleo-completion-loader))
                (should-not (fboundp 'nucleo-completion--module-ready-p))
                (should-not (fboundp 'nucleo-completion-highlight))
                (should-not (featurep 'nucleo-completion-install))
                (should-not (featurep 'nucleo-completion-isearch))
                (should-not (advice-member-p 'nucleo-completion--isearch-retry
                                             'isearch-search-and-update))
                (should-not (advice-member-p
                             'nucleo-completion--isearch-restore-properties
                             'isearch-update-from-string-properties))
                (should-not (memq 'nucleo-completion--isearch-enable-expansion
                                  isearch-mode-hook))
                (should-not (assq 'nucleo completion-styles-alist))
                (should-not (get 'nucleo 'completion--adjust-metadata))
                ;; A later registration under the same name belongs to its owner.
                (require 'nucleo-completion)
                (should (featurep 'nucleo-completion-loader))
                (should (featurep 'nucleo-completion-language))
                (let ((nucleo-completion-languages nil)
                      (nucleo-completion-regexp-functions
                       (list (lambda (term) (when (equal term "kensaku") "検索")))))
                  (should (equal (nucleo-completion-all-completions
                                  "foo kensaku" '("foo検索" "foo" "検索"))
                                 '("foo検索"))))
                ;; The child Emacs runs without Corfu's special variables.
                (defvar corfu-history-mode)
                (defvar corfu-history)
                (let ((nucleo-completion-sort-ties-by-history t)
                      (nucleo-completion-sort-ties-alphabetically t)
                      (corfu-history-mode t)
                      (corfu-history '("foz")))
                  (should (equal (nucleo-completion-all-completions
                                  "fo" '("fob" "foz" "foa"))
                                 '("foz" "foa" "fob"))))
                (should (fboundp 'nucleo-completion--module-ready-p))
                (should (equal-including-properties
                         (nucleo-completion-highlight "fb" (copy-sequence "foo-bar"))
                         #("foo-bar" 0 1 (face completions-common-part)
                           4 5 (face completions-common-part))))
                (let ((replacement '(nucleo ignore ignore "Replacement")))
                  (push replacement completion-styles-alist)
                  (put 'nucleo 'completion--adjust-metadata #'identity)
                  (nucleo-completion-all-completions "fo" '("foo"))
                  (setq completion-lazy-hilit-fn #'identity)
                  (unload-feature 'nucleo-completion)
                  (should (bound-and-true-p completion-lazy-hilit))
                  (should (eq completion-lazy-hilit-fn #'identity))
                  (should (eq (assq 'nucleo completion-styles-alist) replacement))
                  (should (eq (get 'nucleo 'completion--adjust-metadata)
                              #'identity))))))))
      (unless (equal status 0)
        (ert-fail (buffer-string))))))

(ert-deftest nucleo-completion-maybe-prompt-module-install-test ()
  (let ((nucleo-completion-module-install-policy 'prompt)
        (nucleo-completion--module-install-prompted nil)
        called)
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil))
              ((symbol-function 'nucleo-completion--module-install-triple)
               (lambda () "x86_64-unknown-linux-gnu"))
              ((symbol-function 'nucleo-completion-install-module)
               (lambda (&rest _args)
                 (setq called t))))
      (let ((noninteractive nil))
        (nucleo-completion--maybe-prompt-module-install))
      (should called)
      (should nucleo-completion--module-install-prompted))))

(ert-deftest nucleo-completion-maybe-prompt-skips-explicit-install-command-test ()
  (let ((nucleo-completion-module-install-policy 'prompt)
        (nucleo-completion--module-install-prompted nil)
        called)
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil))
              ((symbol-function 'nucleo-completion--module-install-triple)
               (lambda () "x86_64-unknown-linux-gnu"))
              ((symbol-function 'nucleo-completion-install-module)
               (lambda (&rest _args)
                 (setq called t))))
      (let ((noninteractive nil))
        (dolist (command '(nucleo-completion-install-module
                           nucleo-completion-ensure-module
                           nucleo-completion-diagnose))
          (let ((this-command command))
            (nucleo-completion--maybe-prompt-module-install))))
      (should-not called)
      (should-not nucleo-completion--module-install-prompted))))

(ert-deftest nucleo-completion-diagnose-fallback-test ()
  (let ((nucleo-completion-module-file "/missing/nucleo.so")
        (nucleo-completion-module-load-errors '(("/missing/nucleo.so" . "Missing binary")))
        (nucleo-completion-required-module-version "incompatible"))
    (with-temp-buffer
      (setq-local nucleo-completion-languages '(japanese korean))
      (setq-local corfu-mode t)
      (save-window-excursion
        (call-interactively #'nucleo-completion-diagnose)
        (with-current-buffer "*Nucleo Completion Diagnostics*"
          (let ((report (buffer-string)))
            (dolist (text '("Lisp fallback" "japanese, korean" "Missing binary"
                            "nucleo-completion-module-file"))
              (should (string-search text report)))
            (should (string-match-p "Corfu +Enabled" report))))))))

(ert-deftest nucleo-completion-diagnose-native-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (save-window-excursion
    (nucleo-completion-diagnose)
    (with-current-buffer "*Nucleo Completion Diagnostics*"
      (should (string-match-p "Matcher +Rust" (buffer-string)))
      (should (string-search nucleo-completion-required-module-version (buffer-string)))
      (when nucleo-completion--loaded-module-file
        (should (string-search nucleo-completion--loaded-module-file (buffer-string)))))))

(ert-deftest nucleo-completion-custom-group-test ()
  (let ((members (get 'nucleo-completion 'custom-group)))
    (dolist (symbol '(nucleo-completion-max-highlighted-completions
                      nucleo-completion-regexp-functions
                      nucleo-completion-report-regexp-function-errors
                      nucleo-completion-regexp-minimum-term-length
                      nucleo-completion-regexp-only-match-priority
                      nucleo-completion-scrub-non-unicode-candidates
                      nucleo-completion-sort-ties-by-history
                      nucleo-completion-sort-ties-by-length
                      nucleo-completion-sort-ties-alphabetically
                      nucleo-completion-highlight-score-bands
                      nucleo-completion-high-score-ratio
                      nucleo-completion-high-score-emphasis
                      nucleo-completion-report-module-load-errors
                      nucleo-completion-module-directory
                      nucleo-completion-module-release-repository
                      nucleo-completion-module-release-tag
                      nucleo-completion-module-install-policy))
      (should (member (list symbol 'custom-variable) members)))))

(ert-deftest nucleo-completion-removed-optimization-options-test ()
  (dolist (symbol '(nucleo-completion-persistent-regexp-cache-size
                    nucleo-completion-long-candidate-threshold
                    nucleo-completion-long-candidate-regexp-threshold
                    nucleo-completion-long-candidate-highlight-threshold))
    (should-not (custom-variable-p symbol))))

(ert-deftest nucleo-completion-table-inherits-regexp-list-test ()
  (let ((completion-regexp-list '("keep"))
        (candidates '("foo-keep" "foo-drop" "bar-keep")))
    (cl-labels ((table (string pred action)
                  (complete-with-action action candidates string pred)))
      (should (equal (nucleo-completion-all-completions "" #'table)
                     '("foo-keep" "bar-keep")))
      (should (equal (nucleo-completion-all-completions "fo" #'table)
                     '("foo-keep")))
      (should (equal (nucleo-completion-try-completion "fo" #'table nil 2)
                     '("foo-keep" . 8))))))

(ert-deftest nucleo-completion-initial-data-plain-prefix-test ()
  "Check unquoted text after a plain prefix and respect default properties."
  (let* ((decorated (propertize "abc" 'face 'bold))
         (quoted (propertize "caf%C3%A9" 'completion--unquoted "café"))
         (table (list "" "plain" decorated quoted)))
    (should (equal (nucleo-completion--initial-completion-data "" table nil)
                   '(("" "plain" "abc" "café"))))
    (let ((default-text-properties '(completion--unquoted "default")))
      (should (equal (nucleo-completion--initial-completion-data
                      "" '("plain") nil)
                     '(("default")))))))

(ert-deftest nucleo-completion-initial-data-quoted-mixed-table-test ()
  "An unquoted string can precede entries that still require Emacs filtering."
  (let* ((quoted (propertize "caf%C3%A9" 'completion--unquoted "café"))
         (plain (list "one" "two"))
         (mixed (list quoted 'other '("entry" . 1))))
    (should (eq (car (nucleo-completion--initial-completion-data "" plain nil))
                plain))
    (should (equal (nucleo-completion--initial-completion-data "" mixed nil)
                   '(("café" "other" "entry"))))
    (should (eq (car mixed) quoted))
    (should (equal (car mixed) "caf%C3%A9"))))

(ert-deftest nucleo-completion-mixed-table-test ()
  (let ((completion-styles '(nucleo))
        (table '("alpha" ("alpha2" . 2) alpha3 "beta")))
    (should (equal (sort (completion-all-completions "al" table nil 2)
                         #'string<)
                   '("alpha" "alpha2" "alpha3")))))

(ert-deftest nucleo-completion-try-native-normalization-test ()
  "TAB must account for matches added by Nucleo's Unicode normalization."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (table '("étoile" "earth")))
    (should (equal (sort (completion-all-completions "e" table nil 1) #'string<)
                   '("earth" "étoile")))
    (should (equal (completion-try-completion "e" table nil 1) '("e" . 1)))
    (should (equal (completion-try-completion "eto" table nil 3)
                   '("étoile" . 6)))))

(ert-deftest nucleo-completion-try-normalized-common-prefix-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (table '("café-one" "café-two")))
    (should (equal (completion-try-completion "cafe" table nil 4)
                   '("café-" . 5)))
    ;; Both match, but the final o is outside their common prefix.
    (should (equal (completion-try-completion
                    "cafeo" '("café-xxx-one" "café-xxx-two") nil 5)
                   '("cafeo" . 5)))))

(ert-deftest nucleo-completion-try-common-prefix-round-trip-test ()
  "A shared prefix must not turn into a query that discards the matches."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-flex-nospace nil))
    (dolist (example '(("foo" "foo !bar1" "foo !bar2")
                       ("foo" "foo ^bar1" "foo ^bar2")
                       ("a" "afoo$1" "afoo$2")
                       ("a" "^abc1" "^abc2")))
      (pcase-let* ((`(,query . ,table) example)
                   (point (length query))
                   (before (completion-all-completions query table nil point))
                   (`(,input . ,pos) (completion-try-completion query table nil point)))
        (ert-info ((format "Input %S became %S" query input))
          (should (= (length before) 2))
          (should (equal (completion-all-completions input table nil pos) before))
          (should (equal (cons input pos) (cons query point))))))
    ;; An interior dollar sign does not start a suffix constraint.
    (should (equal (completion-try-completion "foo" '("foo$bar1" "foo$bar2") nil 3)
                   '("foo$bar" . 7)))))

(ert-deftest nucleo-completion-try-combining-mark-common-prefix-test ()
  "TAB keeps a base and its combining mark together, even before a shared suffix."
  (let ((completion-styles '(nucleo))
        (completion-flex-nospace nil))
    (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                 (lambda () native)))
        (pcase-dolist (`(,query ,table ,expected)
                       '(("し" ("しらは\u3099" "しらは\u309a") ("し" . 1))
                         ("foo" ("fooは\u3099.txt" "fooは\u309a.txt") ("foo" . 3))
                         ("foo" ("xfooは\u3099.txt" "yfooは\u309a.txt") ("foo" . 3))
                         ("c" ("cafe\u0301.txt" "cafe\u0300.txt") ("c" . 1))
                         ("foo" ("x" "fooは\u30991" "fooは\u30992") ("fooは\u3099" . 5))))
          (ert-info ((format "Native %S, candidates %S" native table))
            (let* ((point (length query))
                   (before (completion-all-completions query table nil point))
                   (result (completion-try-completion query table nil point)))
              (should (equal result expected))
              (should (= (length before) 2))
              (should (equal (completion-all-completions
                              (car result) table nil (cdr result))
                             before)))))))))

(ert-deftest nucleo-completion-accented-case-fold-test ()
  "Ignoring case keeps the micro sign in an accented fuzzy match."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-ignore-case t)
        (table '("café-µm.txt" "cafe-µm.txt")))
    (should (equal (completion-try-completion "éµ" table nil 2)
                   '("café-µm.txt" . 11)))))

(ert-deftest nucleo-completion-stroked-letter-repeat-test ()
  "Case-insensitive completion still accepts an inserted stroked letter."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-ignore-case t))
    (dolist (name '("Ⱥ.txt" "Ⱦ.txt"))
      (let* ((table (list name))
             (first (completion-try-completion "txt" table nil 3)))
        (should (equal first (cons name (length name))))
        (should (eq t (completion-try-completion (car first) table nil (cdr first))))
        (should (equal (completion-all-completions name table nil (length name))
                       table))))))

(ert-deftest nucleo-completion-unicode-case-prefix-test ()
  "TAB preserves both candidates when Emacs knows a newer case pair."
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let ((completion-styles '(nucleo))
          (completion-ignore-case t)
          (table '("aaƛ-1" "aaꟜ-2"))
          (case-table (copy-case-table (standard-case-table))))
      ;; Supply the Unicode 16 pair even on older Emacs versions.
      (set-case-syntax-pair ?Ƛ ?ƛ case-table)
      (set-case-table case-table)
      (cl-letf (((symbol-function 'standard-case-table) (lambda () case-table)))
        (let ((result (completion-try-completion "a" table nil 1)))
          (should (equal result '("aa" . 2)))
          (should (equal (completion-all-completions (car result) table nil (cdr result))
                         table)))))))

(ert-deftest nucleo-completion-mixed-case-prefix-test ()
  "A mixed query keeps its buffer's case pairs when validating a prefix."
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let ((completion-styles '(nucleo))
          (completion-ignore-case t)
          (nucleo-completion-languages '(japanese))
          (table '("日本☃-example-1" "日本☃-example-2"))
          (case-table (copy-case-table (standard-case-table))))
      (set-case-syntax-pair ?☃ ?q case-table)
      (set-case-table case-table)
      (should (equal (completion-all-completions "nihon q" table nil 7) table))
      (let ((result (completion-try-completion "nihon q" table nil 7)))
        (should (equal result '("日本☃-example-" . 12)))
        (should (equal (completion-all-completions (car result) table nil (cdr result))
                       table))))))

(ert-deftest nucleo-completion-try-native-case-prefix-test ()
  "Buffer-local case pairs must not narrow native matches after TAB."
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let ((completion-styles '(nucleo))
          (completion-ignore-case t)
          (case-table (copy-case-table (standard-case-table))))
      (set-case-syntax-pair ?x ?q case-table)
      (set-case-table case-table)
      (dolist (example '(("a" "a" "axle1" "aqle2")
                         ("a" "ab" "abxle1" "abqle2")
                         ("x" "x" "aqwerty1x" "aqwerty2x")
                         ("a" "abX" "abX1" "abx2")
                         ("a" "aÄ" "aÄ1" "aä2")))
        (pcase-let* ((`(,query ,expected . ,table) example)
                     (before (completion-all-completions query table nil 1))
                     (`(,input . ,pos) (completion-try-completion query table nil 1)))
          (ert-info ((format "Completing %S in %S" query table))
            (should (= (length before) 2))
            (should (equal input expected))
            (should (equal (completion-all-completions input table nil pos) before)))))
      (should (eq (current-case-table) case-table)))))

(ert-deftest nucleo-completion-try-emoji-common-prefix-test ()
  "TAB stops before a partial emoji and keeps a complete shared emoji."
  (let ((completion-styles '(nucleo)))
    (dolist (example '(("foo" "foo👩‍💻.txt" "foo👩‍🔬.txt" "foo")
                       ("foo" "foo👩🏽.txt" "foo👩🏼.txt" "foo")
                       ("f" "file👨🏽‍💻" "file👨🏽x" "file")
                       ("f" "file🇪🇸" "file🇪🇬" "file")
                       ("f" "file👩‍💻1" "file👩‍💻2" "file👩‍💻")
                       ("f" "file🇪🇸1" "file🇪🇸2" "file🇪🇸")
                       ("f" "file👩1" "file👩🏽2" "file")))
      (pcase-let* ((`(,query ,a ,b ,expected) example)
                   (table (list a b))
                   (result (completion-try-completion query table nil (length query))))
        (ert-info ((format "Candidates %S" table))
          (should (equal result (cons expected (length expected))))
          (should (= 2 (length (completion-all-completions
                                (car result) table nil (cdr result))))))))))

(ert-deftest nucleo-completion-try-common-prefix-nospace-test ()
  (let ((completion-styles '(nucleo))
        (table '("foo bar1" "foo bar2")))
    (dolist (completion-flex-nospace '(t nil))
      (pcase-let ((`(,input . ,pos) (completion-try-completion "foo" table nil 3)))
        (should (equal (completion-all-completions input table nil pos) table))
        (should (equal input (if completion-flex-nospace "foo" "foo bar")))))))

(ert-deftest nucleo-completion-try-normalized-query-common-prefix-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo)))
    (dolist (prefix '("xbfile" "xb日file"))
      (let ((table (list (concat prefix "1") (concat prefix "2"))))
        (should (equal (completion-try-completion "x\u0301b" table nil 3)
                       (cons prefix (length prefix))))))))

(ert-deftest nucleo-completion-try-operator-common-prefix-test ()
  "Apply Nucleo operators to both ASCII and non-ASCII common prefixes."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo)))
    (dolist (example '(("^foo" "foobar") ("^foo" "foobär")
                       ("'foo" "foobar") ("bar ^foo" "foo-bar-long")))
      (pcase-let* ((`(,pattern ,prefix) example)
                   (table (list (concat prefix "1") (concat prefix "2"))))
        (should (equal (completion-try-completion pattern table nil (length pattern))
                       (cons prefix (length prefix))))))
    ;; A literal dollar sign in the prefix does not satisfy the suffix test.
    (let ((table '("foo$bar1foo" "foo$bar2foo")))
      (should (equal (completion-try-completion "foo$" table nil 4)
                     '("foo$" . 4)))
      (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
        (should (equal (nucleo-completion-try-completion "foo$" table nil 4)
                       '("foo$" . 4)))))))

(ert-deftest nucleo-completion-try-native-operators-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  ;; Each table includes a literal flex match that Nucleo excludes.
  (dolist (example '(("!bar" "!barx") ("^foo" "^foox")
                     ("foo$" "foo$x") ("'foo" "'f-o-o")))
    (pcase-let* ((`(,pattern ,literal) example)
                 (table (list "foo" literal)))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions pattern table))
                     '("foo")))
      (should (equal (nucleo-completion-try-completion
                      pattern table nil (length pattern))
                     '("foo" . 3))))))

(ert-deftest nucleo-completion-empty-input-test ()
  (let* ((completion-styles '(nucleo))
         (table '("b" "a" "c"))
         (md `(metadata (display-sort-function . ,(lambda (xs)
                                                    (sort xs #'string<)))))
         (all (completion-all-completions "" table nil 0 md))
         (sort-fn (completion-metadata-get md 'display-sort-function)))
    (should (equal (funcall sort-fn all) '("a" "b" "c")))))

(ert-deftest nucleo-completion-quoted-table-test ()
  "Return the representation requested by the quoting table."
  (let* ((completion-styles '(nucleo))
         (table (completion-table-with-quoting
                 '("café") #'identity
                 (lambda (pos _input)
                   (cons pos (lambda (text) (string-replace "é" "%C3%A9" text))))))
         (quoted (car (completion-all-completions "ca" table nil 2))))
    (should (equal quoted "caf%C3%A9"))
    (when (>= emacs-major-version 31)
      (should (equal (get-text-property 0 'completion--unquoted quoted) "café")))))

(ert-deftest nucleo-completion-unquoted-refinement-test ()
  "Progressive refinement should use the text before quoting, like flex."
  ;; Emacs 29's completion-table-with-quoting does not set this property.
  (let* ((completion-styles '(nucleo))
         (quoted (propertize "caf%C3%A9" 'completion--unquoted "café"))
         (candidates (list "other" quoted)))
    (should (equal (completion-try-completion "fé" candidates nil 2) '("café" . 4)))
    (let ((matches (completion-all-completions "fé" candidates nil 2)))
      (should (equal matches '("café")))
      (should (get-text-property 3 'face (car matches))))
    (should-not (completion-all-completions "%C3" candidates nil 3))
    (should (equal candidates '("other" "caf%C3%A9")))))

(ert-deftest nucleo-completion-unquoted-fallback-test ()
  "Keep predicates on the original candidates when matching unquoted text."
  (let* ((completion-styles '(nucleo))
         (quoted (propertize "caf%C3%A9" 'completion--unquoted "café"))
         (table (list quoted "février"))
         (pred (lambda (candidate) (equal candidate quoted))))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) #'ignore))
      (should (equal (completion-all-completions "fé" table pred 2) '("café")))
      (should (equal (completion-try-completion "ca fé" table pred 5)
                     '("café" . 4))))))

(ert-deftest nucleo-completion-table-base-size-test ()
  (let ((completion-ignore-case nil))
    (cl-labels ((table (_string _pred action)
                  (cond
                   ((eq action t) '("foo" "fob" "bar" . 0))
                   ((eq action 'metadata) nil)
                   ((eq action nil) "foo"))))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                 (lambda () t))
                ((symbol-function 'nucleo-completion-scan)
                 (lambda (_needle candidates _ignore-case _by-length
                                  _alphabetically _limit
                                  return-all-scores &rest _options)
                   (should (equal candidates '("foo" "fob" "bar")))
                   (nucleo-completion-tests--bundle
                    '(("foo" 100 nil) ("fob" 90 nil))
                    return-all-scores))))
        (pcase-let ((`(,candidates . ,base-size)
                     (nucleo-completion--split-base-size
                      (nucleo-completion-all-completions
                       "fo" #'table nil 2))))
          (should (equal (nucleo-completion-tests--plain candidates)
                         '("foo" "fob")))
          (should (= base-size 0)))))))

(ert-deftest nucleo-completion-base-size-preserves-table-list-test ()
  "Changing the returned list must not alter a table's shared dotted list."
  (dolist (size '(0 3))
    (let* ((shared (cl-list* "foo" "bar" size))
           (table (lambda (_string _pred action) (when (eq action t) shared)))
           (result (nucleo-completion-all-completions "" table)))
      (should (equal result shared))
      (setcar result "changed")
      (setcdr (last result) nil)
      (should (equal shared (cl-list* "foo" "bar" size))))))

(ert-deftest nucleo-completion-prefix-preserves-table-list-test ()
  "Adding a prefix base size must leave the table's proper list intact."
  (let* ((shared (list "foo" "bar"))
         (table (lambda (_string _pred action)
                  (cond
                   ((eq (car-safe action) 'boundaries) '(boundaries 2 . 0))
                   ((eq action t) shared)))))
    (should (equal (nucleo-completion-all-completions "x/" table nil 2)
                   '("foo" "bar" . 2)))
    (should (equal (nucleo-completion-all-completions "x/f" table nil 3)
                   '("foo" . 2)))
    (should (equal shared '("foo" "bar")))))

(ert-deftest nucleo-completion-list-table-returns-proper-list-test ()
  (let ((table (list "foo" "fob" "bar")))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () nil)))
      (should (equal (nucleo-completion-all-completions "fo" table) '("foo" "fob")))
      (should (equal table '("foo" "fob" "bar"))))))

(ert-deftest nucleo-completion-try-fallback-after-flex-regexp-error-test ()
  "A regexp size limit in Flex must not discard a valid fuzzy match."
  (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
             (lambda () nil))
            ;; Newer Emacs versions can match without building this regexp.
            ((symbol-function 'completion-flex-try-completion)
             (lambda (&rest _)
               (signal 'invalid-regexp '("Regular expression too big")))))
    (should (equal (nucleo-completion-try-completion
                    "fb" '("foo" "foobar" "bar") nil 2)
                   '("foobar" . 6)))
    (should-not (nucleo-completion-try-completion "fb" '("foo" "bar") nil 2))))

(ert-deftest nucleo-completion-list-table-respects-external-regexp-list-test ()
  (let ((completion-ignore-case nil)
        (completion-regexp-list '("bar")))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should-not (nucleo-completion-all-completions
                   "fo" '("foo" "fob") nil nil)))))

(ert-deftest nucleo-completion-base-size-combines-with-prefix-test ()
  (should (equal (nucleo-completion--with-base-size "ab" (list "foo") 1)
                 '("foo" . 3))))

(ert-deftest nucleo-completion-style-test ()
  (let* ((completion-styles '(nucleo))
         (table '("foobar" "fxxx" "foo-baz" "" "fb"))
         (md (completion-metadata "fb" table nil))
         (all (completion-all-completions "fb" table nil 2 md)))
    (setcdr (last all) nil)
    (should (equal (nucleo-completion-tests--plain all)
                   (if (nucleo-completion--module-ready-p)
                       '("fb" "foo-baz" "foobar")
                     '("foobar" "foo-baz" "fb"))))))

(ert-deftest nucleo-completion-try-directory-boundary-test ()
  "TAB completes one directory and preserves the path after its separator."
  (let ((directory (make-temp-file "nucleo-directory-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (minibuffer-completing-file-name t)
        (nucleo-completion-languages nil))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory))
              (complete (lambda (input pos)
                          (completion-try-completion input #'read-file-name-internal nil pos))))
          (make-directory "foobar")
          (dolist (file '("foobar/baz.txt" "foobar/quux.txt"))
            ;; A single child exposes unwanted descent.  Two children
            ;; expose a duplicated slash even when neither can be inserted.
            (with-temp-file file)
            (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
              (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                         (lambda () native)))
                (ert-info ((format "Native %S, last file %s" native file))
                  (should (equal (funcall complete "fo" 2) '("foobar/" . 7)))
                  (should (equal (funcall complete "fo/" 2) '("foobar/" . 7)))
                  (should (equal (funcall complete "fb/baz.txt" 2) '("foobar/baz.txt" . 7)))
                  (should (equal (funcall complete "foobar/baz.txt" 6) '("foobar/baz.txt" . 7)))
                  (should (equal (funcall complete "foobar/ba" 9) '("foobar/baz.txt" . 14))))))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-directory-case-prefix-test ()
  "A case-insensitive prefix must not choose a directory spelling."
  (let ((directory (make-temp-file "nucleo-dir-case-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (completion-ignore-case t)
        (minibuffer-completing-file-name t))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (make-directory "Src")
          (when (file-exists-p "src")
            (ert-skip "The filesystem does not distinguish Src from src"))
          (make-directory "src")
          (with-temp-file "src/file")
          (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
            (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                       (lambda () native)))
              (dolist (input '("s" "sr" "s/file" "sr/file" "S/file"))
                (let ((pos (or (string-search "/" input) (length input))))
                  (should (equal (completion-try-completion
                                  input #'read-file-name-internal nil pos)
                                 (cons input pos)))))
              (should (equal (completion-try-completion
                              "SRC/file" #'read-file-name-internal nil 3)
                             '("SRC/file" . 3)))
              (should (equal (completion-try-completion
                              "src/file" #'read-file-name-internal nil 3)
                             '("src/file" . 4))))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-ambiguous-directory-point-test ()
  "Only a resolved directory spelling lets TAB advance to the next field."
  (let ((completion-styles '(nucleo))
        (completion-ignore-case t)
        (minibuffer-completing-file-name t))
    ;; A fixed order puts the literal match after two other case variants.
    (cl-labels ((table (string pred action)
                  (if (eq (car-safe action) 'boundaries)
                      (cons 'boundaries (cons 0 (string-search "/" (cdr action))))
                    (complete-with-action action '("Src/" "src/" "sRc/") string pred))))
      (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
        (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                   (lambda () native)))
          (dolist (pos '(1 3))
            (should (equal (completion-try-completion "SRC/file" #'table nil pos)
                           (cons "SRC/file" pos)))
            (should (equal (completion-try-completion "sRc/file" #'table nil pos)
                           '("sRc/file" . 4)))))))))

(ert-deftest nucleo-completion-ambiguous-directory-prefix-test ()
  "A longer sibling must not let repeated TAB choose between Src and src."
  (let ((completion-styles '(nucleo))
        (completion-ignore-case t)
        (minibuffer-completing-file-name t)
        (names '("Src/" "src/" "src-old/")))
    (dolist (candidates (list names (reverse names)))
      (cl-labels ((table (string pred action)
                    (if (eq (car-safe action) 'boundaries)
                        (cons 'boundaries (cons 0 (string-search "/" (cdr action))))
                      (complete-with-action action candidates string pred))))
        (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
          (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                     (lambda () native)))
            (dolist (input '("s/file" "sr/file"))
              (let* ((pos (string-search "/" input))
                     (first (completion-try-completion input #'table nil pos)))
                (should (equal first (cons input pos)))
                (should (equal (completion-try-completion (car first) #'table nil (cdr first))
                               first))))))))))

(ert-deftest nucleo-completion-directory-only-field-test ()
  "Only directory names can complete a path component before a slash."
  (let ((directory (make-temp-file "nucleo-path-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (completion-ignored-extensions '(".git/"))
        (minibuffer-completing-file-name t)
        (nucleo-completion-languages nil))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (dolist (name '(".git" "project" "src-one" "src-two"))
            (make-directory name))
          (dolist (name '(".git/config" ".gitignore" "project/readme.md"
                          "proposal.txt" "sample.txt"))
            (with-temp-file name))
          (cl-flet ((rows (input pos)
                      ;; Some Emacs versions append a base size even when it is zero.
                      (nucleo-completion--copy-without-base-size
                       (completion-all-completions input #'read-file-name-internal nil pos)))
                    (complete (input pos)
                      (completion-try-completion input #'read-file-name-internal nil pos)))
            (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
              (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                         (lambda () native)))
                (ert-info ((format "Native %S" native))
                  (should (equal (complete ".gi/config" 3) '(".git/config" . 5)))
                  (should (equal (complete ".git/config" 4) '(".git/config" . 5)))
                  (should (equal (rows ".gi/config" 3) '(".git/")))
                  (should (equal (rows "pro/readme.md" 3) '("project/")))
                  (should (equal (complete "pro/readme.md" 3) '("project/readme.md" . 8)))
                  (should-not (rows "ptxt/readme.md" 4))
                  (should-not (complete "ptxt/readme.md" 4))
                  (should (equal (sort (rows "s/file" 1) #'string<)
                                 '("src-one/" "src-two/")))
                  (should (equal (complete "s/file" 1) '("src-/file" . 4)))
                  (should (equal (completion-try-completion
                                  "s/file" #'read-file-name-internal
                                  (lambda (name) (not (equal name "src-two/"))) 1)
                                 '("src-one/file" . 8)))
                  (should (equal (complete ".gi" 3) '(".gitignore" . 10)))
                  (should (member "proposal.txt" (rows "pro" 3)))
                  ;; Pending input can reuse the preceding unfiltered list.
                  (let ((unread-command-events (list ?x)))
                    (should-not (member "proposal.txt" (rows "pro/readme.md" 3)))))))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-file-variable-before-slash-test ()
  "A variable before a slash is completed by name, without a directory marker."
  (let ((completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (minibuffer-completing-file-name t)
        (process-environment (cons "NUCLEOTESTDIR=/tmp" process-environment)))
    (should (equal (completion-try-completion
                    "$NUCLEOTEST/config" #'read-file-name-internal nil 11)
                   '("$NUCLEOTESTDIR/config" . 14)))))

(ert-deftest nucleo-completion-trailing-relative-directory-test ()
  "Dots in a sibling name must not override a trailing . or .. field."
  (let ((directory (make-temp-file "nucleo-dots-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (minibuffer-completing-file-name t))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (make-directory "v1.2.3")
          (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
            (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                       (lambda () native)))
              (dolist (completion-ignore-case '(nil t))
                (pcase-dolist (`(,input ,expected)
                               '(("." ".") (".." "../") ("./." "./.") ("./.." "./../")))
                  (should (equal (completion-try-completion
                                  input #'read-file-name-internal nil (length input))
                                 (cons expected (length expected)))))))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-relative-directory-field-test ()
  "A fuzzy match for dots must not replace the current or parent directory."
  (let ((directory (make-temp-file "nucleo-relative-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (completion-ignore-case nil)
        (minibuffer-completing-file-name t))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (make-directory "v1.2.3")
          (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
            (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                       (lambda () native)))
              (should (equal (completion-try-completion
                              "./file" #'read-file-name-internal nil 1)
                             '("./file" . 2)))
              (should (equal (completion-try-completion
                              "../file" #'read-file-name-internal nil 2)
                             '("../file" . 3))))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-exact-directory-field-test ()
  "TAB advances past an exact directory even with a longer sibling."
  (let ((directory (make-temp-file "nucleo-exact-dir-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (completion-ignored-extensions '(".git/"))
        (completion-ignore-case nil)
        (minibuffer-completing-file-name t))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (make-directory "src")
          (make-directory "src-old")
          (make-directory ".git")
          (make-directory ".github")
          (with-temp-file ".git/config")
          (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
            (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                       (lambda () native)))
              (dolist (pos '(3 1))
                (should (equal (completion-try-completion
                                "src/file" #'read-file-name-internal nil pos)
                               '("src/file" . 4))))
              (dolist (pos '(4 2))
                (should (equal (completion-try-completion
                                ".git/config" #'read-file-name-internal nil pos)
                               '(".git/config" . 5))))
              (should (equal (completion-try-completion
                              ".gi/config" #'read-file-name-internal nil 3)
                             '(".github/config" . 8)))
              (let ((completion-ignore-case t))
                (should (equal (completion-try-completion
                                ".GIT/config" #'read-file-name-internal nil 4)
                               '(".git/config" . 5)))))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-ignored-directory-without-slash-test ()
  "A directory name can be complete before its trailing slash is typed."
  (let ((directory (make-temp-file "nucleo-no-slash-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (completion-ignored-extensions '(".git/"))
        (minibuffer-completing-file-name t))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (make-directory ".git")
          (with-temp-file ".gitignore")
          (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
            (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                       (lambda () native)))
              (should (equal (completion-try-completion
                              ".git" #'read-file-name-internal nil 4)
                             '(".git" . 4)))
              (should (equal (completion-try-completion
                              ".gi" #'read-file-name-internal nil 3)
                             '(".gitignore" . 10))))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-empty-file-field-common-prefix-test ()
  "TAB after a slash inserts the common prefix of the directory's files."
  (let ((directory (make-temp-file "nucleo-empty-prefix-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (minibuffer-completing-file-name t))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (make-directory "dir")
          (with-temp-file "dir/report-A")
          (with-temp-file "dir/report-B")
          (dolist (completion-ignore-case '(nil t))
            (should (equal (completion-try-completion
                            "dir/" #'read-file-name-internal nil 4)
                           '("dir/report-" . 11)))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-empty-file-field-case-test ()
  "TAB after a slash may insert a unique child but not an arbitrary spelling."
  (let ((directory (make-temp-file "nucleo-empty-field-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (completion-ignore-case t)
        (minibuffer-completing-file-name t))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (make-directory "dir")
          (with-temp-file "dir/README.md")
          (should (equal (completion-try-completion "dir/" #'read-file-name-internal nil 4)
                         '("dir/README.md" . 13)))
          (when (file-exists-p "dir/readme.md")
            (ert-skip "The filesystem does not distinguish case"))
          (with-temp-file "dir/readme.md")
          (make-directory "dirs/Src" t)
          (make-directory "dirs/src")
          (dolist (input '("dir/" "dirs/"))
            (should (equal (completion-try-completion
                            input #'read-file-name-internal nil (length input))
                           (cons input (length input))))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-literal-file-prefix-test ()
  "Stop at the first case difference or incomplete emoji, even on repeated TAB."
  (let ((completion-styles '(nucleo))
        (completion-ignore-case t)
        (minibuffer-completing-file-name t))
    (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                 (lambda () native)))
        (pcase-dolist (`(,input ,names ,expected)
                       '(("re" ("report-A.txt" "report-a.txt") ("report-" . 7))
                         ("" ("report-A.txt" "report-a.txt") ("report-" . 7))
                         ("pr/file" ("project-A/" "project-a/") ("project-/file" . 8))
                         ("f" ("file🇪🇸" "file🇪🇬") ("file" . 4))))
          (cl-labels ((table (string pred action)
                        (if (eq (car-safe action) 'boundaries)
                            (cons 'boundaries (cons 0 (string-search "/" (cdr action))))
                          (complete-with-action action names string pred))))
            (let* ((pos (or (string-search "/" input) (length input)))
                   (first (completion-try-completion input #'table nil pos)))
              (should (equal first expected))
              (should (equal (completion-try-completion (car first) #'table nil (cdr first))
                             expected)))))))))

(ert-deftest nucleo-completion-ambiguous-file-prefix-test ()
  "Partial file names may extend only to a consistently spelled prefix."
  (let ((completion-styles '(nucleo))
        (completion-ignore-case t)
        (minibuffer-completing-file-name t)
        (names '("README.md" "readme.md")))
    (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                 (lambda () native)))
        (dolist (table (list names (reverse names)))
          (dolist (input '("r" "re" "readme"))
            (let ((first (completion-try-completion input table nil (length input))))
              (should (equal first (cons input (length input))))
              (should (equal (completion-try-completion (car first) table nil (cdr first))
                             first)))))
        (should (equal (completion-try-completion
                        "re" '("README.md" "README.txt") nil 2)
                       '("README." . 7)))))))

(ert-deftest nucleo-completion-file-case-only-prefix-test ()
  "Correct case without extending a file name or replacing an exact spelling."
  (let ((directory (make-temp-file "nucleo-case-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (completion-ignore-case t)
        (minibuffer-completing-file-name t))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (with-temp-file "README.md")
          (with-temp-file "README.md.bak")
          (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
            (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                       (lambda () native)))
              (should (equal (completion-try-completion
                              "readme.md" #'read-file-name-internal nil 9)
                             '("README.md" . 9)))
              (should (equal (completion-try-completion
                              "readme." '("README.md" "README.txt") nil 7)
                             '("README." . 7)))
              (should (equal (completion-try-completion
                              "readme.md" '("README.md" "readme.md" "README.md.bak") nil 9)
                             '("readme.md" . 9)))
              (should (equal (completion-try-completion
                              "Readme.md" '("README.md" "readme.md") nil 9)
                             '("Readme.md" . 9))))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-exact-ignored-file-test ()
  "An ignored exact file remains valid even with a longer alternative."
  (let ((directory (make-temp-file "nucleo-exact-file-" t))
        (completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (completion-ignored-extensions '(".elc"))
        (minibuffer-completing-file-name t))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (with-temp-file "foo.elc")
          (with-temp-file "foo.elc.old")
          (dolist (native (if (nucleo-completion--module-ready-p) '(t nil) '(nil)))
            (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                       (lambda () native)))
              (should (equal (completion-try-completion
                              "foo.elc" #'read-file-name-internal nil 7)
                             '("foo.elc" . 7)))
              (let ((completion-ignore-case t))
                (should (equal (completion-try-completion
                                "FOO.ELC" #'read-file-name-internal nil 7)
                               '("foo.elc" . 7))))
              (should (eq (completion-try-completion
                           "foo.elc" #'read-file-name-internal
                           (lambda (name) (string-suffix-p ".elc" name)) 7)
                          t))
              (should (equal (completion-try-completion
                              "foo.el" #'read-file-name-internal nil 6)
                             '("foo.elc.old" . 11)))
              (should (equal (completion-try-completion
                              "foo.elc" #'read-file-name-internal
                              (lambda (name) (string-suffix-p ".old" name)) 7)
                             '("foo.elc.old" . 11)))
              (let ((rows (completion-all-completions
                           "foo.elc" #'read-file-name-internal nil 7)))
                (should (equal (sort (nucleo-completion--copy-without-base-size rows) #'string<)
                               '("foo.elc" "foo.elc.old")))))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-file-ignored-extensions-test ()
  (let ((completion-styles '(nucleo))
        (completion-category-defaults nil)
        (completion-category-overrides nil)
        (completion-ignored-extensions '(".elc"))
        (minibuffer-completing-file-name t)
        (table '("foo.el" "fuel.elc")))
    ;; Multiple terms exercise Nucleo's own filtering even without the module.
    (should (equal (completion-try-completion "f el" table nil 4)
                   '("foo.el" . 6)))
    (let ((all (completion-all-completions "f el" table nil 4)))
      (should (member "fuel.elc" all))
      (should (member "foo.el" all)))
    (should (equal (completion-try-completion "f elc" table nil 5)
                   '("fuel.elc" . 8)))
    (let ((minibuffer-completing-file-name nil))
      (should (equal (completion-try-completion "f el" table nil 4)
                     '("f el" . 4))))))

(ert-deftest nucleo-completion-flex-nospace-checks-field-only-test ()
  (let* ((completion-flex-nospace t)
         (completion-ignore-case nil)
         (prefix "pre fix/")
         (input (concat prefix "fo")))
    (cl-labels ((table (_string _pred action)
                  (cond
                   ((eq (car-safe action) 'boundaries)
                    (cons 'boundaries (cons (length prefix) 0)))
                   ((eq action t) '("foo" "fob" "bar"))
                   ((eq action 'metadata) nil)
                   ((eq action nil) nil))))
      (pcase-let ((`(,candidates . ,base-size)
                   (nucleo-completion--split-base-size
                    (nucleo-completion-all-completions
                     input #'table nil (length input)))))
        (should (equal (nucleo-completion-tests--plain candidates)
                       '("foo" "fob")))
        (should (= base-size (length prefix)))))))

(ert-deftest nucleo-completion-all-completions-after-point-test ()
  (let* ((completion-styles '(nucleo))
         (table '("foo-bar" "foo-baz" "bar-foo"))
         (md (completion-metadata "fo-b" table nil))
         (all (completion-all-completions "fo-b" table nil 2 md)))
    (setcdr (last all) nil)
    (should (equal (nucleo-completion-tests--plain all)
                   '("foo-bar" "foo-baz")))))

(ert-deftest nucleo-completion-middle-field-test ()
  "Match both sides of point and preserve text outside the field."
  (let ((completion-styles '(nucleo))
        (input "前/fb/後"))
    (cl-labels ((table (_string _pred action)
                  (cond
                   ((eq (car-safe action) 'boundaries) '(boundaries 2 . 1))
                   ((eq action t) '("foo" "foobar")))))
      (should (equal (completion-all-completions input #'table nil 3)
                     '("foobar" . 2)))
      (should (equal (completion-try-completion input #'table nil 3)
                     '("前/foobar/後" . 8))))))

(ert-deftest nucleo-completion-try-fallback-whitespace-test ()
  "Whitespace around one term must not narrow the displayed matches on TAB."
  (let ((completion-styles '(nucleo))
        (completion-flex-nospace nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (dolist (example '(("foo " "foo bar") (" foo" "a foo") ("foo\t" "foo\tbar")))
        (let ((pattern (car example))
              (table (list (cadr example) "foo-baz")))
          (should (equal (completion-all-completions pattern table nil 4) table))
          (should (equal (completion-try-completion pattern table nil 4)
                         (cons pattern 4))))))))

(ert-deftest nucleo-completion-try-space-separated-test ()
  (let* ((completion-styles '(nucleo))
         (table '("foo/bar" "bar/foo" "foobar" "foo-qux" "bar-baz"))
         (md (completion-metadata "foo bar" table nil)))
    (should (equal (completion-try-completion "foo bar" table nil 7 md)
                   '("foo bar" . 7)))))

(ert-deftest nucleo-completion-try-preserves-search-terms-test ()
  (let ((completion-styles '(nucleo))
        (table '("project-xz" "project-zx" "project-abc")))
    (should (equal (completion-try-completion "x z" table nil 3)
                   '("x z" . 3)))
    (should (equal (completion-try-completion "p j" table nil 3)
                   '("project-" . 8)))))

(ert-deftest nucleo-completion-try-after-point-filter-test ()
  (let* ((completion-styles '(nucleo))
         (table '("foo-qux-bar" "foo-qux-zap" "bar-foo-qux"))
         (md (completion-metadata "fo qux-b" table nil)))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should (equal (completion-try-completion "fo qux-b" table nil 6 md)
                     '("foo-qux-bar" . 11))))))

(ert-deftest nucleo-completion-try-multiple-terms-preserve-input-test ()
  (let ((completion-styles '(nucleo))
        (table '("foo/bar" "bar/foo" "foobar" "foo-qux" "bar-baz")))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should (equal (completion-try-completion "foo bar" table nil 7)
                     '("foo bar" . 7))))))

(ert-deftest nucleo-completion-try-ignores-display-properties-and-duplicates-test ()
  "Only distinct insertion text contributes to the common prefix."
  ;; Use the filtered insertion path even without the Rust module.
  (let ((nucleo-completion-regexp-minimum-term-length 1)
        (nucleo-completion-regexp-functions (list #'identity))
        (candidate (propertize "foo" 'face 'bold)))
    (dolist (others '(("foo") ("fob") ("foo" "fob" "fox")))
      (let* ((table (cons candidate others))
             (result (nucleo-completion-try-completion "f" table nil 1)))
        (should (equal result (if (equal others '("foo")) '("foo" . 3) '("fo" . 2))))
        (should-not (text-properties-at 0 (car result)))
        (should (eq (get-text-property 0 'face candidate) 'bold))
        (should (equal (cdr table) others))))))

(ert-deftest nucleo-completion-try-exact-after-point-test ()
  "Keep standard exact-match semantics when only point could move."
  (let* ((completion-styles '(nucleo))
         (table '("foo"))
         (md (completion-metadata "foo" table nil)))
    (should (eq (completion-try-completion "foo" table nil 2 md)
                t))))

(ert-deftest nucleo-completion-try-table-terminator-test ()
  "Honor table-native `try-completion' finalization such as terminators."
  (let* ((completion-styles '(nucleo))
         (table (apply-partially #'completion-table-with-terminator
                                 "/"
                                 '("foo")))
         (md (completion-metadata "foo" table nil)))
    (should (equal (completion-try-completion "foo" table nil 3 md)
                   '("foo/" . 4))))
  (let* ((completion-styles '(nucleo))
         (table (apply-partially #'completion-table-with-terminator
                                 "/"
                                 '("foo-bar")))
         (md (completion-metadata "fb" table nil)))
    (should (equal (completion-try-completion "fb" table nil 2 md)
                   '("foo-bar/" . 8)))))

(ert-deftest nucleo-completion-try-table-terminator-after-point-test ()
  "Merge a table terminator with matching text already after point."
  (let* ((completion-styles '(nucleo))
         (table (apply-partially #'completion-table-with-terminator
                                 "/"
                                 '("foo")))
         (md (completion-metadata "fo/" table nil)))
    (should (equal (completion-try-completion "fo/" table nil 2 md)
                   '("foo/" . 4)))))

(ert-deftest nucleo-completion-safe-local-booleans-test ()
  (dolist (option '(nucleo-completion-sort-ties-by-length
                    nucleo-completion-sort-ties-alphabetically
                    nucleo-completion-highlight-score-bands
                    nucleo-completion-pinyin-initials))
    (should (safe-local-variable-p option t))
    (should (safe-local-variable-p option nil))
    (should-not (safe-local-variable-p option 'invalid))))

(ert-deftest nucleo-completion-adjust-metadata-test ()
  (let ((nucleo-completion--filtering-p t))
    (should (eq (completion-metadata-get
                 (nucleo-completion-adjust-metadata '(metadata (category . file)))
                 'display-sort-function)
                'identity)))
  (let ((nucleo-completion--filtering-p nil))
    (should (equal (nucleo-completion-adjust-metadata
                    '(metadata (category . file)))
                   '(metadata (category . file))))))

(ert-deftest nucleo-completion-adjust-metadata-state-is-buffer-local-test ()
  (with-temp-buffer
    (setq nucleo-completion--filtering-p t)
    (should (eq (completion-metadata-get
                 (nucleo-completion-adjust-metadata '(metadata))
                 'display-sort-function)
                'identity)))
  (with-temp-buffer
    (should (equal (nucleo-completion-adjust-metadata
                    '(metadata (category . file)))
                   '(metadata (category . file))))))

(provide 'nucleo-completion-main-tests)
;;; nucleo-completion-main-tests.el ends here
