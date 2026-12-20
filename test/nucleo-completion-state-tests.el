;;; nucleo-completion-state-tests.el --- Completion state and interruption tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-interrupt-keeps-last-filtered-result-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion--saved-result nil)
        (table '("fb" "bar" "foo-baz" "unmatched")))
    (nucleo-completion--record-current-result
     "" "fb" '("fb") (nucleo-completion-tests--context table))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (throw 'nucleo-completion-interrupted t))))
      (should
       (catch 'nucleo-completion-interrupted
         (nucleo-completion--all-completions-1
          "fb" table nil nil)
         nil)))
    (let ((unread-command-events (list ?x)))
      (should (equal (nucleo-completion-all-completions "fb" table)
                     '("fb"))))))

(ert-deftest nucleo-completion-interrupt-same-pattern-keeps-base-size-test ()
  (let ((table (lambda (_string _pred action)
                 (when (eq action t) (cons "foo" (cons "fob" 0))))))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should (nucleo-completion-all-completions "fo" table))
      (let ((unread-command-events (list ?x)))
        ;; Attaching the dotted tail must leave the saved list reusable.
        (dotimes (_ 2)
          (should (equal (nucleo-completion-all-completions "fo" table)
                         '("foo" "fob" . 0))))))))

(ert-deftest nucleo-completion-interrupt-matcher-switch-test ()
  "A literal caret in the Lisp fallback becomes a prefix anchor in Rust."
  (let ((table '("^foox" "foobar"))
        (nucleo-completion-languages nil)
        (nucleo-completion-regexp-functions nil)
        (nucleo-completion--saved-result nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should (equal (nucleo-completion-all-completions "^foo" table)
                     '("^foox"))))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'input-pending-p) (lambda (&rest _) t)))
      (should-not (nucleo-completion-all-completions "^foo" table))
      (should-not (nucleo-completion-try-completion "^foo" table nil 4)))))

(ert-deftest nucleo-completion-interrupt-native-patterns-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((table '("foo" "bar")))
    (dolist (example '(("^foo" "foo") ("foo$" "foo") ("!foo" "bar")))
      (pcase-let ((`(,pattern ,match) example))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions pattern table))
                       (list match)))
        (let ((unread-command-events (list ?x)))
          (should (equal (nucleo-completion-all-completions pattern table)
                         (list match)))
          (should (equal (nucleo-completion-try-completion
                          pattern table nil (length pattern))
                         (cons match (length match)))))))))

(ert-deftest nucleo-completion-interrupt-native-normalization-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let* ((table '("café" "cafeteria"))
         (matches (nucleo-completion-tests--plain
                   (nucleo-completion-all-completions "cafe" table)))
         (unread-command-events (list ?x)))
    (should (equal (sort (copy-sequence matches) #'string<)
                   '("cafeteria" "café")))
    (should (equal (nucleo-completion-try-completion "cafe" table nil 4)
                   '("cafe" . 4)))
    (should (equal (nucleo-completion-all-completions "cafe" table) matches))))

(ert-deftest nucleo-completion-interrupt-native-unsafe-extension-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (dolist (case '(("caf" "cafe" ("café" "cafeteria"))
                  ("foo" "foo$" ("foo" "foo$bar"))
                  ("!fo" "!foo" ("bar" "!foo" "fox"))))
    (pcase-let ((`(,old ,new ,table) case))
      (should (nucleo-completion-all-completions old table))
      (let ((unread-command-events (list ?x)))
        (should-not (nucleo-completion-try-completion new table nil (length new)))
        (should-not (nucleo-completion-all-completions new table))))))

(ert-deftest nucleo-completion-module-interrupt-reuses-last-result-test ()
  (let* ((completion-ignore-case nil)
         (table '("foo" "bar" "fob"))
         (nucleo-completion--saved-result nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil))))
      (nucleo-completion--record-current-result
       "" "f" '("foo" "fb") (nucleo-completion-tests--context table))
      (should (equal (nucleo-completion-all-completions
                      "fo" table nil nil)
                     '("foo")))
      (should (equal (nucleo-completion-all-completions "f" table)
                     '("foo" "fb"))))))

(ert-deftest nucleo-completion-module-interrupt-skips-shorter-pattern-reuse-test ()
  (let* ((completion-ignore-case nil)
         (table '("foo" "fob" "bar"))
         (nucleo-completion--saved-result nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil))))
      (nucleo-completion--record-current-result
       "" "foo" '("foo") (nucleo-completion-tests--context table))
      (should-not (nucleo-completion-all-completions
                   "fo" table nil nil))
      (should (equal (nucleo-completion-all-completions "foo" table)
                     '("foo"))))))

(ert-deftest nucleo-completion-current-pattern-refinement-skips-regexp-functions-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-regexp-functions (list #'identity))
        (table '("foo"))
        (unread-command-events (list ?x)))
    (nucleo-completion--record-current-result
     "" "f" table (nucleo-completion-tests--context table))
    (should (equal (nucleo-completion-all-completions "f" table) table))
    (should-not (nucleo-completion-all-completions "fo" table))))

(ert-deftest nucleo-completion-all-completions-while-no-input-reuses-last-result-test ()
  (let* ((completion-ignore-case nil)
         (table '("foo" "bar"))
         (nucleo-completion--saved-result nil)
         (unread-command-events (list ?x)))
    (nucleo-completion--record-current-result
     "" "f" '("foo") (nucleo-completion-tests--context table))
    (should (equal (nucleo-completion-all-completions
                    "fo" table nil nil)
                   '("foo")))))

(ert-deftest nucleo-completion-interrupted-long-repeated-term-test ()
  ;; A long term exposes the regexp size limit without a timing assertion.
  (let* ((completion-ignore-case nil)
         (run (make-string 5000 ?a))
         (query (concat run "b"))
         (match (concat run "-b"))
         (table (list run match))
         (nucleo-completion--saved-result nil)
         (unread-command-events (list ?x)))
    (nucleo-completion--record-current-result
     "" run table (nucleo-completion-tests--context table))
    (should (equal (nucleo-completion-all-completions query table)
                   (list match)))
    (should (equal (nucleo-completion-try-completion query table nil (length query))
                   (cons match (length match))))))

(ert-deftest nucleo-completion-interrupted-independent-terms-test ()
  (dolist (ignore-case '(nil t))
    (let* ((completion-ignore-case ignore-case)
           (table '("z-A.a" "z-a-a" "za" "aaz" "aa"))
           (nucleo-completion--saved-result nil)
           (unread-command-events (list ?x)))
      (nucleo-completion--record-current-result
       "" "a" table (nucleo-completion-tests--context table))
      (should (equal (nucleo-completion-all-completions "aa z" table)
                     (if ignore-case '("z-A.a" "z-a-a" "aaz")
                       '("z-a-a" "aaz")))))))

(ert-deftest nucleo-completion-all-completions-interrupt-refreshes-lazy-highlight-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (table '("foo" "fob" "bar")))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "f" table nil nil))
                     '("foo" "fob")))
      (let ((old-highlight completion-lazy-hilit-fn)
            (unread-command-events (list ?x)))
        (should (equal (nucleo-completion-all-completions
                        "fb" table nil nil)
                       '("fob")))
        (should-not (eq completion-lazy-hilit-fn old-highlight))
        (let ((highlighted (funcall completion-lazy-hilit-fn (copy-sequence "fob"))))
          (should (memq 'completions-common-part
                        (ensure-list (get-text-property
                                      0 'face highlighted))))
          (should-not (get-text-property 1 'face highlighted))
          (should (memq 'completions-common-part
                        (ensure-list (get-text-property
                                      2 'face highlighted)))))))))

(ert-deftest nucleo-completion-all-completions-interrupt-refreshes-eager-highlight-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit nil)
        (nucleo-completion-max-highlighted-completions 1)
        (table '("foobar" "foobaz")))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should (equal (nucleo-completion-all-completions "fo" table) table))
      (let* ((unread-command-events (list ?x))
             (matches (nucleo-completion-all-completions "fob" table)))
        (should (equal matches table))
        (should (memq 'completions-common-part
                      (ensure-list (get-text-property 3 'face (car matches)))))
        (should-not (get-text-property 3 'face (cadr matches)))
        (let ((highlighted (funcall completion-lazy-hilit-fn
                                    (copy-sequence (cadr matches)))))
          (should (memq 'completions-common-part
                        (ensure-list (get-text-property 3 'face highlighted)))))))))

(ert-deftest nucleo-completion-interrupt-normalized-highlight-test ()
  "An unchanged query keeps native match positions across interruptions."
  (let ((table '("café"))
        (nucleo-completion-max-highlighted-completions 1)
        (nucleo-completion-highlight-score-bands nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t)))
      (nucleo-completion-tests--with-mock-candidates '(("café" 100 (0 1 2 3)))
        (dolist (lazy '(nil t))
          (let ((completion-lazy-hilit lazy))
            (should (equal (nucleo-completion-all-completions "cafe" table) table))
            (let* ((unread-command-events (list ?x))
                   (row (car (nucleo-completion-all-completions "cafe" table)))
                   (displayed (if lazy
                                  (funcall completion-lazy-hilit-fn (copy-sequence row))
                                row))
                   (face (get-text-property 3 'face displayed)))
              (should (memq 'completions-common-part (ensure-list face))))))))))

(ert-deftest nucleo-completion-interrupt-zero-highlight-limit-test ()
  "A zero eager limit still refreshes the callback without stale score bands."
  (let ((completion-lazy-hilit nil)
        (nucleo-completion-max-highlighted-completions 0)
        (nucleo-completion-highlight-score-bands t)
        (table '("foobar")))
    (nucleo-completion-all-completions "fo" table)
    (let* ((unread-command-events (list ?x))
           (row (car (nucleo-completion-all-completions "fob" table)))
           (highlighted (funcall completion-lazy-hilit-fn
                                 (propertize row 'nucleo-completion-score 100))))
      (should-not (get-text-property 3 'face row))
      (should (memq 'completions-common-part
                    (ensure-list (get-text-property 3 'face highlighted))))
      (should-not (get-text-property 2 'face highlighted)))))

(ert-deftest nucleo-completion-all-completions-interrupt-skips-table-mismatch-test ()
  (let* ((completion-ignore-case nil)
         (old-table '("foo"))
         (new-table '("bar"))
         (nucleo-completion--saved-result nil)
         (unread-command-events (list ?x)))
    (nucleo-completion--record-current-result
     "" "f" '("foo") (nucleo-completion-tests--context old-table))
    (should-not (nucleo-completion-all-completions
                 "fo" new-table nil nil))))

(ert-deftest nucleo-completion-all-completions-interrupt-skips-regexp-list-mismatch-test ()
  (let* ((completion-ignore-case nil)
         (table '("foo"))
         (completion-regexp-list '("bar"))
         (nucleo-completion--saved-result nil)
         (unread-command-events (list ?x)))
    (nucleo-completion--record-current-result
     "" "f" '("foo") (nucleo-completion-tests--context table nil nil))
    (should-not (nucleo-completion-all-completions
                 "fo" table nil nil))))

(ert-deftest nucleo-completion-all-completions-interrupt-skips-prefix-mismatch-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion--saved-result nil)
        (unread-command-events (list ?x)))
    (cl-labels ((table (_string _pred action)
                  (cond
                   ((eq (car-safe action) 'boundaries)
                    (cons 'boundaries (cons (length "new/") 0)))
                   ((eq action t) '("foo"))
                   ((eq action 'metadata) nil)
                   ((eq action nil) nil))))
      (nucleo-completion--record-current-result
       "old/" "fo" '("foo") (nucleo-completion-tests--context #'table))
      (should-not (nucleo-completion-all-completions
                   "new/fo" #'table nil (length "new/fo")))
      (should (equal (nucleo-completion-all-completions "old/fo" #'table)
                     '("foo" . 4)))
      ;; Once filtering starts in the new field, the old result expires.
      (let ((unread-command-events nil))
        (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                   (lambda () t))
                  ((symbol-function 'nucleo-completion-scan)
                   (lambda (&rest _)
                     (list nucleo-completion--interrupted-sentinel nil nil))))
          (should-not (nucleo-completion-all-completions "new/fo" #'table))))
      (should-not (nucleo-completion-all-completions "old/fo" #'table)))))

(ert-deftest nucleo-completion-all-completions-module-interrupt-filters-last-result-test ()
  (let* ((completion-ignore-case nil)
         (table '("zoo" "bar"))
         (nucleo-completion--saved-result nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil))))
      (nucleo-completion--record-current-result
       "" "z" '("zoo") (nucleo-completion-tests--context table))
      (should-not (nucleo-completion-all-completions
                   "zz" table nil nil))
      (should (equal (nucleo-completion-all-completions "z" table)
                     '("zoo"))))))

(ert-deftest nucleo-completion-all-completions-interrupt-preserves-ranked-order-test ()
  (let* ((completion-ignore-case nil)
         (nucleo-completion-sort-ties-by-length t)
         (nucleo-completion-sort-ties-by-history nil)
         (nucleo-completion-sort-ties-alphabetically nil)
         (table '("fb" "foobar"))
         (nucleo-completion--saved-result nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil))))
      (nucleo-completion--record-current-result
       "" "f" '("foobar" "fb") (nucleo-completion-tests--context table))
      (should (equal (nucleo-completion-all-completions
                      "fb" table nil nil)
                     '("foobar" "fb"))))))

(ert-deftest nucleo-completion-try-module-interrupt-reuses-last-result-test ()
  (let* ((completion-ignore-case nil)
         (table '("foo bar" "bar foo"))
         (nucleo-completion--saved-result nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil))))
      (nucleo-completion--record-current-result
       "" "fo b" '("foo bar") (nucleo-completion-tests--context table))
      (should (equal (nucleo-completion-try-completion
                      "fo ba" table nil nil)
                     '("foo bar" . 7)))
      (should (equal (nucleo-completion-all-completions "fo b" table)
                     '("foo bar"))))))

(ert-deftest nucleo-completion-try-interrupt-skips-shorter-pattern-reuse-test ()
  (let* ((completion-ignore-case nil)
         (table '("foo bar" "fob bang" "bar"))
         (nucleo-completion--saved-result nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil))))
      (nucleo-completion--record-current-result
       "" "foo bar" '("foo bar") (nucleo-completion-tests--context table))
      (should-not (nucleo-completion-try-completion
                   "fo ba" table nil nil))
      (should (equal (nucleo-completion-all-completions "foo bar" table)
                     '("foo bar"))))))

(ert-deftest nucleo-completion-try-while-no-input-reuses-last-result-test ()
  (let* ((completion-ignore-case nil)
         (table '("foo" "bar"))
         (nucleo-completion--saved-result nil)
         (unread-command-events (list ?x)))
    (nucleo-completion--record-current-result
     "" "f" '("foo") (nucleo-completion-tests--context table))
    (should (equal (nucleo-completion-try-completion
                    "fo" table nil nil)
                   '("foo" . 3)))))

(ert-deftest nucleo-completion-try-interrupt-dynamic-expander-test ()
  "An unchanged expander can admit new matches for the same query."
  (let* ((table '("jp-lang" "日本"))
         (expansion nil)
         (nucleo-completion-languages nil)
         (nucleo-completion-regexp-functions (list (lambda (_) expansion))))
    (should (equal (nucleo-completion-all-completions "jp" table) '("jp-lang")))
    (setq expansion "日本")
    (let ((unread-command-events (list ?x)))
      (should (equal (nucleo-completion-all-completions "jp" table) '("jp-lang")))
      (should-not (nucleo-completion-try-completion "jp" table nil 2)))
    (should (equal (nucleo-completion-try-completion "jp" table nil 2)
                   '("jp" . 2)))))

(ert-deftest nucleo-completion-try-interrupt-dynamic-table-test ()
  "Pending input may reuse display rows but must not insert a stale result."
  (let* ((items '("foobar"))
         (table (completion-table-dynamic (lambda (_) items))))
    (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
    (setq items '("forest"))
    (let ((unread-command-events (list ?x)))
      (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
      (should-not (nucleo-completion-try-completion "fo" table nil 2)))
    (should (equal (nucleo-completion-try-completion "fo" table nil 2)
                   '("forest" . 6)))))

(ert-deftest nucleo-completion-try-interrupt-mutated-hash-table-test ()
  "Changing keys in place must not let pending input insert a removed key."
  (let ((table (make-hash-table :test #'equal)))
    (puthash "foobar" t table)
    (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
    (remhash "foobar" table)
    (puthash "forest" t table)
    (let ((unread-command-events (list ?x)))
      (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
      (should-not (nucleo-completion-try-completion "fo" table nil 2)))
    (should (equal (nucleo-completion-try-completion "fo" table nil 2)
                   '("forest" . 6)))))

(ert-deftest nucleo-completion-try-interrupt-syntax-table-test ()
  "The same regexp can select a different candidate after a syntax edit."
  (with-temp-buffer
    (set-syntax-table (copy-syntax-table))
    (let ((table '("foo_" "foo-"))
          (completion-regexp-list '("\\w\\'")))
      (modify-syntax-entry ?_ "w")
      (modify-syntax-entry ?- ".")
      (should (equal (nucleo-completion-all-completions "fo" table) '("foo_")))
      (modify-syntax-entry ?_ ".")
      (modify-syntax-entry ?- "w")
      (let ((unread-command-events (list ?x)))
        (should (equal (nucleo-completion-all-completions "fo" table) '("foo_")))
        (should-not (nucleo-completion-try-completion "fo" table nil 2)))
      (should (equal (nucleo-completion-try-completion "fo" table nil 2)
                     '("foo-" . 4))))))

(ert-deftest nucleo-completion-try-interrupt-case-table-test ()
  "A new case pair can make a previously unique Lisp match ambiguous."
  (with-temp-buffer
    (let ((table '("query" "☃uick"))
          (completion-ignore-case t)
          (case-table (copy-case-table (standard-case-table))))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) #'ignore))
        (should (equal (nucleo-completion-all-completions "qu" table) '("query")))
        (set-case-syntax-pair ?☃ ?q case-table)
        (set-case-table case-table)
        (let ((unread-command-events (list ?x)))
          (should (equal (nucleo-completion-all-completions "qu" table) '("query")))
          (should-not (nucleo-completion-try-completion "qu" table nil 2)))
        (should (equal (nucleo-completion-try-completion "qu" table nil 2)
                       '("qu" . 2)))))))

(ert-deftest nucleo-completion-try-interrupt-native-case-table-test ()
  "Mixed language searches use Emacs case pairs even with native scoring."
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let ((completion-ignore-case t)
          (table '("日本q" "日本☃"))
          (case-table (copy-case-table (standard-case-table)))
          (nucleo-completion-languages '(japanese)))
      (should (equal (nucleo-completion-all-completions "nihon q" table)
                     '("日本q")))
      (set-case-syntax-pair ?☃ ?q case-table)
      (set-case-table case-table)
      (let ((unread-command-events (list ?x)))
        (should-not (nucleo-completion-try-completion "nihon q" table nil 7)))
      (should (equal (nucleo-completion-try-completion "nihon q" table nil 7)
                     '("nihon q" . 7))))
    (let ((completion-ignore-case t)
          (nucleo-completion-languages nil)
          (table '("FOO" "bar")))
      (should (equal (nucleo-completion-all-completions "fo" table) '("FOO")))
      (let ((unread-command-events (list ?x)))
        (should (equal (nucleo-completion-try-completion "fo" table nil 2)
                       '("FOO" . 3)))))))

(ert-deftest nucleo-completion-interrupt-native-case-extension-test ()
  "An Emacs case pair must not introduce a match absent from the native scan."
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let ((completion-ignore-case t)
          (nucleo-completion-languages nil)
          (table '("axle" "arid"))
          (case-table (copy-case-table (standard-case-table))))
      (should (nucleo-completion-all-completions "a" table))
      (set-case-syntax-pair ?x ?q case-table)
      (set-case-table case-table)
      (let ((unread-command-events (list ?x)))
        (should-not (nucleo-completion-try-completion "aq" table nil 2))
        (should-not (nucleo-completion-all-completions "aq" table))
        (should (equal (nucleo-completion-try-completion "aX" table nil 2)
                       '("axle" . 4))))
      (should-not (nucleo-completion-try-completion "aq" table nil 2)))))

(ert-deftest nucleo-completion-interrupt-mutated-regexp-test ()
  "Editing a regexp in place invalidates both display and insertion."
  (let* ((table '("foobar" "forest"))
         (regexp (copy-sequence "^foo"))
         (completion-regexp-list (list regexp)))
    (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
    (aset regexp 3 ?r)
    (let ((unread-command-events (list ?x)))
      (should-not (nucleo-completion-try-completion "fo" table nil 2))
      (should-not (nucleo-completion-all-completions "fo" table)))
    (should (equal (nucleo-completion-try-completion "fo" table nil 2)
                   '("forest" . 6)))))

(ert-deftest nucleo-completion-try-interrupt-mutated-list-test ()
  "A removed list entry may still be displayed but must not be inserted."
  (let ((table (list "foobar")))
    (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
    (setcar table "forest")
    (let ((unread-command-events (list ?x)))
      (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
      (should-not (nucleo-completion-try-completion "fo" table nil 2)))
    (should (equal (nucleo-completion-try-completion "fo" table nil 2)
                   '("forest" . 6)))))

(ert-deftest nucleo-completion-try-interrupt-detached-string-test ()
  "Mutating a replaced string must not change the saved insertion."
  (let* ((original (copy-sequence "foo"))
         (table (list original "bar")))
    (should (equal (nucleo-completion-all-completions "fo" table) '("foo")))
    (setcar table (copy-sequence original))
    (aset original 0 ?z)
    (let ((unread-command-events (list ?x)))
      (should (equal (nucleo-completion-try-completion "fo" table nil 2)
                     '("foo" . 3))))))

(ert-deftest nucleo-completion-try-interrupt-lazy-string-test ()
  "A lazily highlighted row must not expose the saved insertion string."
  (let ((completion-lazy-hilit t)
        (table (list (copy-sequence "foo"))))
    (should (equal (nucleo-completion-all-completions "f" table) '("foo")))
    (setcar table (copy-sequence (car table)))
    (let ((unread-command-events (list ?x)))
      (dolist (query '("f" "fo"))
        (let ((rows (nucleo-completion-all-completions query table)))
          (should (equal rows '("foo")))
          (aset (car rows) 0 ?z)
          (should (equal (nucleo-completion-try-completion "f" table nil 1)
                         '("foo" . 3))))))))

(ert-deftest nucleo-completion-try-interrupt-added-match-test ()
  "A new match can invalidate a unique result or a shared prefix."
  (dolist (table (list (list "foobar") (list "foobar" "foobaz")))
    (let ((rows (nucleo-completion-all-completions "fo" table)))
      (should rows)
      (nconc table (list "forest"))
      (let ((unread-command-events (list ?x)))
        (should (equal (nucleo-completion-all-completions "fo" table) rows))
        (should-not (nucleo-completion-try-completion "fo" table nil 2))))))

(ert-deftest nucleo-completion-try-interrupt-replaced-nonmatch-test ()
  "The first candidate and table length can survive a change in ambiguity."
  (let ((table (list "foobar" (copy-sequence "borest"))))
    (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
    (aset (cadr table) 0 ?f)
    (let ((unread-command-events (list ?x)))
      (should-not (nucleo-completion-try-completion "fo" table nil 2)))))

(ert-deftest nucleo-completion-try-interrupt-changed-predicate-result-test ()
  "The same predicate can admit new matches in an unchanged table."
  (let* ((table (list "foobar" "forest"))
         (allow-all nil)
         (pred (lambda (item) (or allow-all (equal item "foobar")))))
    (should (equal (nucleo-completion-all-completions "fo" table pred) '("foobar")))
    (setq allow-all t)
    (let ((unread-command-events (list ?x)))
      (should (equal (nucleo-completion-all-completions "fo" table pred) '("foobar")))
      (should-not (nucleo-completion-try-completion "fo" table pred 2)))))

(ert-deftest nucleo-completion-try-interrupt-changed-unquoted-test ()
  "A new unquoted reading can match even when the table text is unchanged."
  (let ((table (list "foobar" (copy-sequence "bar"))))
    (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
    (put-text-property 0 1 'completion--unquoted "forest" (cadr table))
    (let ((unread-command-events (list ?x)))
      (should-not (nucleo-completion-try-completion "fo" table nil 2)))
    (should (member "forest" (nucleo-completion-all-completions "fo" table)))))

(ert-deftest nucleo-completion-try-interrupt-oversized-list-test ()
  "A list beyond either snapshot limit remains reusable for display."
  (dolist (tail (list (make-list nucleo-completion--insertion-snapshot-limit "bar")
                      (list (make-string nucleo-completion--insertion-snapshot-bytes ?b))))
    (let ((table (cons "foobar" tail)))
      (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
      (let ((unread-command-events (list ?x)))
        (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
        (should-not (nucleo-completion-try-completion "fo" table nil 2))))))

(ert-deftest nucleo-completion-try-interrupt-shared-prefix-test ()
  "A shared prefix need not be a candidate, but it must still be valid."
  (let ((table (list "foobar" "foobaz")))
    (should (nucleo-completion-all-completions "fo" table))
    (let ((unread-command-events (list ?x)))
      (should (equal (nucleo-completion-try-completion "fo" table nil 2)
                     '("fooba" . 5)))
      (setcar table "forest")
      (setcdr table nil)
      (should-not (nucleo-completion-try-completion "fo" table nil 2)))))

(ert-deftest nucleo-completion-try-interrupt-skips-table-mismatch-test ()
  (let* ((completion-ignore-case nil)
         (old-table '("foo"))
         (new-table '("bar"))
         (nucleo-completion--saved-result nil)
         (unread-command-events (list ?x)))
    (nucleo-completion--record-current-result
     "" "f" '("foo") (nucleo-completion-tests--context old-table))
    (should-not (nucleo-completion-try-completion
                 "fo" new-table nil nil))))

(ert-deftest nucleo-completion-try-module-interrupt-filters-last-result-test ()
  (let* ((completion-ignore-case nil)
         (table '("zoo" "bar"))
         (nucleo-completion--saved-result nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil))))
      (nucleo-completion--record-current-result
       "" "z" '("zoo") (nucleo-completion-tests--context table))
      (should-not (nucleo-completion-try-completion
                   "zz" table nil nil))
      (should (equal (nucleo-completion-all-completions "z" table)
                     '("zoo"))))))

(ert-deftest nucleo-completion-try-interrupt-preserves-ranked-order-test ()
  (let* ((completion-ignore-case nil)
         (nucleo-completion-sort-ties-by-length t)
         (nucleo-completion-sort-ties-by-history nil)
         (nucleo-completion-sort-ties-alphabetically nil)
         (table '("fb" "foobar"))
         (nucleo-completion--saved-result nil)
         seen-candidates)
    (nucleo-completion--record-current-result
     "" "f" '("foobar" "fb") (nucleo-completion-tests--context table))
    (cl-letf (((symbol-function 'nucleo-completion--try-result)
               (lambda (_string _point _prefix _pattern _suffix candidates _table _pred)
                 (setq seen-candidates candidates)
                 t)))
      (should (eq (nucleo-completion--try-completion-interrupted-result
                   "fb" table nil nil)
                  t))
      (should (equal seen-candidates '("foobar" "fb"))))))

(ert-deftest nucleo-completion-current-result-stays-unhighlighted-test ()
  "Interrupt reuse stores filtered candidates before display highlighting."
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit nil)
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
             (saved (nucleo-completion--result-candidates
                     nucleo-completion--saved-result)))
        (should (get-text-property 0 'face (car all)))
        (should (equal saved '("foo" "fob")))
        (should-not (get-text-property 0 'face (car saved)))))))

(ert-deftest nucleo-completion-interrupted-result-is-buffer-local-test ()
  "Reuse a completed search only in the buffer that produced it."
  (let ((table (list "foobar" "other"))
        (nucleo-completion-languages nil)
        (nucleo-completion-regexp-functions nil))
    (with-temp-buffer
      (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
      (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
        (with-temp-buffer
          (should-not (nucleo-completion-all-completions "fo" table))
          (should-not (nucleo-completion-try-completion "fo" table nil 2)))
        (should (equal (nucleo-completion-all-completions "fo" table) '("foobar")))
        (should (equal (nucleo-completion-try-completion "fo" table nil 2)
                       '("foobar" . 6)))))))

(ert-deftest nucleo-completion-empty-input-clears-state-test ()
  (let ((completion-lazy-hilit t)
        (completion-lazy-hilit-fn (lambda (_candidate) "stale"))
        (nucleo-completion--filtering-p t)
        (nucleo-completion--saved-result nil))
    (nucleo-completion--record-current-result
     "" "stale" '("stale") (nucleo-completion-tests--context '("stale")))
    (should (equal (nucleo-completion-all-completions
                    "" '("foo" "bar") nil 0)
                   '("foo" "bar")))
    (should-not nucleo-completion--filtering-p)
    (should-not nucleo-completion--saved-result)
    (should-not completion-lazy-hilit-fn)))

(ert-deftest nucleo-completion-empty-input-clears-state-before-table-test ()
  (let ((completion-lazy-hilit t)
        (completion-lazy-hilit-fn (lambda (_candidate) "stale"))
        (nucleo-completion--filtering-p t)
        (nucleo-completion--saved-result nil))
    (nucleo-completion--record-current-result
     "" "stale" '("stale") (nucleo-completion-tests--context '("stale")))
    (cl-labels ((table (_string _pred action)
                  (when (eq action t)
                    (should-not nucleo-completion--filtering-p)
                    (should-not nucleo-completion--saved-result)
                    (should-not completion-lazy-hilit-fn)
                    '("foo"))))
      (should (equal (nucleo-completion-all-completions "" #'table nil 0)
                     '("foo"))))))

(ert-deftest nucleo-completion-try-empty-input-clears-state-test ()
  (let ((completion-lazy-hilit-fn (lambda (_candidate) "stale"))
        (nucleo-completion--filtering-p t)
        (nucleo-completion--saved-result nil))
    (nucleo-completion--record-current-result
     "" "stale" '("stale") (nucleo-completion-tests--context '("stale")))
    (should (equal (nucleo-completion-try-completion
                    "" '("foo" "bar") nil 0)
                   '("" . 0)))
    (should-not nucleo-completion--filtering-p)
    (should-not nucleo-completion--saved-result)
    (should-not completion-lazy-hilit-fn)))

(ert-deftest nucleo-completion-try-flex-success-clears-reusable-state-test ()
  (let ((completion-lazy-hilit-fn (lambda (_candidate) "stale"))
        (nucleo-completion--filtering-p t)
        (nucleo-completion--saved-result nil))
    (nucleo-completion--record-current-result
     "old" "stale" '("stale") (nucleo-completion-tests--context '("stale")) 0)
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should (equal (nucleo-completion-try-completion
                      "fo" '("foo" "fob" "bar") nil 2)
                     '("fo" . 2))))
    (should nucleo-completion--filtering-p)
    (should-not nucleo-completion--saved-result)
    (should-not completion-lazy-hilit-fn)))

(ert-deftest nucleo-completion-interrupt-preserves-base-size-test ()
  (let* ((completion-ignore-case nil)
         (table '("foo" "fob"))
         (nucleo-completion--saved-result nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil))))
      (nucleo-completion--record-current-result
       "" "f" '("foo") (nucleo-completion-tests--context table) 0)
      (pcase-let ((`(,candidates . ,base-size)
                   (nucleo-completion--split-base-size
                    (nucleo-completion-all-completions
                     "fo" table nil nil))))
        (should (equal candidates '("foo")))
        (should (= base-size 0))))))

(ert-deftest nucleo-completion-try-completion-records-base-size-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion--saved-result nil))
    (cl-labels ((table (_string _pred action)
                  (cond
                   ((eq action t) '("foo bar" "foo baz" . 0))
                   ((eq action 'metadata) nil)
                   ((eq action nil) nil))))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
                 (lambda () nil)))
        (should (nucleo-completion-try-completion "fo ba" #'table nil 5))
        (let ((unread-command-events (list ?x)))
          (pcase-let ((`(,candidates . ,base-size)
                       (nucleo-completion--split-base-size
                        (nucleo-completion-all-completions
                         "fo ba" #'table nil 5))))
            (should (equal candidates '("foo bar" "foo baz")))
            (should (= base-size 0))))))))

(ert-deftest nucleo-completion-no-result-clears-state-test ()
  (let ((completion-ignore-case nil)
        (completion-lazy-hilit t)
        (completion-lazy-hilit-fn (lambda (_candidate) "stale"))
        (nucleo-completion--filtering-p t))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should-not (nucleo-completion-all-completions
                   "zz" '("foo" "bar") nil nil))
      (should-not nucleo-completion--filtering-p)
      (should-not completion-lazy-hilit-fn))))

(ert-deftest nucleo-completion-flex-nospace-clears-state-test ()
  (let ((completion-flex-nospace t)
        (completion-ignore-case nil)
        (completion-lazy-hilit t)
        (completion-lazy-hilit-fn (lambda (_candidate) "stale"))
        (nucleo-completion--filtering-p t))
    (should-not (nucleo-completion-all-completions
                 "foo bar" '("foo/bar" "bar/foo") nil 7))
    (should-not (nucleo-completion-try-completion
                 "foo bar" '("foo/bar" "bar/foo") nil 7))
    (should-not nucleo-completion--filtering-p)
    (should-not completion-lazy-hilit-fn)))

(ert-deftest nucleo-completion-context-snapshot-test ()
  "Keep source identity and snapshot mutable list settings for reuse."
  (let* ((table (list "candidate"))
         (predicate (list 'lambda '(candidate) t))
         (regexps (list "first"))
         (nucleo-completion-regexp-functions (list 'ignore))
         (nucleo-completion-languages (list 'japanese))
         (context (nucleo-completion--completion-context table predicate regexps)))
    (should (nucleo-completion--completion-context-matches-p
             context table predicate (copy-sequence regexps)))
    (should-not (nucleo-completion--completion-context-matches-p
                 context (copy-sequence table) predicate regexps))
    (should-not (nucleo-completion--completion-context-matches-p
                 context table (copy-tree predicate) regexps))
    (should-not (nucleo-completion--completion-context-matches-p
                 nil table predicate regexps))
    (setcar regexps "changed")
    (should-not (nucleo-completion--completion-context-matches-p
                 context table predicate regexps))
    (setcar regexps "first")
    (setcar nucleo-completion-regexp-functions 'identity)
    (should-not (nucleo-completion--completion-context-matches-p
                 context table predicate regexps))
    (setcar nucleo-completion-regexp-functions 'ignore)
    (setcar nucleo-completion-languages 'chinese)
    (should-not (nucleo-completion--completion-context-matches-p
                 context table predicate regexps))))

(ert-deftest nucleo-completion-context-reuse-checks-order-and-regexp-text-test ()
  "Changing ranking or editing a regexp in place invalidates saved results."
  (let* ((table '("foo" "food"))
         (regexps (list (copy-sequence "foo")))
         (nucleo-completion-sort-ties-by-length nil)
         (context (nucleo-completion--completion-context table nil regexps)))
    (let ((nucleo-completion-sort-ties-by-length t))
      (should-not (nucleo-completion--completion-context-matches-p
                   context table nil regexps)))
    (aset (car regexps) 0 ?b)
    (should-not (nucleo-completion--completion-context-matches-p
                 context table nil regexps))))

(ert-deftest nucleo-completion-language-cache-and-context-test ()
  (let ((nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (table '("日本"))
        (available nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () available))
              ((symbol-function 'nucleo-completion--migemo-matcher) (lambda (_) "日本"))
              ((symbol-function 'nucleo-completion--pinyin-matcher) (lambda (_) "中国")))
      (let ((nucleo-completion--pass-cache (make-hash-table :test #'equal)))
        (let ((context (nucleo-completion-tests--context table)))
          (should-not (nucleo-completion--regexp-function-regexps "abc"))
          (setq available t)
          (should-not (nucleo-completion--completion-context-matches-p
                       context table nil nil))
          (should (equal (nucleo-completion--regexp-function-regexps "abc")
                         '("日本")))
          (setq context (nucleo-completion-tests--context table)
                nucleo-completion-languages '(chinese))
          (should-not (nucleo-completion--completion-context-matches-p
                       context table nil nil))
          (should (equal (nucleo-completion--regexp-function-regexps "abc")
                         '("中国"))))))))

(ert-deftest nucleo-completion-pinyin-initials-completion-context-test ()
  "Changing initials invalidates reuse while lazy highlighting keeps its settings."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-match-priority)))
  (let* ((nucleo-completion-languages '(chinese))
         (nucleo-completion-regexp-functions nil)
         (nucleo-completion-pinyin-initials t)
         (completion-lazy-hilit t)
         (completion-lazy-hilit-fn nil)
         (table '("中国公司"))
         (context (nucleo-completion--completion-context table nil nil)))
    (should (member "中国公司" (nucleo-completion-all-completions "zggs" table)))
    (should (functionp completion-lazy-hilit-fn))
    (let ((nucleo-completion-pinyin-initials nil))
      (should-not (nucleo-completion--completion-context-matches-p context table nil nil))
      (let ((highlighted (funcall completion-lazy-hilit-fn (copy-sequence "中国公司"))))
        (dotimes (index (length highlighted))
          (should (get-text-property index 'face highlighted)))))))

(provide 'nucleo-completion-state-tests)
;;; nucleo-completion-state-tests.el ends here
