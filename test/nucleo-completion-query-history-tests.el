;;; nucleo-completion-query-history-tests.el --- Selection learning tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(declare-function corfu--insert "ext:corfu" (status))
(declare-function corfu--exit-function "ext:corfu" (str status cands))
(defvar corfu--index)
(defvar corfu--base)
(defvar corfu--candidates)

(ert-deftest nucleo-completion-query-history-standalone-unload-test ()
  "State remains usable after unloading only the learning module."
  ;; The main package requires query history, so start without it.
  (with-temp-buffer
    (let ((status
           (call-process
            (expand-file-name invocation-name invocation-directory)
            nil t nil "-Q" "--batch" "-L" nucleo-completion--directory
            "--eval" "(setq load-prefer-newer t)"
            "-l" "nucleo-completion-query-history" "-l" "ert" "--eval"
            (prin1-to-string
             '(let* ((table '("foo" "food"))
                     (key (nucleo-completion--make-query-key "" "fo" table nil)))
                (nucleo-completion-query-history-mode 1)
                (setq nucleo-completion-query-history (list (cons key "food")))
                (let ((context (nucleo-completion--completion-context table nil nil key)))
                  (should (equal (nucleo-completion--context-choices context) '("food")))
                  (unload-feature 'nucleo-completion-query-history)
                  (should (featurep 'nucleo-completion-state))
                  (should-not (featurep 'nucleo-completion-query-history))
                  (should-not (nucleo-completion--completion-context-matches-p
                               context table nil nil)))
                (let ((plain (nucleo-completion--completion-context table nil nil)))
                  (nucleo-completion--record-current-result "" "fo" table plain)
                  (should (equal (nucleo-completion--interrupted-candidates
                                  nucleo-completion--saved-result "" "fo" table nil)
                                 table)))
                (should-not (featurep 'nucleo-completion-query-history)))))))
      (ert-info ((buffer-string))
        (should (equal status 0))))))

(ert-deftest nucleo-completion-query-history-minibuffer-unload-test ()
  "A pending minibuffer read still returns its value after unloading."
  (with-temp-buffer
    (let ((status
           (call-process
            (expand-file-name invocation-name invocation-directory)
            nil t nil "-Q" "--batch" "-L" nucleo-completion--directory
            "--eval" "(setq load-prefer-newer t)"
            "-l" "nucleo-completion" "-l" "ert" "--eval"
            (prin1-to-string
             '(let ((minibuffer-setup-hook nil)
                    (completing-read-function
                     (lambda (&rest _)
                       (setq-local pre-command-hook nil)
                       (run-hooks 'minibuffer-setup-hook)
                       (unload-feature 'nucleo-completion)
                       (run-hooks 'pre-command-hook)
                       "alpb")))
                (nucleo-completion-query-history-mode 1)
                (should (equal (completing-read "Test: " '("alpa" "alpb")) "alpb"))
                (should-not (featurep 'nucleo-completion-query-history)))))))
      (ert-info ((buffer-string))
        (should (equal status 0))))))

(ert-deftest nucleo-completion-query-history-late-exit-test ()
  "A deferred CAPF callback survives disabling, unloading and reloading."
  ;; A frontend may retain the wrapper even after all advice has gone.
  (with-temp-buffer
    (let ((status
           (call-process
            (expand-file-name invocation-name invocation-directory)
            nil t nil "-Q" "--batch" "-L" nucleo-completion--directory
            "--eval" "(setq load-prefer-newer t)"
            "-l" "nucleo-completion-query-history" "-l" "ert" "--eval"
            (prin1-to-string
             '(dolist (action '(disable standalone package reload))
                (when (memq action '(package reload))
                  (require 'nucleo-completion))
                (nucleo-completion-query-history-mode 1)
                (let* ((rows '("alpa" "alpb"))
                       calls finish
                       (completion-extra-properties
                        (list :exit-function
                              (lambda (value status)
                                (push (list value status) calls)
                                'original-return)))
                       (completion-in-region-function
                        (lambda (_beg _end table _pred)
                          (when (featurep 'nucleo-completion)
                            (nucleo-completion-all-completions "alp" table))
                          (setq finish (plist-get completion-extra-properties :exit-function)))))
                  (completion-in-region 1 1 rows)
                  (should-not (eq finish (plist-get completion-extra-properties :exit-function)))
                  (pcase action
                    ('disable (nucleo-completion-query-history-mode -1))
                    ('standalone (unload-feature 'nucleo-completion-query-history))
                    ('package (unload-feature 'nucleo-completion))
                    ('reload
                     (unload-feature 'nucleo-completion)
                     (require 'nucleo-completion)
                     (nucleo-completion-query-history-mode 1)))
                  (should (eq (funcall finish "alpb" 'finished) 'original-return))
                  (should (equal calls '(("alpb" finished))))
                  (should-not (bound-and-true-p nucleo-completion-query-history))))))))
      (ert-info ((buffer-string))
        (should (equal status 0))))))

(ert-deftest nucleo-completion-query-history-isolated-and-bounded-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (table '("alpa" "alpb" "alpc"))
           (rank (lambda (query) (nucleo-completion-all-completions query table))))
      (funcall rank "alp")
      (let ((context (nucleo-completion--result-context nucleo-completion--saved-result)))
        (nucleo-completion--remember-choice nucleo-completion--saved-result "missing")
        (should-not nucleo-completion-query-history)
        (nucleo-completion--remember-choice nucleo-completion--saved-result
                                            (propertize "alpc" 'face 'bold))
        (should-not (nucleo-completion--completion-context-matches-p context table nil nil)))
      (should-not (text-properties-at 0 (cdar nucleo-completion-query-history)))
      (should (equal (funcall rank "alp") '("alpc" "alpa" "alpb")))
      (nucleo-completion--remember-choice nucleo-completion--saved-result "alpb")
      (should (= 2 (length nucleo-completion-query-history)))
      (should (equal (funcall rank "alp") '("alpb" "alpc" "alpa")))
      (should (equal (funcall rank "al") '("alpb" "alpc" "alpa")))
      (let ((major-mode 'emacs-lisp-mode))
        (should (equal (funcall rank "alp") table)))
      (let ((nucleo-completion-query-history-mode nil))
        (should (equal (funcall rank "alp") table)))
      (dotimes (i 201)
        (let ((major-mode (make-symbol (number-to-string i))))
          (funcall rank "alp")
          (nucleo-completion--remember-choice nucleo-completion--saved-result "alpb")))
      (should (= 200 (length nucleo-completion-query-history)))
      (should (equal (funcall rank "alp") table)))))

(ert-deftest nucleo-completion-query-history-clear-test ()
  "Clearing learned choices restores ordinary ranking without disabling learning."
  (with-temp-buffer
    (let ((nucleo-completion-query-history-mode t)
          (nucleo-completion-query-history nil)
          (minibuffer-history '("unrelated"))
          (rows '("alpa" "alpb")))
      (nucleo-completion-all-completions "alp" rows)
      (nucleo-completion--remember-choice nucleo-completion--saved-result "alpb")
      (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
        (should-error (call-interactively #'nucleo-completion-query-history-clear)
                      :type 'user-error))
      (should (equal (nucleo-completion-all-completions "alp" rows) '("alpb" "alpa")))
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (call-interactively #'nucleo-completion-query-history-clear))
      (should-not nucleo-completion-query-history)
      (should (equal (nucleo-completion-all-completions "alp" rows) rows))
      (should (equal minibuffer-history '("unrelated")))
      (should nucleo-completion-query-history-mode)
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (ert-fail "Unexpected confirmation"))))
        (call-interactively #'nucleo-completion-query-history-clear)
        (nucleo-completion--remember-choice nucleo-completion--saved-result "alpb")
        (should nucleo-completion-query-history)
        (nucleo-completion-query-history-clear)
        (should-not nucleo-completion-query-history)))))

(ert-deftest nucleo-completion-query-history-recency-test ()
  "Promote each learned name once and keep duplicate rows in the list."
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (completion-lazy-hilit t)
           (rows '("alpa" "alpb" "alpc" "alpdz" "alpb"))
           (nucleo-completion-query-history nil))
      (dolist (step '(("alp" "alpc") ("alb" "alpb") ("al" "alpb")
                      ("alpd" "alpdz") ("a" "alpc")))
        (nucleo-completion-all-completions (car step) rows)
        (nucleo-completion--remember-choice nucleo-completion--saved-result (cadr step)))
      (should (equal (nucleo-completion-all-completions "a" rows)
                     '("alpc" "alpdz" "alpb" "alpa" "alpb")))
      (should (equal (nucleo-completion-all-completions
                      "al" rows (lambda (row) (not (equal row "alpdz"))))
                     '("alpb" "alpc" "alpa" "alpb")))
      ;; Missing names do not displace live prefix matches.
      (should (equal (nucleo-completion-all-completions
                      "al" rows (lambda (row) (not (equal row "alpb"))))
                     '("alpdz" "alpc" "alpa")))
      (should (equal (nucleo-completion-all-completions "" rows) rows))
      (let ((major-mode 'emacs-lisp-mode))
        (should (equal (nucleo-completion-all-completions "a" rows) rows))))))

(ert-deftest nucleo-completion-query-history-command-abbreviation-test ()
  "Only related inputs may reorder the command list for re."
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (rows '("restart-emacs" "repeat" "recentf" "recompile"
                   "remember" "rgrep" "vertico-posframe-mode"))
           (rank (lambda (input) (nucleo-completion-all-completions input rows)))
           (original (funcall rank "re")))
      ;; The letters r and e occur inside the saved input, but not at its start.
      (funcall rank "vertico-posframe")
      (nucleo-completion--remember-choice nucleo-completion--saved-result
                                          "vertico-posframe-mode")
      (should (equal (funcall rank "re") original))
      ;; The most recent choices are deliberately the weakest matches.
      (dolist (step '(("re" "recentf") ("re" "restart-emacs")
                      ("rec" "recompile") ("rem" "remember") ("rgre" "rgrep")))
        (funcall rank (car step))
        (nucleo-completion--remember-choice nucleo-completion--saved-result (cadr step)))
      (should (equal (take 5 (funcall rank "re"))
                     '("restart-emacs" "recentf" "remember" "recompile" "rgrep"))))))

(ert-deftest nucleo-completion-query-history-long-input-test ()
  "A long query can teach a choice and recall it under a different spelling."
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (input (make-string 65 ?a))
           (name (concat input "-second"))
           (rows (list (concat input "-first") name)))
      (nucleo-completion-all-completions input rows)
      (nucleo-completion--remember-choice nucleo-completion--saved-result name)
      (should (equal (car (nucleo-completion-all-completions "a" rows)) name))
      (should (equal (car (nucleo-completion-all-completions input rows)) name)))))

(ert-deftest nucleo-completion-query-history-minibuffer-priority-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (nucleo-completion-sort-ties-by-history t)
           (minibuffer-history-variable 'nucleo-completion-tests-history)
           (nucleo-completion-tests-history '("/a/alpa"))
           (minibuffer-default "/a/alpc")
           (rows '("alpa" "alpb" "alpc"))
           (table (lambda (_input _pred action)
                    (cond ((eq action t) rows)
                          ((eq action 'metadata) '(metadata (category . file)))
                          ((eq (car-safe action) 'boundaries) '(boundaries 3 . 0))))))
      (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t)))
        (nucleo-completion-all-completions "/a/alp" table)
        (nucleo-completion--remember-choice nucleo-completion--saved-result "/a/alpb")
        (should (equal (nucleo-completion-all-completions "/a/alp" table)
                       '("alpb" "alpc" "alpa" . 3)))
        (should (equal (nucleo-completion-all-completions "/b/alp" table)
                       '("alpa" "alpb" "alpc" . 3)))
        (let ((minibuffer-history-variable t))
          (should-not (nucleo-completion--make-query-key "/a/" "alp" table nil)))))))

(ert-deftest nucleo-completion-query-history-native-score-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let ((nucleo-completion-query-history-mode t)
          (nucleo-completion-query-history nil)
          (nucleo-completion-sort-ties-by-history t)
          (corfu-history-mode t)
          (corfu-history '("zig-alp" "alpb"))
          (rows '("alpa" "alpb" "zig-alp")))
      ;; Ordinary history can break the tie, but cannot overcome a lower score.
      (should (equal (nucleo-completion-all-completions "alp" rows)
                     '("alpb" "alpa" "zig-alp")))
      (nucleo-completion--remember-choice nucleo-completion--saved-result "zig-alp")
      (should (equal (nucleo-completion-all-completions "alp" rows)
                     '("zig-alp" "alpb" "alpa")))
      (let ((pred (lambda (row) (not (equal row "zig-alp")))))
        (should (equal (nucleo-completion-all-completions "alp" rows pred)
                       '("alpb" "alpa")))))))

(ert-deftest nucleo-completion-query-history-fallback-duplicates-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (nucleo-completion-sort-ties-by-history nil)
           (completion-lazy-hilit t)
           (first (propertize "alpb" 'row 1))
           (second (propertize "alpb" 'row 2))
           (rows (list "alpa" first "alpc" second)))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () nil)))
        (nucleo-completion-all-completions "alp" rows)
        (nucleo-completion--remember-choice nucleo-completion--saved-result "alpb")
        (should (equal-including-properties
                 (nucleo-completion-all-completions "alp" rows)
                 (list first "alpa" "alpc" second)))
        (should (equal rows '("alpa" "alpb" "alpc" "alpb")))))))

(ert-deftest nucleo-completion-query-history-highlight-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (nucleo-completion-highlight-score-bands t)
           (nucleo-completion-high-score-ratio 1.0)
           (nucleo-completion-max-highlighted-completions 1)
           (rows '("alpa" "zigalpz")))
      (nucleo-completion-all-completions "alp" rows)
      (nucleo-completion--remember-choice nucleo-completion--saved-result "zigalpz")
      (dolist (lazy '(nil t))
        (let* ((completion-lazy-hilit lazy)
               (all (nucleo-completion-all-completions "alp" rows))
               (first (if lazy (funcall completion-lazy-hilit-fn (copy-sequence (car all)))
                        (car all))))
          (should (equal all '("zigalpz" "alpa")))
          (should (memq 'nucleo-completion-low-score-face
                        (ensure-list (get-text-property 0 'face first))))
          (should (memq 'completions-common-part
                        (ensure-list (get-text-property 3 'face first))))
          (when lazy
            (should (< (nucleo-completion--candidate-score (car all))
                       (nucleo-completion--candidate-score (cadr all))))))))))

(ert-deftest nucleo-completion-query-history-recency-highlight-test ()
  "Promoted rows outside the original highlight window keep their scores."
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (nucleo-completion-highlight-score-bands t)
           (nucleo-completion-high-score-ratio 1.0)
           (nucleo-completion-max-highlighted-completions 2)
           (completion-lazy-hilit nil)
           (rows '("alpa" "alpb" "zigalpc" "zigalpd")))
      (dolist (suffix '("c" "d"))
        (nucleo-completion-all-completions (concat "alp" suffix) rows)
        (nucleo-completion--remember-choice nucleo-completion--saved-result
                                            (concat "zigalp" suffix)))
      (let ((top (take 2 (nucleo-completion-all-completions "alp" rows))))
        (should (equal top '("zigalpd" "zigalpc")))
        (dolist (row top)
          (should (memq 'nucleo-completion-low-score-face
                        (ensure-list (get-text-property 0 'face row))))
          (should (memq 'completions-common-part
                        (ensure-list (get-text-property 3 'face row)))))))))

(ert-deftest nucleo-completion-query-history-language-match-test ()
  (with-temp-buffer
    (let ((nucleo-completion-query-history-mode t)
          (nucleo-completion-query-history nil)
          (nucleo-completion-regexp-only-match-priority 'after)
          (nucleo-completion-regexp-functions (list #'nucleo-completion-tests--nihon-regexp))
          (rows '("nihongo" "日本")))
      (nucleo-completion-tests--with-mock-candidates '(("nihongo" 128 nil))
        (should (equal (nucleo-completion-all-completions "nihon" rows) rows))
        (nucleo-completion--remember-choice nucleo-completion--saved-result "日本")
        (should (equal (nucleo-completion-all-completions "nihon" rows)
                       '("日本" "nihongo")))))))

(defmacro nucleo-completion-tests--with-query-history-advice (bindings &rest body)
  "Run BODY with learning advice installed on the functions in BINDINGS.
Remove existing advice before replacing Corfu functions.  Re-enable
learning only after `cl-letf' restores the original definitions."
  (declare (indent 1) (debug (form body)))
  (let ((enabled (make-symbol "enabled")))
    `(let ((,enabled nucleo-completion-query-history-mode))
       (unwind-protect
           (progn
             (when ,enabled (nucleo-completion-query-history-mode -1))
             (cl-letf ,bindings
               (unwind-protect
                   (progn
                     (nucleo-completion-query-history-mode 1)
                     ,@body)
                 (nucleo-completion-query-history-mode -1))
               (should-not (advice-member-p #'nucleo-completion--read-query 'completing-read))
               (should-not (advice-member-p #'nucleo-completion--region-query 'completion-in-region))
               (should-not (advice-member-p #'nucleo-completion--corfu-compute 'corfu--compute))
               (should-not (advice-member-p #'nucleo-completion--corfu-setup 'corfu--setup))
               (should-not (advice-member-p #'nucleo-completion--corfu-insert 'corfu--insert))
               (should-not (advice-member-p #'nucleo-completion--corfu-exit 'corfu--exit-function))))
         (when ,enabled (nucleo-completion-query-history-mode 1))))))

(ert-deftest nucleo-completion-query-history-advice-restoration-test ()
  "Restore the caller's mode and advice even when a test fails."
  (let ((original nucleo-completion-query-history-mode))
    (unwind-protect
        (dolist (enabled '(nil t))
          (nucleo-completion-query-history-mode (if enabled 1 -1))
          (catch 'abort-test
            (nucleo-completion-tests--with-query-history-advice
                (((symbol-function 'corfu--insert) #'ignore))
              (should (advice-member-p #'nucleo-completion--corfu-insert 'corfu--insert))
              (throw 'abort-test nil)))
          (should (eq nucleo-completion-query-history-mode enabled))
          (should (eq (not (null (advice-member-p #'nucleo-completion--corfu-insert
                                                   'corfu--insert)))
                      enabled))
          (should (eq (not (null (advice-member-p #'nucleo-completion--region-query
                                                   'completion-in-region)))
                      enabled)))
      (nucleo-completion-query-history-mode (if original 1 -1)))))

(ert-deftest nucleo-completion-query-history-region-exit-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history nil)
           (rows '("alpa" "alpb"))
           calls finish
           (completion-extra-properties
            (list :exit-function (lambda (name status) (push (list name status) calls))))
           (completion-in-region-function
            (lambda (_beg _end table _pred)
              (nucleo-completion-all-completions "alp" table)
              (setq finish (plist-get completion-extra-properties :exit-function)))))
      (nucleo-completion-tests--with-query-history-advice ()
        (completion-in-region 1 1 rows)
        (should-not (eq finish (plist-get completion-extra-properties :exit-function)))
        (funcall finish "alpa" 'exact)
        (funcall finish "alpa" 'sole)
        (should-not nucleo-completion-query-history)
        (funcall finish "alpb" 'finished)
        (should (equal (nucleo-completion-all-completions "alp" rows)
                       '("alpb" "alpa")))
        (should (equal calls '(("alpb" finished) ("alpa" sole) ("alpa" exact))))))))

(ert-deftest nucleo-completion-query-history-corfu-ret-and-tab-test ()
  (dolist (key '(RET TAB))
    (with-temp-buffer
      (let* ((nucleo-completion-query-history-mode t)
             (rows '("alpa" "alpb" "alpbmore"))
             (other (cons (nucleo-completion--make-query-key "" "alpb" rows nil)
                          "alpbmore"))
             (nucleo-completion-query-history (list other))
             (completion-extra-properties nil)
             props
             (complete (lambda (_start _end table _pred)
                         (setq props completion-extra-properties)
                         (nucleo-completion-all-completions "alp" table))))
        (insert "alp")
        (nucleo-completion--region-query complete 1 (point) rows)
        (let ((completion-in-region-mode t)
              (completion-in-region--data (list 1 (copy-marker (point) t) rows nil props)))
          (insert "b")
          ;; RET finishes immediately.  TAB checks for further completions
          ;; of the inserted text before reporting the same selection.
          (when (eq key 'TAB)
            (nucleo-completion-try-completion "alpb" rows nil 4)))
        (funcall (plist-get props :exit-function) "alpb" 'finished)
        (should (equal nucleo-completion-query-history
                       (list (cons (nucleo-completion--make-query-key "" "alp" rows nil)
                                   "alpb")
                             other)))))))

(ert-deftest nucleo-completion-query-history-automatic-insertion-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (rows '("alpb"))
           (other (cons (nucleo-completion--make-query-key "" "alpb" rows nil)
                        "alpbmore"))
           (nucleo-completion-query-history (list other))
           calls
           (completion-extra-properties
            (list :exit-function (lambda (name status) (push (list name status) calls))))
           (complete
            (lambda (_start _end table _pred)
              ;; Corfu recomputes the list after expanding a single match,
              ;; then checks for further completions without user input.
              (let ((expanded (car (nucleo-completion-try-completion "alp" table nil 3))))
                (should (equal expanded "alpb"))
                (should (equal (nucleo-completion-all-completions expanded table) rows))
                (nucleo-completion-try-completion expanded table nil 4)
                (funcall (plist-get completion-extra-properties :exit-function)
                         expanded 'finished)))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should (equal calls '(("alpb" finished))))
      (should (equal nucleo-completion-query-history (list other))))))

(ert-deftest nucleo-completion-query-history-file-auto-confirm-test ()
  "Record an exact file name only when explicitly selected."
  (with-temp-buffer
    (let* ((directory (make-temp-file "nucleo-history-" t))
           (default-directory (file-name-as-directory directory))
           (nucleo-completion-query-history-mode t)
           (minibuffer-completing-file-name t)
           (table #'read-file-name-internal)
           (other (cons (nucleo-completion--make-query-key "" "alpb" table nil)
                        "alpbmore"))
           (completion-extra-properties nil)
           automatic
           (complete
            (lambda (_start _end source _pred)
              (let* ((expanded (car (nucleo-completion-try-completion "alp" source nil 3)))
                     (matches (nucleo-completion-all-completions expanded source))
                     (rows (nucleo-completion--copy-without-base-size matches)))
                (should (equal expanded "alpb"))
                ;; Nucleo ranks every file even when Corfu only offers one.
                (should (equal (sort rows #'string<) '("alpb" "alpb.c" "alpb.o")))
                (when automatic
                  (should (eq (nucleo-completion-try-completion expanded source nil 4) t)))
                (funcall (plist-get completion-extra-properties :exit-function)
                         expanded 'finished)))))
      (unwind-protect
          (progn
            (with-temp-file "alpb")
            (with-temp-file "alpb.c")
            (with-temp-file "alpb.o")
            (dolist (ignored '((".o" ".c") (".o") nil))
              (let ((completion-ignored-extensions ignored)
                    (nucleo-completion-query-history (list other)))
                (setq automatic (equal ignored '(".o" ".c")))
                (nucleo-completion--region-query complete 1 1 table)
                (should (equal (mapcar #'cdr nucleo-completion-query-history)
                               (if automatic '("alpbmore") '("alpb" "alpbmore")))))))
        (delete-directory directory t)))))

(ert-deftest nucleo-completion-query-history-identical-rows-auto-confirm-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (row (propertize "alpb" 'source 'same))
           (rows (list row (copy-sequence row)))
           (other (cons (nucleo-completion--make-query-key "" "alpb" rows nil)
                        "alpbmore"))
           (nucleo-completion-query-history (list other))
           (completion-extra-properties nil)
           (complete
            (lambda (_start _end table _pred)
              (let ((expanded (car (nucleo-completion-try-completion "alp" table nil 3))))
                (should (equal expanded "alpb"))
                ;; Corfu collapses the two rows before checking for a sole match.
                (should (equal (nucleo-completion-all-completions expanded table) rows))
                (nucleo-completion-try-completion expanded table nil 4)
                (funcall (plist-get completion-extra-properties :exit-function)
                         expanded 'finished)))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should (equal nucleo-completion-query-history (list other))))))

(ert-deftest nucleo-completion-query-history-distinct-rows-explicit-choice-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (rows (list (propertize "alpb" 'source 'first)
                       (propertize "alpb" 'source 'second)))
           (nucleo-completion-query-history
            (list (cons (nucleo-completion--make-query-key "" "alpb" rows nil) "alpbmore")))
           selected
           (completion-extra-properties
            (list :exit-function (lambda (name _status)
                                   (setq selected (get-text-property 0 'source name)))))
           (complete
            (lambda (_start _end table _pred)
              (let* ((expanded (car (nucleo-completion-try-completion "alp" table nil 3)))
                     (matches (nucleo-completion-all-completions expanded table)))
                (should (equal expanded "alpb"))
                ;; Corfu keeps both overloads and the user selects the second.
                (funcall (plist-get completion-extra-properties :exit-function)
                         (cadr matches) 'finished)))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should (eq selected 'second))
      (should (equal (mapcar #'cdr nucleo-completion-query-history)
                     '("alpb" "alpbmore"))))))

(ert-deftest nucleo-completion-query-history-interrupted-automatic-insertion-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (rows '("alpb" "altar"))
           (other (cons (nucleo-completion--make-query-key "" "alpb" rows nil)
                        "alpbmore"))
           (nucleo-completion-query-history (list other))
           (completion-extra-properties nil)
           (complete
            (lambda (_start _end table _pred)
              (nucleo-completion-all-completions "al" table)
              (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
                (should (equal (nucleo-completion-try-completion "alp" table nil 3)
                               '("alpb" . 4))))
              (nucleo-completion-all-completions "alpb" table)
              (nucleo-completion-try-completion "alpb" table nil 4)
              (funcall (plist-get completion-extra-properties :exit-function)
                       "alpb" 'finished))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should (equal nucleo-completion-query-history (list other))))))

(ert-deftest nucleo-completion-query-history-initial-exact-auto-confirm-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (rows '("alpb"))
           (prior (cons (nucleo-completion--make-query-key "" "alpb" rows nil)
                        "alpbmore"))
           (nucleo-completion-query-history (list prior))
           calls
           (completion-extra-properties
            (list :exit-function (lambda (name status) (push (list name status) calls))))
           (complete
            (lambda (_start _end table _pred)
              ;; Corfu looks up the exact match for its exit callback
              ;; without displaying a popup or changing the input.
              (should (eq (nucleo-completion-try-completion "alpb" table nil 4) t))
              (let ((matches (nucleo-completion-all-completions "alpb" table)))
                (funcall (plist-get completion-extra-properties :exit-function)
                         (car matches) 'finished)))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should (equal calls '(("alpb" finished))))
      (should (equal nucleo-completion-query-history (list prior))))))

(ert-deftest nucleo-completion-query-history-initial-exact-overloads-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           ;; Exercise Nucleo's unique-name check without the native module
           ;; too.  Flex would offer the two rows for explicit selection.
           (completion-flex-nospace t)
           (rows (list (propertize "alpb" 'source 'first)
                       (propertize "alpb" 'source 'second)))
           (prior (cons (nucleo-completion--make-query-key "" "alpb" rows nil)
                        "alpbmore"))
           (nucleo-completion-query-history (list prior))
           calls
           (completion-extra-properties
            (list :exit-function (lambda (name status)
                                   (push (list (get-text-property 0 'source name) status)
                                         calls))))
           (complete
            (lambda (_start _end table _pred)
              ;; Corfu already decided to finish.  It fetches both overloads
              ;; only to restore properties for the exit callback.
              (should (eq (nucleo-completion-try-completion "alpb" table nil 4) t))
              (let ((matches (nucleo-completion-all-completions "alpb" table)))
                (should (= (length matches) 2))
                (funcall (plist-get completion-extra-properties :exit-function)
                         (car matches) 'finished)))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should (equal calls '((first finished))))
      (should (equal nucleo-completion-query-history (list prior))))))

(ert-deftest nucleo-completion-query-history-corfu-selection-test ()
  "Refresh and prompt TAB can finish the same probe as selected TAB."
  (dolist (action '(prompt-TAB automatic refreshed RET TAB))
    (with-temp-buffer
      (let* ((rows '("alpb" "alpc" "xalp"))
             (prior (cons (nucleo-completion--make-query-key "" "alpb" rows nil)
                          "alpbmore"))
             (nucleo-completion-query-history (list prior))
             (corfu--index (if (eq action 'prompt-TAB) -1 0))
             (corfu--base "")
             (corfu--candidates '("alpb"))
             calls props
             (completion-extra-properties
              (list :exit-function (lambda (name status) (push (list name status) calls))))
             (completion-in-region-function
              (lambda (_beg _end table _pred)
                (setq props completion-extra-properties)
                (nucleo-completion-all-completions "alp" table)))
             (finish (lambda ()
                       ;; Corfu tears down the popup before calling the exit function.
                       (let ((completion-in-region--data nil)
                             (completion-extra-properties props))
                         (corfu--exit-function "alpb" 'finished nil)))))
        (nucleo-completion-tests--with-query-history-advice
            (((symbol-function 'corfu--exit-function)
              (lambda (name status _rows)
                (funcall (plist-get completion-extra-properties :exit-function)
                         name status)))
             ((symbol-function 'corfu--insert)
              (lambda (status)
                (setq corfu--index -1)
                (when status (funcall finish)))))
          (insert "alp")
          (completion-in-region 1 (point) rows)
          (let ((completion-in-region-mode t)
                (completion-in-region--data (list 1 (copy-marker (point) t) rows nil props)))
            (insert "b")
            (should (equal (nucleo-completion-all-completions "alpb" rows)
                           '("alpb")))
            ;; Automatic confirmation can have a preselected row but
            ;; never asks Corfu to insert the selected candidate.
            (when (memq action '(RET TAB refreshed))
              (corfu--insert (and (eq action 'RET) 'finished)))
            (when (eq action 'refreshed)
              ;; A previous TAB did not finish.  A fresh listing for
              ;; the same text must not inherit that selection.
              (nucleo-completion-all-completions "alpb" rows))
            (unless (eq action 'RET)
              (should (eq (nucleo-completion-try-completion "alpb" rows nil 4) t))
              (funcall finish)))
          (should (equal calls '(("alpb" finished))))
          (should (equal nucleo-completion-query-history
                         (if (memq action '(RET TAB))
                             (list (cons (car prior) "alpb") prior)
                           (list prior)))))))))

(ert-deftest nucleo-completion-query-history-corfu-operator-test ()
  "Learn the displayed query even when TAB interprets the selected name as a pattern."
  (skip-unless (nucleo-completion--module-ready-p))
  (dolist (name '("alpb$" "^alpb"))
    (dolist (key '(RET TAB interrupted-TAB mismatch))
      (with-temp-buffer
        (let* ((nucleo-completion-query-history-mode t)
               (nucleo-completion-query-history nil)
               (rows (list "alpa" name))
               (corfu--base "")
               (corfu--candidates rows)
               (corfu--index 1)
               (value (if (eq key 'mismatch) "alpa" name))
               calls
               (completion-extra-properties
                (list :exit-function (lambda (s status) (push (list s status) calls))))
               (complete
                (lambda (_start _end table _pred)
                  (should (member name (nucleo-completion-all-completions "alp" table)))
                  (let ((completion-in-region--data
                         (list 1 (point-marker) rows nil completion-extra-properties)))
                    (nucleo-completion--corfu-insert (and (eq key 'RET) 'finished)))
                  (setq corfu--index -1)
                  (when (memq key '(TAB interrupted-TAB))
                    ;; Corfu already validated the literal candidate.  The
                    ;; probe only decides whether completion can continue.
                    (should (test-completion name table))
                    (cl-letf (((symbol-function 'input-pending-p)
                               (lambda (&rest _) (eq key 'interrupted-TAB))))
                      (should-not (nucleo-completion-try-completion
                                   name table nil (length name)))))
                  (nucleo-completion--corfu-exit value 'finished nil)
                  (funcall (plist-get completion-extra-properties :exit-function)
                           value 'finished))))
          (nucleo-completion--region-query complete 1 1 rows)
          (should (equal calls (list (list value 'finished))))
          (should (equal nucleo-completion-query-history
                         (when (memq key '(RET TAB))
                           (list (cons (nucleo-completion--make-query-key "" "alp" rows nil)
                                       name))))))))))

(ert-deftest nucleo-completion-query-history-minibuffer-late-update-test ()
  "Capture the ranking that Vertico refreshes immediately before RET."
  (dolist (input '("alpb" "alpm"))
    (with-temp-buffer
      (let* ((nucleo-completion-query-history-mode t)
             (minibuffer-history-variable 'minibuffer-history)
             (minibuffer-setup-hook nil)
             (rows '("alpa" "alpb" "alpbmore"))
             (exact (equal input "alpb"))
             (choice (if exact input "alpbmore")))
        (setq-local pre-command-hook nil)
        (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t))
                  ((symbol-function 'minibuffer-contents-no-properties) (lambda () input)))
          (let* ((key (nucleo-completion--make-query-key "" input rows nil))
                 (prior (list (cons key "alpbmore")))
                 (nucleo-completion-query-history (and exact prior)))
            (nucleo-completion--read-query
             (lambda ()
               (nucleo-completion-all-completions "alp" rows)
               ;; The last character arrived with RET.  Vertico's default-depth
               ;; prepare hook is the first place the final ranking is available.
               (add-hook 'pre-command-hook
                         (lambda () (nucleo-completion-all-completions input rows)) nil t)
               (run-hooks 'minibuffer-setup-hook)
               (run-hooks 'pre-command-hook)
               choice))
            (should (equal nucleo-completion-query-history
                           (if exact (cons (cons key input) prior) prior)))))))))

(ert-deftest nucleo-completion-query-history-initial-exact-popup-test ()
  (dolist (key '(RET TAB))
    (with-temp-buffer
      (let* ((nucleo-completion-query-history-mode t)
             (rows '("alpb"))
             (nucleo-completion-query-history
              (list (cons (nucleo-completion--make-query-key "" "alpb" rows nil) "alpbmore")))
             (completion-extra-properties nil)
             props
             (complete (lambda (_start _end table _pred)
                         (setq props completion-extra-properties)
                         (should (eq (nucleo-completion-try-completion "alpb" table nil 4) t)))))
        (insert "alpb")
        (nucleo-completion--region-query complete 1 (point) rows)
        ;; With corfu-on-exact-match set to show, the popup is updated
        ;; after completion-in-region returns.  The user can then select it.
        (let ((completion-in-region-mode t)
              (completion-in-region--data (list 1 (point-marker) rows nil props)))
          (nucleo-completion-all-completions "alpb" rows)
          (when (eq key 'TAB)
            (nucleo-completion-try-completion "alpb" rows nil 4)))
        (funcall (plist-get props :exit-function) "alpb" 'finished)
        (should (equal (mapcar #'cdr nucleo-completion-query-history)
                       '("alpb" "alpbmore")))))))

(ert-deftest nucleo-completion-query-history-explicit-exact-region-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (rows '("alp" "alpb"))
           (nucleo-completion-query-history
            (list (cons (nucleo-completion--make-query-key "" "alp" rows nil) "alpb")))
           (completion-extra-properties nil)
           (complete (lambda (_start _end table _pred)
                       (nucleo-completion-all-completions "alp" table)
                       (nucleo-completion-try-completion "alp" table nil 3)
                       (funcall (plist-get completion-extra-properties :exit-function)
                                "alp" 'finished))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should (equal (mapcar #'cdr nucleo-completion-query-history)
                     '("alp" "alpb"))))))

(ert-deftest nucleo-completion-query-history-interrupted-exact-insertion-test ()
  (dolist (rows '(("alp" "altar") ("alp" "alpb")))
    (with-temp-buffer
      (let* ((nucleo-completion-query-history-mode t)
             (nucleo-completion-query-history nil)
             (completion-extra-properties nil)
             (complete
              (lambda (_start _end table _pred)
                (nucleo-completion-all-completions "al" table)
                (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
                  (should (equal (nucleo-completion-try-completion "alp" table nil 3)
                                 (if (member "altar" table) t '("alp" . 3)))))
                (funcall (plist-get completion-extra-properties :exit-function)
                         "alp" 'finished))))
        (nucleo-completion--region-query complete 1 1 rows)
        (should-not nucleo-completion-query-history)))))

(ert-deftest nucleo-completion-query-history-resumes-after-interruption-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (rows '("alpa" "alpb"))
           (completion-extra-properties nil)
           (complete
            (lambda (_start _end table _pred)
              (nucleo-completion-all-completions "a" table)
              (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
                (nucleo-completion-try-completion "al" table nil 2))
              ;; A fresh expansion to a common prefix offers a real choice.
              (let ((expanded (car (nucleo-completion-try-completion "al" table nil 2))))
                (should (equal expanded "alp"))
                (should (equal (nucleo-completion-all-completions expanded table) rows))
                (funcall (plist-get completion-extra-properties :exit-function)
                         "alpb" 'finished)))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should (equal nucleo-completion-query-history
                     (list (cons (nucleo-completion--make-query-key "" "alp" rows nil)
                                 "alpb")))))))

(ert-deftest nucleo-completion-query-history-try-only-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (rows '("alpb"))
           (completion-extra-properties nil)
           (complete (lambda (_start _end table _pred)
                       (let ((match (nucleo-completion-try-completion "alp" table nil 3)))
                         (funcall (plist-get completion-extra-properties :exit-function)
                                  (car match) 'finished)))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should (equal nucleo-completion-query-history
                     (list (cons (nucleo-completion--make-query-key "" "alp" rows nil)
                                 "alpb")))))))

(ert-deftest nucleo-completion-query-history-interrupted-category-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (completion-extra-properties nil)
           (category 'first)
           (table (lambda (_input _pred action)
                    (cond ((eq action t) '("alpa" "alpb"))
                          ((eq action 'metadata) (list 'metadata (cons 'category category))))))
           (complete
            (lambda (_start _end source _pred)
              (nucleo-completion-all-completions "al" source)
              (setq category 'second)
              (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
                ;; Both categories have the same preference, so the rows
                ;; remain usable even though the learning key has changed.
                (should (equal (nucleo-completion-all-completions "al" source)
                               '("alpa" "alpb"))))
              (funcall (plist-get completion-extra-properties :exit-function)
                       "alpb" 'finished))))
      (nucleo-completion--region-query complete 1 1 table)
      (should-not nucleo-completion-query-history)
      (should-not (nucleo-completion--ranked-query "al"))
      (nucleo-completion-all-completions "al" table)
      (should (nucleo-completion--ranked-query "al")))))

(ert-deftest nucleo-completion-query-history-exact-choice-test ()
  "A literal match wins even over the choice for that very input."
  (with-temp-buffer
    (let ((nucleo-completion-query-history-mode t)
          (nucleo-completion-query-history nil)
          (rows '("alpb" "alp" "alpc")))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () nil)))
        (should (equal (nucleo-completion-all-completions "alp" rows)
                       '("alp" "alpb" "alpc")))
        (nucleo-completion--remember-choice nucleo-completion--saved-result "alpc")
        (should (equal (nucleo-completion-all-completions "alp" rows)
                       '("alp" "alpc" "alpb")))
        (should (equal (nucleo-completion-all-completions "al" rows)
                       '("alpc" "alpb" "alp")))
        (let ((nucleo-completion-query-history-mode nil))
          (should (equal (nucleo-completion-all-completions "alp" rows) rows)))))))

(ert-deftest nucleo-completion-query-history-empty-region-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (rows '("alpa" "alpb"))
           (completion-extra-properties nil)
           (complete (lambda (_start _end table _pred)
                       (nucleo-completion-all-completions "al" table)
                       (should (equal (nucleo-completion-all-completions "" table) rows))
                       (funcall (plist-get completion-extra-properties :exit-function)
                                "alpb" 'finished))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should-not nucleo-completion-query-history))))

(ert-deftest nucleo-completion-query-history-interrupted-region-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (rows '("alpa" "alpb"))
           (completion-extra-properties nil)
           props
           (complete (lambda (_start _end table _pred)
                       (setq props completion-extra-properties)
                       (nucleo-completion-all-completions "al" table))))
      (dolist (input '("alp" "al"))
        (let ((nucleo-completion-query-history nil))
          (nucleo-completion--region-query complete 1 1 rows)
          ;; Corfu refreshes the popup after the initial call has returned.
          (erase-buffer)
          (insert input)
          (let ((completion-in-region-mode t)
                (completion-in-region--data (list 1 (point-marker) rows nil props)))
            (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
              (should (equal (nucleo-completion-all-completions input rows) rows))))
          (funcall (plist-get props :exit-function) "alpb" 'finished)
          (if (equal input "al")
              (should (equal nucleo-completion-query-history
                             (list (cons (nucleo-completion--make-query-key "" "al" rows nil)
                                         "alpb"))))
            (should-not nucleo-completion-query-history)))))))

(ert-deftest nucleo-completion-query-history-interrupted-insertion-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (rows '("alpb" "altar"))
           (completion-extra-properties nil)
           (complete (lambda (_start _end table _pred)
                       (nucleo-completion-all-completions "al" table)
                       (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
                         (should (equal (nucleo-completion-try-completion "alp" table nil 3)
                                        '("alpb" . 4))))
                       (funcall (plist-get completion-extra-properties :exit-function)
                                "alpb" 'finished))))
      (nucleo-completion--region-query complete 1 1 rows)
      (should-not nucleo-completion-query-history))))

(ert-deftest nucleo-completion-query-history-interrupted-extension-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (rows '("alpa" "alpb"))
           (key (nucleo-completion--make-query-key "" "alp" rows nil))
           (nucleo-completion-query-history (list (cons key "alpb") (cons key "alpa"))))
      (should (equal (nucleo-completion-all-completions "al" rows) '("alpb" "alpa")))
      (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
        ;; An extension can reuse the ranking until another selection changes it.
        (should (equal (nucleo-completion-all-completions "alp" rows)
                       '("alpb" "alpa")))
        (setq nucleo-completion-query-history (reverse nucleo-completion-query-history))
        (should-not (nucleo-completion-all-completions "alp" rows))
        (should-not (nucleo-completion-try-completion "alp" rows nil 3))))))

(ert-deftest nucleo-completion-query-history-interrupted-fuzzy-test ()
  "Reject stale rows when extending an abbreviation changes history order."
  (with-temp-buffer
    (let ((nucleo-completion-query-history-mode t)
          (nucleo-completion-query-history nil)
          (rows '("sv-mode" "save-buffer" "symbol-value")))
      (dolist (step '(("sv" "symbol-value") ("sav" "save-buffer")))
        (nucleo-completion-all-completions (car step) rows)
        (nucleo-completion--remember-choice nucleo-completion--saved-result (cadr step)))
      (should (equal (nucleo-completion-all-completions "s" rows)
                     '("save-buffer" "symbol-value" "sv-mode")))
      (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
        (should-not (nucleo-completion-all-completions "sv" rows)))
      (should (equal (nucleo-completion-all-completions "sv" rows)
                     '("symbol-value" "save-buffer" "sv-mode"))))))

(ert-deftest nucleo-completion-query-history-interrupted-exact-test ()
  "An interrupted extension can turn a lower row into an exact match."
  (with-temp-buffer
    (let ((nucleo-completion-query-history-mode t)
          (nucleo-completion-query-history nil)
          (rows '("alpb" "alp")))
      (nucleo-completion-all-completions "alp" rows)
      (nucleo-completion--remember-choice nucleo-completion--saved-result "alpb")
      (should (equal (nucleo-completion-all-completions "al" rows) rows))
      (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
        (should (equal (nucleo-completion-all-completions "alp" rows) '("alp" "alpb")))
        (should-not (nucleo-completion--ranked-query "alp"))))))

(ert-deftest nucleo-completion-query-history-snapshot-scope-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (rows '("alpa" "alpb"))
           (key (nucleo-completion--make-query-key "" "alp" rows nil))
           (other (nucleo-completion--make-query-key "/other/" "al" rows nil))
           (nucleo-completion-query-history (list (cons key "alpb") (cons other "alpa"))))
      (nucleo-completion-all-completions "alp" rows)
      (let ((context (nucleo-completion--result-context nucleo-completion--saved-result)))
        (should-not (memq nucleo-completion-query-history
                          (nucleo-completion--context-settings context)))
        (setq nucleo-completion-query-history (list (cons key "alpb")))
        (should (nucleo-completion--completion-context-matches-p context rows nil nil))
        (setq nucleo-completion-query-history nil)
        (should-not (nucleo-completion--completion-context-matches-p context rows nil nil))))))

(ert-deftest nucleo-completion-query-history-delayed-region-test ()
  (with-temp-buffer
    (let* ((nucleo-completion-query-history-mode t)
           (nucleo-completion-query-history nil)
           (rows '("alpa" "alpb"))
           (completion-extra-properties nil)
           sessions
           (complete (lambda (_start _end table _pred)
                       (push completion-extra-properties sessions)
                       (nucleo-completion-all-completions "a" table))))
      (nucleo-completion--region-query complete 1 1 rows)
      (let ((first (car sessions)))
        ;; The frontend refines the first session before another session
        ;; ranks the very same table.
        (insert "alp")
        (let ((completion-in-region-mode t)
              (completion-in-region--data (list 1 (point-marker) rows nil first)))
          (nucleo-completion-all-completions "alp" rows)
          ;; Same table, but this ranking is outside the popup's field.
          (nucleo-completion-all-completions "al" rows))
        (nucleo-completion--region-query complete 1 1 rows)
        (nucleo-completion-all-completions "al" rows)
        (funcall (plist-get first :exit-function) "alpb" 'finished)
        (should (equal nucleo-completion-query-history
                       (list (cons (nucleo-completion--make-query-key "" "alp" rows nil)
                                   "alpb"))))
        (funcall (plist-get (car sessions) :exit-function) "alpa" 'finished)
        (should (equal (mapcar #'cdr nucleo-completion-query-history)
                       '("alpa" "alpb")))))))

(provide 'nucleo-completion-query-history-tests)
;;; nucleo-completion-query-history-tests.el ends here
