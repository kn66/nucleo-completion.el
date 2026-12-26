;;; nucleo-completion-corfu-tests.el --- Optional Corfu integration tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(declare-function corfu--in-region-1 "ext:corfu" (beg end table pred))
(declare-function corfu-auto--complete-deferred "ext:corfu-auto" (&optional tick))
(declare-function corfu--update "ext:corfu" (&optional interruptible))
(declare-function corfu--goto "ext:corfu" (index))
(declare-function corfu--exhibit "ext:corfu" ())
(declare-function corfu-quit "ext:corfu" ())
(declare-function corfu-insert "ext:corfu" ())
(declare-function corfu-complete "ext:corfu" ())
(defvar corfu--index)
(defvar corfu--candidates)
(defvar corfu-mode)
(defvar corfu-preselect)
(defvar corfu-auto-prefix)
(defvar corfu-on-exact-match)
(defvar corfu-history--hash)
(defvar savehist-mode)
(defvar savehist-minibuffer-history-variables)

(defmacro nucleo-completion-tests--with-corfu (&rest body)
  "Run BODY with real Corfu commands and an isolated learning history.
Enter Corfu after its graphical support check.  Update the candidates
without drawing a child frame, so these tests also work in batch Emacs."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (require 'corfu nil t))
     (with-temp-buffer
       (buffer-enable-undo)
       (let ((completion-styles '(nucleo))
             (completion-category-defaults nil)
             (completion-category-overrides nil)
             (completion-cycle-threshold nil)
             (completion-in-region-function #'corfu--in-region-1)
             (corfu-on-exact-match nil)
             (corfu-preselect 'prompt)
             ;; Suppress the history insertion method and its Savehist
             ;; registration.  An installed sorter can still use its cache.
             (corfu-history-mode nil)
             (corfu-history nil)
             (corfu-history--hash nil)
             (nucleo-completion-query-history nil)
             (enabled nucleo-completion-query-history-mode))
         (unwind-protect
             (progn
               (unless enabled (nucleo-completion-query-history-mode 1))
               ,@body)
           (when completion-in-region-mode (corfu-quit))
           (unless enabled (nucleo-completion-query-history-mode -1)))))))

(ert-deftest nucleo-completion-corfu-history-isolation-test ()
  "Real insertions must leave the caller's Corfu history and Savehist alone."
  (skip-unless (require 'corfu-history nil t))
  (let* ((cache (make-hash-table :test #'equal))
         (corfu-history--hash cache)
         (corfu-history-mode t)
         (corfu-history (list "prior"))
         (savehist-mode t)
         (savehist-minibuffer-history-variables '(minibuffer-history)))
    (nucleo-completion-tests--with-corfu
      (insert "alp")
      (completion-in-region 1 (point) '("alpa" "alpb"))
      (corfu--update)
      (corfu--goto (seq-position corfu--candidates "alpb"))
      (corfu-insert)
      (should (equal (buffer-string) "alpb")))
    (should corfu-history-mode)
    (should (equal corfu-history '("prior")))
    (should (eq corfu-history--hash cache))
    (should (equal savehist-minibuffer-history-variables '(minibuffer-history)))))

(ert-deftest nucleo-completion-corfu-auto-query-history-test ()
  "Learn the initial popup and later updates, ahead of prefix matches."
  (dolist (command '(corfu-insert corfu-complete))
    (nucleo-completion-tests--with-corfu
      (skip-unless (require 'corfu-auto nil t))
      (let* ((rows '("symbolp" "symbol-file" "bare-symbol"))
             (corfu-preselect 'first)
             calls
             (completion-at-point-functions
              (list (lambda ()
                      (list 1 (point) rows :exit-function
                            (lambda (name status) (push (list name status) calls)))))))
        (cl-letf (((symbol-function 'corfu--exhibit) #'corfu--update))
          (insert "sym")
          (corfu-auto--complete-deferred)
          (should (equal (car (last corfu--candidates)) "bare-symbol"))
          (corfu--goto (seq-position corfu--candidates "bare-symbol"))
          (funcall command)
          (should (equal calls '(("bare-symbol" finished))))
          (should (equal (cdar nucleo-completion-query-history) "bare-symbol"))
          (erase-buffer)
          (insert "sym")
          (corfu-auto--complete-deferred)
          (should (equal (car corfu--candidates) "bare-symbol"))
          (should (= corfu--index 0))
          (delete-char -1)
          (corfu--update)
          (should (equal (car corfu--candidates) "bare-symbol"))
          ;; Keep the user's selection as the learned row moves past it.
          (corfu--goto (seq-position corfu--candidates "symbol-file"))
          (insert "m")
          (corfu--update)
          (should (equal (car corfu--candidates) "bare-symbol"))
          (should (equal (nth corfu--index corfu--candidates) "symbol-file"))
          (funcall command)
          (should (equal (mapcar #'cdr nucleo-completion-query-history)
                         '("symbol-file" "bare-symbol"))))))))

(ert-deftest nucleo-completion-corfu-candidate-recency-test ()
  "Rank all related inputs, with exact choices ahead of abbreviations."
  (nucleo-completion-tests--with-corfu
    (skip-unless (require 'corfu-auto nil t))
    (let* ((corfu-auto-prefix 1)
           (rows '("sv-mode" "sval-mode" "symbolp" "save-buffer" "symbol-value"
                   "basic-save-buffer"))
           (completion-at-point-functions (list (lambda () (list 1 (point) rows)))))
      (cl-letf (((symbol-function 'corfu--exhibit) #'corfu--update))
        (dolist (step '(("symv" nil "symbol-value")
                        ("s" ("symbol-value"))
                        ("sy" ("symbol-value"))
                        ("sval" ("sval-mode"))
                        ("sv" ("symbol-value" "sv-mode"))
                        ("sav" nil "save-buffer")
                        ("bsv" nil "basic-save-buffer")
                        ("sv" ("save-buffer" "symbol-value" "sv-mode") "symbol-value")
                        ("sv" ("symbol-value" "save-buffer" "sv-mode"))
                        ("sav" ("save-buffer"))
                        ("save-buffer" ("save-buffer"))
                        ("sv" ("symbol-value") "save-buffer")
                        ("sv" ("save-buffer" "symbol-value" "sv-mode"))
                        ("symv" ("symbol-value"))))
          (pcase-let ((`(,input ,top ,selection) step))
            (erase-buffer)
            (insert input)
            (corfu-auto--complete-deferred)
            (when top
              (should (equal (take (length top) corfu--candidates) top)))
            (if selection
                (progn
                  (corfu--goto (seq-position corfu--candidates selection))
                  (corfu-insert)
                  (should (equal (buffer-string) selection)))
              (corfu-quit))))))))

(ert-deftest nucleo-completion-corfu-expression-query-history-test ()
  "Corfu inside M-: learns the symbol field, not the entire expression."
  (nucleo-completion-tests--with-corfu
    (skip-unless (require 'corfu-auto nil t))
    (let* ((corfu-mode t)
           (minibuffer-history-variable 'read-expression-history)
           (rows '("symbolp" "bare-symbol"))
           (completion-at-point-functions (list (lambda () (list 2 (point) rows)))))
      (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t))
                ((symbol-function 'corfu--exhibit) #'corfu--update))
        (insert "(sym")
        (corfu-auto--complete-deferred)
        (insert "b")
        (corfu--update)
        (corfu--goto (seq-position corfu--candidates "bare-symbol"))
        (corfu-insert)
        (should (equal (buffer-string) "(bare-symbol"))
        (should (equal (nucleo-completion--learned-choices
                        (nucleo-completion--make-query-key "" "symb" rows nil))
                       '("bare-symbol")))))))

(ert-deftest nucleo-completion-corfu-selection-test ()
  "Both commands promote the selected row and retain older choices."
  (dolist (command '(corfu-insert corfu-complete))
    (nucleo-completion-tests--with-corfu
      (let* ((rows '("alpa" "alpb" "ama" "alpbmore"))
             (other (cons (nucleo-completion--make-query-key "" "alpb" rows nil) "alpbmore")))
        (setq nucleo-completion-query-history (list other))
        (insert "a")
        (completion-in-region 1 (point) rows)
        (insert "lp")
        (corfu--update)
        (corfu--goto (seq-position corfu--candidates "alpb"))
        (funcall command)
        (should-not completion-in-region-mode)
        (should (equal (buffer-string) "alpb"))
        (should (equal nucleo-completion-query-history
                       (list (cons (nucleo-completion--make-query-key "" "alp" rows nil)
                                   "alpb")
                             other)))))))

(ert-deftest nucleo-completion-corfu-operator-test ()
  "TAB's continuation probe may fail on the literal name chosen by the user."
  (skip-unless (nucleo-completion--module-ready-p))
  (dolist (name '("alpb$" "^alpb"))
    (dolist (command '(corfu-insert corfu-complete))
      (nucleo-completion-tests--with-corfu
        (let* ((rows (list "alpa" name))
               (key (nucleo-completion--make-query-key "" "alp" rows nil)))
          (insert "alp")
          (completion-in-region 1 (point) rows)
          (corfu--update)
          (corfu--goto (seq-position corfu--candidates name))
          (funcall command)
          (should-not completion-in-region-mode)
          (should (equal (buffer-string) name))
          (should (equal nucleo-completion-query-history (list (cons key name)))))))))

(ert-deftest nucleo-completion-corfu-exact-test ()
  "Only a selected row updates recency, even in a one-row popup."
  (dolist (action '(automatic prompt-TAB corfu-insert corfu-complete))
    (nucleo-completion-tests--with-corfu
      (let* ((rows '("alpb"))
             (key (nucleo-completion--make-query-key "" "alpb" rows nil))
             (prior (list (cons key "alpbmore")))
             (corfu-on-exact-match (unless (eq action 'automatic) 'show))
             calls
             (completion-extra-properties
              (list :exit-function (lambda (s status) (push (list s status) calls)))))
        (setq nucleo-completion-query-history prior)
        (insert "alpb")
        (completion-in-region 1 (point) rows)
        (unless (eq action 'automatic)
          (should completion-in-region-mode)
          (corfu--update)
          (should (= corfu--index -1))
          (if (eq action 'prompt-TAB)
              (corfu-complete)
            (corfu--goto 0)
            (funcall action)))
        (should-not completion-in-region-mode)
        (should (equal calls '(("alpb" finished))))
        (should (equal nucleo-completion-query-history
                       (if (memq action '(automatic prompt-TAB))
                           prior
                         (cons (cons key "alpb") prior))))))))

(ert-deftest nucleo-completion-corfu-automatic-refresh-test ()
  "Typing the final character can finish a popup without selecting a row."
  (nucleo-completion-tests--with-corfu
    (let* ((rows '("alpb" "alpc" "xalp"))
           (key (nucleo-completion--make-query-key "" "alpb" rows nil))
           (prior (list (cons key "alpbmore")))
           (corfu-on-exact-match 'insert))
      (setq nucleo-completion-query-history prior)
      (insert "alp")
      (completion-in-region 1 (point) rows)
      (corfu--update)
      (insert "b")
      (corfu--exhibit)
      (should-not completion-in-region-mode)
      (should (equal nucleo-completion-query-history prior)))))

(ert-deftest nucleo-completion-corfu-ignored-extensions-test ()
  "Filtering ignored files can leave a single automatic match."
  (nucleo-completion-tests--with-corfu
    (let* ((directory (make-temp-file "nucleo-corfu-" t))
           (default-directory (file-name-as-directory directory))
           (minibuffer-completing-file-name t)
           (completion-ignored-extensions '(".o"))
           (table #'read-file-name-internal)
           (key (nucleo-completion--make-query-key "" "alpb" table nil))
           (prior (list (cons key "alpbmore")))
           calls
           (completion-extra-properties
            (list :exit-function (lambda (s status) (push (list s status) calls)))))
      (unwind-protect
          (progn
            (with-temp-file "alpb")
            (with-temp-file "alpb.o")
            (setq nucleo-completion-query-history prior)
            (insert "alp")
            (completion-in-region 1 (point) table)
            (should-not completion-in-region-mode)
            (should (equal calls '(("alpb" finished))))
            (should (equal nucleo-completion-query-history prior)))
        (delete-directory directory t)))))

(ert-deftest nucleo-completion-corfu-overloads-test ()
  "Corfu collapses identical rows and preserves properties on distinct ones."
  (dolist (action '(identical initial-exact select-second))
    (nucleo-completion-tests--with-corfu
      (let* ((source (if (eq action 'identical) 'first 'second))
             (rows (list (propertize "alpb" 'source 'first)
                         (propertize "alpb" 'source source)))
             (key (nucleo-completion--make-query-key "" "alpb" rows nil))
             (prior (list (cons key "alpbmore")))
             ;; Use Nucleo's unique-name insertion path even without Rust.
             (completion-flex-nospace t)
             calls
             (completion-extra-properties
              (list :exit-function
                    (lambda (s status)
                      (push (list (get-text-property 0 'source s) status) calls)))))
        (setq nucleo-completion-query-history prior)
        (insert (if (eq action 'initial-exact) "alpb" "alp"))
        (completion-in-region 1 (point) rows)
        (when (eq action 'select-second)
          (should completion-in-region-mode)
          (corfu--update)
          (should (= (length corfu--candidates) 2))
          (corfu--goto 1)
          (corfu-insert))
        (should-not completion-in-region-mode)
        (if (eq action 'select-second)
            (progn
              (should (equal calls '((second finished))))
              (should (equal nucleo-completion-query-history
                             (cons (cons key "alpb") prior))))
          (should (equal calls '((first finished))))
          (should (equal nucleo-completion-query-history prior)))))))

(provide 'nucleo-completion-corfu-tests)
;;; nucleo-completion-corfu-tests.el ends here
