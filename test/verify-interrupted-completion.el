;;; verify-interrupted-completion.el --- Bounded check of interrupted reuse -*- lexical-binding: t; -*-

(require 'nucleo-completion)

(defun nucleo-verify-interrupted-completion ()
  "Check snapshot eligibility through both public completion entry points."
  (let ((cached-table (list "foobar"))
        (other-table (list "foobar"))
        (completion-ignore-case nil)
        (nucleo-completion-languages nil)
        (cases 0))
    (dolist (entry '((nucleo-completion-try-completion
                     . nucleo-completion--try-completion-1)
                    (nucleo-completion-all-completions
                     . nucleo-completion--all-completions-1)))
      (dolist (interruption '(input module))
        (dotimes (mask 64)
          (pcase-let ((`(,snapshot ,same-prefix ,same-table ,same-predicate
                         ,same-regexp ,expanders)
                       (mapcar (lambda (bit)
                                 (not (zerop (logand mask (ash 1 bit)))))
                               '(0 1 2 3 4 5))))
            (dolist (edit '((same . "fo") (extend . "foo") (delete . "f")
                            (replace . "ba") (clear . "")))
              (let* ((nucleo-completion-regexp-functions
                      (and expanders (list #'identity)))
                     (nucleo-completion--saved-result nil)
                     (nucleo-completion--filtering-p nil)
                     (table (if same-table cached-table other-table))
                     (predicate (unless same-predicate #'identity))
                     (completion-regexp-list (unless same-regexp '(".*")))
                     (inserting (eq (car entry) 'nucleo-completion-try-completion))
                     (eligible (and snapshot same-prefix same-table same-predicate
                                    same-regexp
                                    (not (and inserting expanders))
                                    (or (eq (car edit) 'same)
                                        (and (eq (car edit) 'extend)
                                             (not expanders)))))
                     (expected (when eligible
                                 (if inserting
                                     '("foobar" . 6)
                                   '("foobar"))))
                     actual)
                (when snapshot
                  (nucleo-completion--record-current-result
                   (if same-prefix "" "/") "fo" cached-table
                   (nucleo-completion--completion-context cached-table nil nil)))
                (cl-letf (((symbol-function 'input-pending-p)
                           (lambda (&rest _) (eq interruption 'input)))
                          ((symbol-function (cdr entry))
                           (lambda (&rest _)
                             (unless (eq interruption 'module)
                               (error "Pending input did not short-circuit scoring"))
                             nucleo-completion--interrupted-sentinel)))
                  (setq actual (funcall (car entry) (cdr edit) table predicate nil)))
                (unless (equal actual expected)
                  (error "%S / %S / %S / %S: expected %S, observed %S"
                         (car entry) interruption (car edit)
                         (list :snapshot snapshot :same-prefix same-prefix
                               :same-table same-table :same-predicate same-predicate
                               :same-regexp same-regexp :expanders expanders)
                         expected actual))
                (cl-incf cases)))))))
    (message "Interrupted snapshot eligibility: %d cases passed (Emacs %s)"
             cases emacs-version)))
