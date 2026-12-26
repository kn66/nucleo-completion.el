;;; nucleo-completion-query-history.el --- Promote recent selections  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Associate a selection with the ranking displayed before insertion.
;; Minibuffers return a value directly.  Region completion can instead
;; finish in a later command, after several intermediate rankings.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nucleo-completion-core)
(require 'nucleo-completion-match)
(require 'nucleo-completion-state)
(require 'nucleo-completion-corfu)

(defvar nucleo-completion-query-history-mode)

(defvar nucleo-completion-query-history nil
  "Distinct (KEY . NAME) pairs, most recently selected first.")

(defun nucleo-completion--make-query-key (prefix pattern table pred)
  "Return (SOURCE . PATTERN) for nonempty PATTERN under PREFIX.
Ask TABLE for its category with the full input and PRED."
  (when (and (not (string-empty-p pattern))
             (not (and (minibufferp) (eq minibuffer-history-variable t))))
    (let ((source (list (if (minibufferp) 'minibuffer 'buffer)
                        (if (minibufferp) minibuffer-history-variable major-mode)
                        (completion-metadata-get
                         (completion-metadata (concat prefix pattern) table pred) 'category)
                        (substring-no-properties prefix))))
      (cons source (substring-no-properties pattern)))))

(defun nucleo-completion--learned-choices (key)
  "Return distinct choices for KEY, most recent first within each group.
Compare the current pattern to saved inputs from the same source.
Prefer exact matches, then literal prefixes, then subsequences
starting with the same character.  All comparisons are case-sensitive."
  (when key
    (let ((pattern (cdr key))
          (case-fold-search nil)
          exact prefixes fuzzy)
      (cl-loop for ((source . input) . name) in nucleo-completion-query-history
               when (equal source (car key))
               do (cond ((equal pattern input) (push name exact))
                        ((string-prefix-p pattern input) (push name prefixes))
                        ((and (= (aref pattern 0) (aref input 0))
                              (nucleo-completion--subsequence-p pattern input))
                         (push name fuzzy))))
      (delete-dups (nconc (nreverse exact) (nreverse prefixes) (nreverse fuzzy))))))

(defun nucleo-completion--promote-choices (choices matches pattern)
  "Order MATCHES with literal PATTERN first, then live rows in CHOICES order.
Promote only the first row per name, preserving text properties and
the order of remaining rows.  MATCHES may share cells with the table."
  ;; A literal row is often absent.  In that case a single learned
  ;; choice can still use the fast list search below.
  (when (and pattern (not (equal pattern (car choices))) (member pattern matches))
    (push pattern choices))
  (cond
   ((null choices) matches)
   ((null (cdr choices))
    (let ((winner (member (car choices) matches)))
      (if (or (null winner) (eq winner matches))
          matches
        (let (before)
          (while (not (eq matches winner))
            (push (pop matches) before))
          (cons (car winner) (nconc (nreverse before) (cdr winner)))))))
   (t
    ;; Index slots in reverse so a learned PATTERN uses its literal slot.
    (let ((pending (make-hash-table :test #'equal))
          (cursor matches)
          promoted remaining)
      (dolist (choice (reverse choices))
        (push nil promoted)
        (puthash choice promoted pending))
      ;; Many remembered names may be absent.  Copy only the rows
      ;; before each hit and share the entire tail after the last one.
      (while (and cursor (> (hash-table-count pending) 0))
        (when-let* ((row (car cursor))
                    (slot (gethash row pending)))
          (setcar slot row)
          (remhash row pending)
          (while (not (eq matches cursor))
            (push (pop matches) remaining))
          (pop matches))
        (setq cursor (cdr cursor)))
      (nconc (delq nil promoted) (nreverse remaining) matches)))))

(defun nucleo-completion--remember-choice (result value)
  "Move the selected candidate VALUE from RESULT to the front of history."
  (when-let* ((nucleo-completion-query-history-mode)
              (result)
              (context (nucleo-completion--result-context result))
              (key (nucleo-completion--context-query-key context))
              (prefix (nucleo-completion--result-prefix result))
              ((stringp value))
              ((string-prefix-p prefix value))
              (choice (substring-no-properties value (length prefix)))
              ((member choice (nucleo-completion--result-candidates result))))
    (let ((entry (cons key choice)))
      (setq nucleo-completion-query-history
            (take 200 (cons entry (remove entry nucleo-completion-query-history)))))))

(defun nucleo-completion--ranked-query (input)
  "Return the saved ranking only if it describes the entire INPUT.
An interrupted extension can display rows from a shorter query, but
that query must never learn the selection made for the longer input."
  (let ((result nucleo-completion--saved-result))
    (and result
         nucleo-completion--current-query-key
         (equal nucleo-completion--current-query-key
                (nucleo-completion--context-query-key (nucleo-completion--result-context result)))
         (equal input (concat (nucleo-completion--result-prefix result)
                              (nucleo-completion--result-pattern result)))
         result)))

(defvar nucleo-completion--query-history-generation (make-symbol "query-history")
  "Identity shared by completion sessions until learning is disabled.
Frontends can retain an exit callback across an unload and reload.")

(defun nucleo-completion--read-query (read-function &rest args)
  "Learn from a normal return of READ-FUNCTION with ARGS.
Capture the ranked field before the UI replaces it with the selection."
  (let* ((generation nucleo-completion--query-history-generation)
         result
         ;; Both the local hook and this advice can outlive the module.
         (capture (lambda ()
                    (when (eq generation (bound-and-true-p
                                          nucleo-completion--query-history-generation))
                      (setq result (nucleo-completion--ranked-query
                                    (minibuffer-contents-no-properties))))))
         (value (minibuffer-with-setup-hook
                    ;; Vertico may finish a pending update in its default-depth
                    ;; prepare hook when the last character and RET arrive together.
                    (lambda () (add-hook 'pre-command-hook capture 90 t))
                  (apply read-function args))))
    (when (eq generation (bound-and-true-p nucleo-completion--query-history-generation))
      (nucleo-completion--remember-choice result value))
    value))

(defun nucleo-completion--automatic-confirmation-p (ranked input pending)
  "Whether RANKED for INPUT is an immediate recheck of PENDING."
  (when (and ranked pending (equal input (cdr pending)))
    (pcase (car pending)
      ;; After try-completion returns t, Corfu fetches rows solely to
      ;; restore properties, even if several overloads share the name.
      ('exact t)
      ;; After expansion Corfu offers distinct overloads for selection.
      ('expansion
       (let ((rows (nucleo-completion--insertion-candidates
                    (nucleo-completion--result-candidates ranked))))
         (and rows
              (equal (car rows) (nucleo-completion--result-pattern ranked))
              (cl-loop for row in (cdr rows)
                       always (equal-including-properties (car rows) row))))))))

(defun nucleo-completion--update-region-session (session request input completion)
  "Update SESSION after REQUEST on INPUT returns COMPLETION.
An interrupted insertion cannot establish whether the input is a
selection or newly typed text.  Wait for a fresh ranking in that case."
  (let* ((interrupted (eq request 'interrupted-try))
         (ranked (and completion (not interrupted) (nucleo-completion--ranked-query input))))
    (if (eq request 'list)
        (let ((pending (nucleo-completion--region-session-pending-check session)))
          (setf (nucleo-completion--region-session-pending-check session) nil
                (nucleo-completion--region-session-corfu-choice session) nil
                (nucleo-completion--region-session-insertion session) nil
                (nucleo-completion--region-session-listing session)
                (unless (nucleo-completion--automatic-confirmation-p ranked input pending)
                  ranked)))
      ;; A literal name such as "foo$" may not match itself as a new
      ;; pattern.  A normal miss on that probe leaves the selection valid.
      (when-let* ((choice (nucleo-completion--region-session-corfu-choice session))
                  ((or interrupted (not (equal input (car choice))))))
        (setf (nucleo-completion--region-session-corfu-choice session) nil))
      (when (or interrupted (null completion))
        (setf (nucleo-completion--region-session-listing session) nil))
      (let* ((text (if (eq completion t) input (car-safe completion)))
             (expanded (and text (not (equal text input)))))
        ;; An exact match (t) may prompt an automatic lookup, but it
        ;; supplies no insertion to learn from.
        (setf (nucleo-completion--region-session-pending-check session)
              (cond ((eq completion t) (cons 'exact input))
                    ((and text (or expanded interrupted)) (cons 'expansion text)))
              (nucleo-completion--region-session-insertion session)
              (and expanded ranked (cons text ranked)))))))

(defun nucleo-completion--region-query (complete start end table &optional pred listing)
  "Observe finished selections from COMPLETE for START, END, TABLE and PRED.
LISTING is the ranking computed before an automatic popup opens."
  ;; Corfu can complete a region inside an expression read by M-:.
  (if (and (minibufferp) (not (bound-and-true-p corfu-mode)))
      (funcall complete start end table pred)
    (let* ((exit (plist-get completion-extra-properties :exit-function))
           (generation nucleo-completion--query-history-generation)
           (session (nucleo-completion--make-region-session
                     :buffer (current-buffer) :table table :listing listing))
           (finish (lambda (value status)
                     ;; Check the lifetime before accessing even the session
                     ;; fields, since unloading removes their accessors too.
                     (when (and (eq status 'finished)
                                (eq generation (bound-and-true-p
                                                nucleo-completion--query-history-generation)))
                       (let ((insertion (nucleo-completion--region-session-insertion session)))
                         (nucleo-completion--remember-choice
                          (if (and insertion (equal value (car insertion)))
                              (cdr insertion)
                            (nucleo-completion--region-session-listing session))
                          value)))
                     (when exit (funcall exit value status))))
           (props (plist-put (copy-sequence completion-extra-properties)
                             :exit-function finish))
           (completion-extra-properties (plist-put props :nucleo-session session)))
      ;; With corfu-on-exact-match set to show, the same lookup happens
      ;; later for the popup.  Its selection is explicit, even for one row.
      (prog1 (funcall complete start end table pred)
        (setf (nucleo-completion--region-session-pending-check session) nil)))))

(defun nucleo-completion--capture-region-query (request input table completion)
  "Route REQUEST for INPUT and TABLE to its session and return COMPLETION."
  (when nucleo-completion-query-history-mode
    (let ((session (plist-get completion-extra-properties :nucleo-session)))
      ;; Corfu retains the properties for later updates outside the initial
      ;; call.  Ignore unrelated rankings while its popup is still active.
      (when (and (not session) (bound-and-true-p completion-in-region-mode))
        (pcase completion-in-region--data
          (`(,beg ,end ,source ,_ ,props . ,_)
           (when (and (eq source table) (markerp end)
                      (eq (marker-buffer end) (current-buffer))
                      (<= (point-min) beg end (point-max))
                      (equal input (buffer-substring-no-properties beg end)))
             (setq session (plist-get props :nucleo-session))))))
      (when (and session
                 (eq (current-buffer) (nucleo-completion--region-session-buffer session))
                 (eq table (nucleo-completion--region-session-table session)))
        (nucleo-completion--update-region-session session request input completion))))
  completion)

;;;###autoload
(defun nucleo-completion-query-history-clear (&optional prompt)
  "Forget all learned selections without changing query history mode.
Interactively, or when PROMPT is non-nil, ask before clearing a
nonempty history and report the result."
  (interactive (list t))
  (if (null nucleo-completion-query-history)
      (when prompt (message "Nucleo query history is already empty"))
    (when (and prompt (not (yes-or-no-p "Clear all learned Nucleo selections? ")))
      (user-error "Nucleo query history unchanged"))
    (setq nucleo-completion-query-history nil)
    (when prompt (message "Cleared Nucleo query history"))))

;;;###autoload
(define-minor-mode nucleo-completion-query-history-mode
  "Promote recent choices for nonempty input.
Keep a literal match first, followed by choices for this exact input,
then for saved inputs beginning with it, then for saved inputs with
the same first character containing it as a subsequence.  Within
each group, prefer the most recent choices.
Use the active minibuffer history or major mode, category and field
prefix to separate sources.  Keep up to 200 choices in memory."
  :global t :group 'nucleo-completion
  (if nucleo-completion-query-history-mode
      (progn
        (advice-add 'completing-read :around #'nucleo-completion--read-query)
        (advice-add 'completion-in-region :around #'nucleo-completion--region-query)
        (nucleo-completion--corfu-advice t))
    (setq nucleo-completion--query-history-generation (make-symbol "query-history"))
    (nucleo-completion--corfu-advice nil)
    (advice-remove 'completing-read #'nucleo-completion--read-query)
    (advice-remove 'completion-in-region #'nucleo-completion--region-query)))

(defun nucleo-completion-query-history-unload-function ()
  "Remove learning advice before unloading query history."
  (when nucleo-completion-query-history-mode
    (nucleo-completion-query-history-mode -1))
  nil)

(provide 'nucleo-completion-query-history)
;;; nucleo-completion-query-history.el ends here
