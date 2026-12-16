;;; nucleo-completion-isearch.el --- Expand readings in Isearch  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Enable language matching in ordinary incremental searches.

;;; Code:

(require 'isearch)
(require 'subr-x)

(defvar nucleo-completion-languages)

(declare-function nucleo-completion--module-ready-p "nucleo-completion")
(declare-function nucleo-completion--regexp-minimum-term-length "nucleo-completion")
(declare-function nucleo-completion--valid-regexp-p "nucleo-completion")

(declare-function nucleo-completion-isearch-regexp
                  "ext:nucleo-completion-module" (language term))

(defvar nucleo-completion--isearch-regexp-cache nil
  "Most recent language regexp, shared by Isearch and lazy highlighting.")

(defun nucleo-completion--isearch-restore-literal-searches ()
  "Restore literal search for Nucleo's current and saved Isearch queries."
  (when (eq isearch-regexp-function #'nucleo-completion--isearch-regexp)
    (setq isearch-regexp-function nil))
  ;; Isearch treats an undefined expansion function as word search.
  ;; Literal entries explicitly store nil so recall resets the search mode.
  (setq search-ring
        (mapcar (lambda (entry)
                  (if (eq (get-text-property 0 'isearch-regexp-function entry)
                          #'nucleo-completion--isearch-regexp)
                      (propertize entry 'isearch-regexp-function nil)
                    entry))
                search-ring)))

;;;###autoload
(define-minor-mode nucleo-completion-isearch-mode
  "Automatically expand readings in ordinary Isearch.
The available languages are set by `nucleo-completion-languages'."
  :global t
  :group 'nucleo-completion
  (require 'nucleo-completion)
  (if nucleo-completion-isearch-mode
      (progn
        (add-hook 'isearch-mode-hook #'nucleo-completion--isearch-enable-expansion)
        (add-hook 'isearch-mode-end-hook #'nucleo-completion--isearch-end)
        (advice-add 'isearch-search-and-update :before
                    #'nucleo-completion--isearch-retry)
        (advice-add 'isearch-update-from-string-properties :around
                    #'nucleo-completion--isearch-restore-properties))
    (remove-hook 'isearch-mode-hook #'nucleo-completion--isearch-enable-expansion)
    (remove-hook 'isearch-mode-end-hook #'nucleo-completion--isearch-end)
    (nucleo-completion--isearch-end)
    (advice-remove 'isearch-search-and-update #'nucleo-completion--isearch-retry)
    (advice-remove 'isearch-update-from-string-properties
                   #'nucleo-completion--isearch-restore-properties)
    (setq nucleo-completion--isearch-regexp-cache nil)
    (nucleo-completion--isearch-restore-literal-searches)))

(defun nucleo-completion--isearch-end ()
  "Remove Nucleo's contribution to the current search's undo state."
  (remove-function (var isearch-push-state-function)
                   #'nucleo-completion--isearch-save-state))

(defun nucleo-completion--isearch-save-state (save)
  "Preserve the undo callback from SAVE when recording a Nucleo search."
  (let ((restore (and save (funcall save))))
    (if (not (eq isearch-regexp-function #'nucleo-completion--isearch-regexp))
        restore
      ;; Isearch reinstates the saved regexp function before calling this
      ;; callback, which can run even after this library has been unloaded.
      (lambda (state)
        (when (functionp restore)
          (funcall restore state))
        (when (and (not (bound-and-true-p nucleo-completion-isearch-mode))
                   (eq isearch-regexp-function #'nucleo-completion--isearch-regexp))
          (setq isearch-regexp-function nil))))))

(defun nucleo-completion--module-supports-isearch-p ()
  "Return non-nil when the loaded module supports Isearch expansion."
  (and (nucleo-completion--module-ready-p)
       (fboundp 'nucleo-completion-isearch-regexp)))

(defun nucleo-completion--isearch-enable-expansion ()
  "Enable language expansion for a literal Isearch when available."
  (when (and (not isearch-regexp)
             (not isearch-regexp-function)
             nucleo-completion-languages
             (nucleo-completion--module-supports-isearch-p))
    (setq isearch-regexp-function #'nucleo-completion--isearch-regexp))
  (when (eq isearch-regexp-function #'nucleo-completion--isearch-regexp)
    (add-function :around (var isearch-push-state-function)
                  #'nucleo-completion--isearch-save-state)))

(defun nucleo-completion--isearch-restore-properties (restore string)
  "Call RESTORE for STRING while retaining automatic language expansion."
  (let ((expand (and isearch-mode
                     (eq isearch-regexp-function
                         #'nucleo-completion--isearch-regexp))))
    (prog1 (funcall restore string)
      ;; Literal history entries store a nil `isearch-regexp-function'.
      (when expand
        (nucleo-completion--isearch-enable-expansion)))))

(defun nucleo-completion--isearch-regexp (query &optional _lax)
  "Return an Isearch regexp for literal QUERY and its language readings."
  (let ((literal (regexp-quote query)))
    (if (and nucleo-completion-isearch-mode
             (not (string-empty-p query))
             (nucleo-completion--module-supports-isearch-p))
        (let* ((minimum (nucleo-completion--regexp-minimum-term-length))
               (key (list query (copy-sequence nucleo-completion-languages)
                          minimum case-fold-search
                          (symbol-function 'nucleo-completion-isearch-regexp))))
          (unless (equal key (car nucleo-completion--isearch-regexp-cache))
            (setq nucleo-completion--isearch-regexp-cache
                  (cons key (nucleo-completion--isearch-expand query literal minimum))))
          (cdr nucleo-completion--isearch-regexp-cache))
      literal)))

(defun nucleo-completion--isearch-expand (query literal minimum)
  "Add language alternatives for QUERY to LITERAL, subject to MINIMUM."
  (let ((regexp literal)
        (search-spaces-regexp nil))
    (dolist (language nucleo-completion-languages regexp)
      (when (or (>= (length query) minimum)
                (and (eq language 'korean) (= minimum 2)
                     (= (length query) 1) (<= ?가 (aref query 0) ?힣)))
        (when-let* ((expansion (ignore-errors
                                 (nucleo-completion-isearch-regexp language query)))
                    ((and (stringp expansion) (not (string-empty-p expansion))))
                    (combined (concat "\\(?:" regexp "\\|\\(?:" expansion "\\)\\)")))
          ;; Emacs can reject a combined regexp even when each expansion
          ;; fits the native module's size limit.
          (when (nucleo-completion--valid-regexp-p combined)
            (setq regexp combined)))))))

(put 'nucleo-completion--isearch-regexp 'isearch-message-prefix "Nucleo ")

(defun nucleo-completion--isearch-retry ()
  "Retry Isearch when extending the input may produce a new reading."
  (when (and isearch-mode
             (eq isearch-regexp-function #'nucleo-completion--isearch-regexp))
    ;; Isearch skips extensions of a failed literal query.  A new reading
    ;; can match even after failure, or before the previous match.
    (goto-char (max (point-min) (min (point-max) isearch-barrier)))
    (setq isearch-success t isearch-adjusted t)))

(defun nucleo-completion-isearch-unload-function ()
  "Restore ordinary Isearch and remove Nucleo's search prefix."
  (if nucleo-completion-isearch-mode
      (nucleo-completion-isearch-mode -1)
    (nucleo-completion--isearch-restore-literal-searches))
  (when (equal (get 'nucleo-completion--isearch-regexp 'isearch-message-prefix)
               "Nucleo ")
    (put 'nucleo-completion--isearch-regexp 'isearch-message-prefix nil))
  nil)

(provide 'nucleo-completion-isearch)
;;; nucleo-completion-isearch.el ends here
