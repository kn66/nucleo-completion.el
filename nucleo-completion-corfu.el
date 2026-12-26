;;; nucleo-completion-corfu.el --- Track Corfu selections  -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Corfu can sort candidates after completion and start automatic popups
;; without calling completion-in-region.  Query history observes both paths.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nucleo-completion-state)

(defvar corfu--index)
(defvar corfu--base)
(defvar corfu--candidates)

(declare-function nucleo-completion--ranked-query "nucleo-completion-query-history" (input))
(declare-function nucleo-completion--promote-choices "nucleo-completion-query-history"
                  (choices matches pattern))
(declare-function nucleo-completion--region-query "nucleo-completion-query-history"
                  (complete start end table &optional pred listing))

(defun nucleo-completion--corfu-compute (compute input table pred)
  "Restore preferred rows after COMPUTE sorts INPUT for TABLE and PRED.
Corfu moves prefix and exact matches forward even with identity sorting.
Keep an explicitly navigated row selected when its index changes."
  (let* ((previous nucleo-completion--saved-result)
         (state (funcall compute input table pred))
         (result (nucleo-completion--ranked-query (car input))))
    (when (and result (not (eq result previous))
               (eq table (nucleo-completion--context-table
                          (nucleo-completion--result-context result))))
      ;; Automatic completion passes this same input pair to setup.  An
      ;; equal string from a different completion style must not teach us.
      (setf (nucleo-completion--result-corfu-input result) input)
      (when-let* ((rows (alist-get 'corfu--candidates state))
                  (promoted (nucleo-completion--promote-choices
                             (nucleo-completion--context-choices
                              (nucleo-completion--result-context result))
                             rows (nucleo-completion--result-pattern result)))
                  ((not (eq promoted rows))))
        (let ((index (alist-get 'corfu--index state)))
          (when (and (natnump index) (not (eq index (alist-get 'corfu--preselect state))))
            (setf (alist-get 'corfu--index state)
                  (cl-position (nth index rows) promoted :test #'eq))))
        (setf (alist-get 'corfu--candidates state) promoted)))
    state))

(defun nucleo-completion--corfu-setup (setup start end table pred)
  "Track automatic Corfu completion which bypasses `completion-in-region'.
SETUP receives START, END, TABLE and PRED after the first ranking."
  (if (or (plist-get completion-extra-properties :nucleo-session)
          (not (plist-get completion-extra-properties :corfu--state)))
      (funcall setup start end table pred)
    (let* ((state (plist-get completion-extra-properties :corfu--state))
           (input (alist-get 'corfu--input state))
           (result (and input (nucleo-completion--ranked-query (car input)))))
      (nucleo-completion--region-query
       setup start end table pred
       (and result (eq input (nucleo-completion--result-corfu-input result)) result)))))

(defun nucleo-completion--corfu-insert (status)
  "Save the selected row and its ranking before Corfu resets its index.
RET finishes inside the insertion.  TAB passes nil as STATUS and
checks for further completions before reporting the selection."
  (when-let* (((memq status '(nil finished)))
              (session (plist-get (nth 4 completion-in-region--data) :nucleo-session))
              (listing (nucleo-completion--region-session-listing session))
              ((>= corfu--index 0))
              (row (nth corfu--index corfu--candidates)))
    (setf (nucleo-completion--region-session-corfu-choice session)
          (cons (concat corfu--base row) listing))))

(defun nucleo-completion--corfu-exit (value status _candidates)
  "Accept a finished Corfu VALUE only if it came from a selected row.
Refresh, prompt TAB and initial confirmation can all report the same
STATUS as a selection.  Corfu restores the session properties after
teardown, so the original exit callback can still run in every case."
  (when-let* (((eq status 'finished))
              (session (plist-get completion-extra-properties :nucleo-session)))
    (let ((choice (nucleo-completion--region-session-corfu-choice session)))
      ;; Only the selected ranking can teach the shared exit callback.
      (setf (nucleo-completion--region-session-corfu-choice session) nil
            (nucleo-completion--region-session-insertion session) nil
            (nucleo-completion--region-session-listing session)
            (and choice (equal value (car choice)) (cdr choice))))))

(defun nucleo-completion--corfu-advice (enable)
  "Install Corfu advice when ENABLE is non-nil, otherwise remove it."
  ;; Advice on an undefined function stays pending until Corfu loads.
  (dolist (entry '((corfu--compute :around nucleo-completion--corfu-compute)
                   (corfu--setup :around nucleo-completion--corfu-setup)
                   (corfu--insert :before nucleo-completion--corfu-insert)
                   (corfu--exit-function :before nucleo-completion--corfu-exit)))
    (pcase-let ((`(,target ,where ,advice) entry))
      (if enable
          (advice-add target where advice)
        (advice-remove target advice)))))

(provide 'nucleo-completion-corfu)
;;; nucleo-completion-corfu.el ends here
