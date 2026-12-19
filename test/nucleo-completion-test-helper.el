;;; nucleo-completion-test-helper.el --- Shared ERT setup and fixtures  -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(setq load-prefer-newer t)
(eval-and-compile
  (let ((file (or load-file-name
                  (and (boundp 'byte-compile-current-file)
                       byte-compile-current-file)
                  buffer-file-name)))
    (when file
      (add-to-list 'load-path
                   (file-name-directory
                    (directory-file-name
                     (file-name-directory file)))))))
(require 'nucleo-completion)

;; Existing tests opt into expansion explicitly.
(setq-default nucleo-completion-languages nil)

;;; Code:

;; Emacs 29 lacks the lazy highlighting API.  Supply both UI variables
;; here so lexical test bindings are visible to the completion style.
(defvar completion-lazy-hilit nil)
(defvar completion-lazy-hilit-fn nil
  "Function used by completion UIs to lazily highlight candidates.")

(defvar nucleo-completion-tests-history nil
  "History variable used by nucleo-completion tests.")

(defvar corfu-history nil
  "Mock Corfu history list used by nucleo-completion tests.")

(defvar corfu-history-mode nil
  "Mock Corfu history mode state used by nucleo-completion tests.")

(defun nucleo-completion-tests--plain (strings)
  "Return STRINGS without text properties."
  (mapcar #'substring-no-properties strings))

(defun nucleo-completion-tests--bundle (triples &optional return-all-scores)
  "Build a module-result bundle from TRIPLES.
Each element of TRIPLES has the form (CAND SCORE INDICES) and is
placed verbatim into the top-info slot.  CANDIDATES is the
candidate list (in the same order as TRIPLES).  FULL-SCORES is
populated when RETURN-ALL-SCORES is non-nil."
  (list (mapcar #'car triples)
        triples
        (when return-all-scores
          (mapcar #'cadr triples))))

(defun nucleo-completion-tests--context (table &optional pred regexp-list)
  "Return an interrupt-reuse context for TABLE, PRED, and REGEXP-LIST."
  (nucleo-completion--completion-context table pred regexp-list))

(defmacro nucleo-completion-tests--with-mock-candidates (triples &rest body)
  "Stub `nucleo-completion-scan' in BODY.
The stub returns TRIPLES wrapped as a module-result bundle."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
             ((symbol-function 'nucleo-completion-scan)
              (lambda (_needle _candidates _ignore-case _by-length
                               _alphabetically _limit
                               return-all-scores &rest _options)
                (nucleo-completion-tests--bundle ,triples
                                                 return-all-scores))))
     ,@body))

(defun nucleo-completion-tests--high-score-face-p (faces)
  "Return non-nil when FACES include the high-score face."
  (cl-some (lambda (face)
             (eq face 'nucleo-completion-high-score-face))
           (ensure-list faces)))

(defvar nucleo-completion-tests--regexp-calls 0
  "Number of calls made to `nucleo-completion-tests--nihon-regexp'.")

(defun nucleo-completion-tests--nihon-regexp (term)
  "Return a Japanese regexp for TERM when it is the romanized test term."
  (setq nucleo-completion-tests--regexp-calls
        (1+ nucleo-completion-tests--regexp-calls))
  (when (string= term "nihon")
    "日本"))

(provide 'nucleo-completion-test-helper)
;;; nucleo-completion-test-helper.el ends here
