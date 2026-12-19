;;; candidate-lists.el --- Compare list operations in completion -*- lexical-binding: t; -*-

;; Byte-compile the package first, then run with a compatible release module.
;; emacs -Q --batch -L . -f batch-byte-compile nucleo-completion.el
;; emacs -Q --batch -L . -l bench/candidate-lists.el
(require 'benchmark)
(require 'nucleo-completion)

(defun nucleo-bench--manual-copy (candidates)
  "Previous implementation of the dotted list copy, for comparison."
  (let (head tail)
    (while (consp candidates)
      (let ((cell (list (car candidates))))
        (if head
            (setcdr tail cell)
          (setq head cell))
        (setq tail cell
              candidates (cdr candidates))))
    head))

(defun nucleo-bench--hash-dedup (items)
  "Compare the package with a single pass using an explicit hash table."
  (let ((seen (make-hash-table :test #'equal))
        result)
    (dolist (item items (nreverse result))
      (unless (gethash item seen)
        (puthash item t seen)
        (push (substring-no-properties item) result)))))

(defun nucleo-bench--compare (name symbol alternative input request runs)
  "Time SYMBOL and ALTERNATIVE on INPUT and through REQUEST for RUNS calls."
  (let* ((original (symbol-function symbol))
         (expected (funcall original input))
         (replacement (byte-compile (symbol-function alternative)))
         (actual (funcall replacement input)))
    (let ((calls 0))
      (cl-letf (((symbol-function symbol)
                 (lambda (xs) (cl-incf calls) (funcall original xs))))
        (funcall request)
        (cl-assert (= calls 1))))
    (cl-assert (equal-including-properties expected actual))
    (cl-assert (not (eq (last actual) (last input))))
    (dolist (path '(helper completion))
      (let* ((call (if (eq path 'helper)
                       (lambda () (funcall symbol input))
                     request))
             (count (if (eq path 'helper) (* 4 runs) runs))
             (reference (funcall call))
             old new)
        (dotimes (round 6)
          (dolist (side (if (zerop (% round 2)) '(old new) '(new old)))
            (cl-letf (((symbol-function symbol)
                       (if (eq side 'old) original replacement)))
              (cl-assert (equal-including-properties reference (funcall call)))
              (garbage-collect)
              (let* ((timing (benchmark-call call count))
                     (us (* 1e6 (/ (car timing) count))))
                (if (eq side 'old) (push us old) (push us new))))))
        (princ (format "%s %s %d calls/round, us/call" name path count))
        (dolist (times (list old new))
          (setq times (sort times #'<))
          (princ (format "   %.3f [%.3f, %.3f]"
                         (/ (+ (nth 2 times) (nth 3 times)) 2)
                         (car times) (car (last times)))))
        (terpri)))))

(unless (byte-code-function-p (symbol-function 'nucleo-completion--plain-unique-candidates))
  (error "Byte-compile nucleo-completion.el before comparing implementations"))
(unless (nucleo-completion--module-ready-p) (error "Load a release module first"))
(let ((completion-styles '(nucleo))
      (nucleo-completion-languages nil)
      (gc-cons-threshold (* 64 1024 1024)))
  (princ (format "Emacs %s, module %s, median [min, max], package then alternative\n"
                 emacs-version (nucleo-completion-module-version)))
  (dolist (size '(2 100 10000))
    (let* ((unique (max 2 (/ (* 9 size) 10)))
           (items (cl-loop for i below size
                           for text = (format "foo-bar-%06d" (mod i unique))
                           collect (if (zerop (% i 5)) (propertize text 'face 'bold) text)))
           (dotted (append items 0))
           (table (lambda (_s _p action) (when (eq action t) dotted)))
           (request (lambda () (completion-try-completion "foo bar" table nil 7)))
           (runs (min 1000 (/ 200000 size))))
      (cl-assert (string-prefix-p "foo-bar-" (car (funcall request))))
      (princ (format "%d candidates\n" size))
      (nucleo-bench--compare 'manual-copy 'nucleo-completion--copy-without-base-size
                             #'nucleo-bench--manual-copy dotted request runs)
      (nucleo-bench--compare 'hash-dedup 'nucleo-completion--plain-unique-candidates
                             #'nucleo-bench--hash-dedup items request runs))))
