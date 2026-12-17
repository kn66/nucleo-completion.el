;;; term-order.el --- Measure mixed-language completion by term order -*- lexical-binding: t; -*-

;; Run from the repository root with a release build.  See bench/README.org.
(setq load-prefer-newer t)
(require 'cl-lib)
(defvar nucleo-completion-module-file)
(setq nucleo-completion-module-file
      (expand-file-name
       (pcase system-type
         ('windows-nt "target/release/nucleo_completion_module.dll")
         ('darwin "target/release/libnucleo_completion_module.dylib")
         (_ "target/release/libnucleo_completion_module.so"))))
(require 'nucleo-completion)

(defvar nucleo-benchmark-iterations 7)
(defvar nucleo-benchmark-candidate-counts '(1000 10000 100000))
(defvar nucleo-benchmark-compare-pattern-groups nil
  "Compare the previous per-term filter with native pattern groups.")
(defvar completion-lazy-hilit nil)

(defun nucleo-benchmark--term-order (count)
  "Compare queries with known result sets on COUNT unique file names."
  (let (files readings reports)
    (dotimes (i count)
      (let* ((kind (% i 20))
             (file (format "%s-%06d.txt"
                           (pcase kind
                             (0 "検索-report")
                             (1 "kensaku-report")
                             (2 "検索-notes")
                             (3 "kensaku-notes")
                             (_ "project-file"))
                           i)))
        (push file files)
        (when (< kind 4) (push file readings))
        (when (< kind 2) (push file reports))))
    (setq files (nreverse files)
          readings (sort readings #'string<)
          reports (sort reports #'string<))
    (nucleo-benchmark--measure-queries
     files `(("kensaku" . ,readings)
             ("kensaku txt" . ,readings)
             ("txt kensaku" . ,readings)
             ("kensaku report txt" . ,reports)
             ("txt report kensaku" . ,reports)))))

(defun nucleo-benchmark--timing-summary (times)
  "Format the median and range of TIMES in milliseconds."
  (let* ((sorted (sort times #'<))
         (mid (/ (length sorted) 2))
         (median (if (cl-oddp (length sorted)) (nth mid sorted)
                   (/ (+ (nth (1- mid) sorted) (nth mid sorted)) 2.0))))
    (format "%7.2f [%6.2f, %6.2f]" median (car sorted) (car (last sorted)))))

(defun nucleo-benchmark--measure-queries (files cases)
  "Time completion on FILES for each (QUERY . EXPECTED-FILES) in CASES."
  (unless (and (integerp nucleo-benchmark-iterations) (> nucleo-benchmark-iterations 0))
    (error "Expected a positive number of trials"))
  (when (and nucleo-benchmark-compare-pattern-groups
             (not nucleo-completion--native-pattern-groups))
    (error "Rebuild the module with native pattern groups"))
  (princ (format "\n%d files\n" (length files)))
  (let ((modes (if nucleo-benchmark-compare-pattern-groups
                   '(nil t)
                 (list nucleo-completion--native-pattern-groups)))
        (wall (make-hash-table :test #'equal))
        (cpu (make-hash-table :test #'equal))
        (collections (make-hash-table :test #'equal)))
    ;; Warm both paths and alternate which one sees each query first.
    (dotimes (round (1+ nucleo-benchmark-iterations))
      (dolist (case (if (cl-oddp round) (reverse cases) cases))
        (let ((query (car case)) previous)
          (dolist (mode (if (cl-oddp round) (reverse modes) modes))
            (let ((nucleo-completion--native-pattern-groups mode)
                  (key (cons query mode)))
              (garbage-collect)
              (let* ((gc-before gcs-done)
                     (start (current-time))
                     (cpu-start (get-internal-run-time))
                     (rows (completion-all-completions query files nil (length query)))
                     (used (time-subtract (get-internal-run-time) cpu-start))
                     (ms (* 1000 (float-time (time-since start)))))
                (unless (zerop round)
                  (push ms (gethash key wall))
                  (push (* 1000 (float-time used)) (gethash key cpu))
                  (cl-incf (gethash key collections 0) (- gcs-done gc-before)))
                (unless (equal (sort (mapcar #'substring-no-properties rows) #'string<)
                               (cdr case))
                  (error "Wrong completion set for %S" query))
                (when (and previous (not (equal-including-properties previous rows)))
                  (error "Ranking or text properties differ for %S" query))
                (setq previous rows)))))))
    (dolist (case cases)
      (dolist (mode modes)
        (let ((key (cons (car case) mode)))
          (princ (format "%s%-20s %6d hits  wall %s  CPU %s  %d GC\n"
                         (cond ((not nucleo-benchmark-compare-pattern-groups) "")
                               (mode "native  ") (t "legacy  "))
                         (car case) (length (cdr case))
                         (nucleo-benchmark--timing-summary (gethash key wall))
                         (nucleo-benchmark--timing-summary (gethash key cpu))
                         (gethash key collections))))))))

(unless (and (nucleo-completion--module-ready-p)
             (file-equal-p nucleo-completion-module-file nucleo-completion--loaded-module-file))
  (error "Build a matching target/release module first"))

(let ((completion-styles '(nucleo))
      (completion-ignore-case nil)
      (completion-lazy-hilit nil)
      (nucleo-completion-languages '(japanese))
      (nucleo-completion-highlight-score-bands nil)
      (gc-cons-threshold (* 128 1024 1024)))
  (princ (format "Emacs %s, %s, %d trials, ms median [min, max]\n"
                 emacs-version nucleo-completion--loaded-module-file
                 nucleo-benchmark-iterations))
  (mapc #'nucleo-benchmark--term-order nucleo-benchmark-candidate-counts))

;;; term-order.el ends here
