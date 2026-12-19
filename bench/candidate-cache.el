;;; candidate-cache.el --- Time cold and repeated candidate scans -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'nucleo-completion)

(defvar completion-lazy-hilit nil)
;; Also run against revisions predating the cache.
(defvar nucleo-completion--candidate-cache nil)
(defvar nucleo-benchmark-candidate-counts '(10000 100000))
(defvar nucleo-benchmark-rounds 3)

(unless (nucleo-completion--module-ready-p)
  (error "Load the release module before running this benchmark"))

(defun nucleo-benchmark--candidate-pass (items query phase)
  "Measure QUERY against ITEMS and report PHASE with an ordered result digest."
  (garbage-collect)
  (let* ((gc gcs-done)
         (cpu-start (get-internal-run-time))
         (start (current-time))
         (hits (completion-all-completions query items nil (length query)))
         (ms (* 1000 (float-time (time-subtract nil start))))
         (cpu-ms (* 1000 (float-time
                          (time-subtract (get-internal-run-time) cpu-start))))
         (collections (- gcs-done gc)))
    ;; Discard the dotted base size before checking results, outside the timer.
    (when hits (setcdr (last hits) nil))
    (princ (format "%d,%s,%s,%s,%.4f,%d,%d,%s,%.4f\n"
                   (length items) (or (car nucleo-completion-languages) 'fuzzy)
                   phase query ms collections (length hits)
                   (secure-hash 'sha256 (mapconcat #'identity hits "\n")) cpu-ms))))

(let ((completion-styles '(nucleo))
      (completion-category-defaults nil)
      (completion-category-overrides nil)
      (completion-ignore-case nil)
      (completion-lazy-hilit nil)
      (gc-cons-threshold (* 128 1024 1024)))
  (princ "candidates,mode,phase,query,ms,gc,hits,digest,cpu_ms\n")
  (dolist (count nucleo-benchmark-candidate-counts)
    (let ((items (cl-loop for i below count
                          collect (format "%s-%06d.txt"
                                          (pcase (% i 20)
                                            ((or 0 1) "kensaku")
                                            (2 "検索結果")
                                            (3 "中国文件")
                                            (_ "project-file"))
                                          i))))
      (dolist (nucleo-completion-languages '(nil (japanese)))
        ;; Warm the matcher and dictionary separately from the large table.
        (completion-all-completions "kensaku" '("検索" "kensaku") nil 7)
        (dotimes (_ nucleo-benchmark-rounds)
          (let ((nucleo-completion--candidate-cache nil))
            (nucleo-benchmark--candidate-pass items "kensaku" 'cold)
            (nucleo-benchmark--candidate-pass items "kensaku" 'immediate)
            (dotimes (_ 3)
              (nucleo-benchmark--candidate-pass items "kensaku" 'warm))
            (dolist (query '("k" "ken" "kens" "kensaku"))
              (nucleo-benchmark--candidate-pass items query 'typing))))))))
;;; candidate-cache.el ends here
