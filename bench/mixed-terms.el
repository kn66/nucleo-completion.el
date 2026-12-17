;;; mixed-terms.el --- Time mixed language completion -*- lexical-binding: t; -*-

;; Run once per version from the repository root, alternating versions:
;; SIZE=10000 emacs -Q --batch -L /path/to/compiled/lisp -l bench/mixed-terms.el
;; Omit SIZE to run all three sizes.  Compare the ordered result hashes
;; before comparing timings: earlier versions can miss normalized hits.
;; CAFE=control or CAFE=accent selects queries without a shared extension.
(require 'cl-lib)
(defvar completion-lazy-hilit nil)
(defvar nucleo-completion-module-file)
(setq nucleo-completion-module-file
      (expand-file-name
       (pcase system-type
         ('windows-nt "target/release/nucleo_completion_module.dll")
         ('darwin "target/release/libnucleo_completion_module.dylib")
         (_ "target/release/libnucleo_completion_module.so"))))
(require 'nucleo-completion)
(unless (nucleo-completion--module-ready-p)
  (error "Build the release module first"))

(defun nucleo-bench-mixed-table (size)
  "Make SIZE filenames with both common and selective search terms."
  (cl-loop for i below size
           collect (format "%s-%06d.txt"
                           (pcase (% i 20)
                             (0 "検索結果")
                             (1 "kensaku")
                             (2 "検索café")
                             (3 "kensakucafé")
                             (4 "foo検索")
                             (5 "中国文件")
                             (_ "project-file"))
                           i)))

(defun nucleo-bench-cafe-table (size accent)
  "Make SIZE filenames with partial hits and optional ACCENT matches."
  (cl-loop for i below size
           collect (format "%s-%06d.%s"
                           (pcase (% i 20)
                             (0 "検索cafe")
                             (1 "kensakucafe")
                             (2 (if accent "検索café" "検索coffee"))
                             (3 (if accent "kensakucafé" "kensakucoffee"))
                             (4 "foo検索")
                             (5 "中国文件")
                             (6 "cafe-menu")
                             (7 "café")
                             (8 "kensaku")
                             (_ "project-file"))
                           i (aref ["md" "org" "txt"] (% i 3)))))

(princ "files\tquery\tapi\telapsed_ms\tcpu_ms\tgc\thits_or_insertion\tresult_sha256\n")
(let ((completion-styles '(nucleo))
      (fixture (getenv "CAFE"))
      (completion-lazy-hilit nil)
      (nucleo-completion-languages '(japanese))
      (gc-cons-threshold (* 128 1024 1024)))
  (dolist (size (or (and (getenv "SIZE") (list (string-to-number (getenv "SIZE"))))
                    '(1000 10000 100000)))
    (let ((table (pcase fixture
                   ('nil (nucleo-bench-mixed-table size))
                   ("control" (nucleo-bench-cafe-table size nil))
                   ("accent" (nucleo-bench-cafe-table size t))
                   (_ (error "CAFE must be control or accent")))))
      (dolist (query (if fixture '("kensaku cafe" "cafe kensaku")
                       '("kensaku txt" "txt kensaku" "kensaku cafe" "^foo kensaku")))
        (dolist (api '(completion-all-completions completion-try-completion))
          (let* ((point (length query))
                 (warm (funcall api query table nil point)))
            (garbage-collect)
            (let* ((gc gcs-done)
                   (start (current-time))
                   (cpu (get-internal-run-time))
                   (result (funcall api query table nil point))
                   (ms (* 1000 (float-time (time-since start))))
                   (cpu-ms (* 1000 (float-time (time-subtract (get-internal-run-time) cpu))))
                   (collections (- gcs-done gc))
                   (listing (eq api 'completion-all-completions))
                   (plain (if listing (mapcar #'substring-no-properties result) result)))
              (unless (equal warm result) (error "Unstable results for %s" query))
              (princ (format "%d\t%s\t%s\t%.3f\t%.3f\t%d\t%s\t%s\n"
                             size query api ms cpu-ms collections
                             (if listing (length result) (prin1-to-string result))
                             (secure-hash 'sha256 (prin1-to-string plain)))))))))))

;;; mixed-terms.el ends here
