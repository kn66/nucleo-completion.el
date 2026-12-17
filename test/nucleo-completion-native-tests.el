;;; nucleo-completion-native-tests.el --- Tests for Rust module calls  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(defun nucleo-completion-tests--numbered-a-candidates (count)
  "Return COUNT candidates that all match the pattern \"a\"."
  (cl-loop for i below count
           collect (format "a%03d" i)))

(ert-deftest nucleo-completion-unicode-string-p-test ()
  (should (nucleo-completion--unicode-string-p ""))
  (should (nucleo-completion--unicode-string-p "abc"))
  (should (nucleo-completion--unicode-string-p "ABC"))
  (let ((tofu (string #x200000)))
    (should-not (nucleo-completion--unicode-string-p tofu))
    (should-not (nucleo-completion--unicode-string-p
                 (concat "abc" tofu)))))

(ert-deftest nucleo-completion-character-boundaries-test ()
  "Ignore disambiguation markers when deciding ASCII priority only."
  (dolist (text (list (unibyte-string 255) (string #x80) (string #x10ffff)))
    (should (nucleo-completion--unicode-string-p text))
    (should-not (nucleo-completion--ascii-string-p text)))
  (let ((marked (string #x7f #x110000 #x200000)))
    (should-not (nucleo-completion--unicode-string-p marked))
    (should (nucleo-completion--ascii-string-p marked))
    (should-not (nucleo-completion--ascii-string-p (concat marked "字")))))

(ert-deftest nucleo-completion-scrub-non-unicode-string-test ()
  (let ((clean "abc")
        (tofu (string #x200001)))
    (should (eq (nucleo-completion--scrub-non-unicode-string clean) clean))
    (should (equal (nucleo-completion--scrub-non-unicode-string
                    (concat "abc" tofu))
                   "abc"))
    (should (equal (nucleo-completion--scrub-non-unicode-string
                    (concat "a" tofu "b" tofu "c"))
                   "abc"))))

(ert-deftest nucleo-completion-scrub-non-unicode-string-boundary-test ()
  (let ((clean (propertize (string ?日 #x10ffff) 'face 'bold))
        (invalid (string #x110000 #x200001)))
    (should (eq (nucleo-completion--scrub-non-unicode-string clean) clean))
    (should (equal (nucleo-completion--scrub-non-unicode-string invalid) ""))
    (should (equal-including-properties
             (nucleo-completion--scrub-non-unicode-string
              (concat invalid clean invalid))
             (string ?日 #x10ffff)))))

(ert-deftest nucleo-completion-scrub-candidates-keeps-list-when-clean-test ()
  (let* ((candidates '("foo" "bar"))
         (result (nucleo-completion--scrub-candidates candidates)))
    (should (eq (car result) candidates))
    (should-not (cdr result))))

(ert-deftest nucleo-completion-scrub-candidates-keeps-properties-when-disabled-test ()
  (let* ((candidate (propertize "foo" 'consult-location 'marker))
         (candidates (list candidate))
         (nucleo-completion-scrub-non-unicode-candidates nil)
         (nucleo-completion--force-scrub-non-unicode-candidates nil)
         (result (nucleo-completion--scrub-candidates candidates)))
    (should (eq (car result) candidates))
    (should-not (cdr result))
    (should (eq (caar result) candidate))))

(ert-deftest nucleo-completion-scrub-candidates-strips-non-unicode-test ()
  (let* ((tofu (string #x200002))
         (consult-cand (concat "abc-def" tofu))
         (nucleo-completion-scrub-non-unicode-candidates t)
         (result (nucleo-completion--scrub-candidates
                  (list "foo" consult-cand)))
         (cleaned (car result))
         (map (cdr result)))
    (should (equal cleaned '("foo" "abc-def")))
    (should map)
    (should (eq (gethash (cadr cleaned) map) consult-cand))))

(ert-deftest nucleo-completion-scrub-candidates-skips-size-scan-test ()
  (let ((tofu (string #x200002))
        (nucleo-completion-scrub-non-unicode-candidates t)
        (original-make-hash-table (symbol-function 'make-hash-table)))
    (cl-letf (((symbol-function 'make-hash-table)
               (lambda (&rest args)
                 (should-not (memq :size args))
                 (apply original-make-hash-table args))))
      (should (cdr (nucleo-completion--scrub-candidates
                    (list "foo" (concat "bar" tofu))))))))

(ert-deftest nucleo-completion-module-results-restores-original-candidates-test ()
  "Tofu-bearing candidates round-trip through the module unchanged."
  (let* ((tofu (string #x200003))
         (consult-cand (concat "abc-def" tofu))
         (nucleo-completion-scrub-non-unicode-candidates t)
         (received-input nil))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (setq received-input candidates)
                 (nucleo-completion-tests--bundle
                  (mapcar (lambda (c) (list c 100 nil)) candidates)
                  return-all-scores))))
      (let* ((bundle (nucleo-completion--module-results
                      "abc" (list "foo" consult-cand) nil 0))
             (returned (nucleo-completion--bundle-candidates bundle))
             (top-info (nucleo-completion--bundle-top-info bundle)))
        (should (equal received-input '("foo" "abc-def")))
        (should (eq (cadr returned) consult-cand))
        (should (eq (car (cadr top-info)) consult-cand))))))

(ert-deftest nucleo-completion-module-results-keeps-scores-after-scrub-test ()
  "Restored scrubbed candidates keep module score text properties."
  (let* ((tofu (string #x200009))
         (consult-cand (concat "abc-def" tofu))
         (nucleo-completion-scrub-non-unicode-candidates t))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (list (if return-all-scores
                           (list (nucleo-completion--propertize-score
                                  (car candidates) 100)
                                 (nucleo-completion--propertize-score
                                  (cadr candidates) 50))
                         candidates)
                       nil
                       (when return-all-scores '(100 50))))))
      (let* ((bundle (nucleo-completion--module-results
                      "abc" (list "foo" consult-cand) nil 0 t))
             (returned (nucleo-completion--bundle-candidates bundle)))
        (should (equal (mapcar #'substring-no-properties returned)
                       (list "foo" consult-cand)))
        (should (equal (nucleo-completion--candidate-score (car returned))
                       100))
        (should (equal (nucleo-completion--candidate-score (cadr returned))
                       50))))))

(ert-deftest nucleo-completion-module-results-skips-restore-after-interrupt-test ()
  "Interrupted scrubbed module calls skip candidate restoration work."
  (let* ((tofu (string #x20000c))
         (consult-cand (concat "abc-def" tofu))
         (nucleo-completion-scrub-non-unicode-candidates t))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil)))
              ((symbol-function 'nucleo-completion--restore-bundle-candidates)
               (lambda (&rest _)
                 (error "interrupted bundles should not be restored"))))
      (should (nucleo-completion--bundle-interrupted-p
               (nucleo-completion--module-results
                "abc" (list consult-cand) nil 0))))))

(ert-deftest nucleo-completion-module-results-restores-duplicate-scrubbed-candidates-test ()
  "Candidates with the same scrubbed text restore to distinct originals."
  (let* ((tofu-a (string #x200004))
         (tofu-b (string #x200005))
         (cand-a (concat "same" tofu-a))
         (cand-b (concat "same" tofu-b))
         (nucleo-completion-scrub-non-unicode-candidates t)
         received-input)
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (setq received-input candidates)
                 (nucleo-completion-tests--bundle
                  (mapcar (lambda (c) (list c 100 nil)) candidates)
                  return-all-scores))))
      (let* ((bundle (nucleo-completion--module-results
                      "same" (list cand-a cand-b) nil 2))
             (returned (nucleo-completion--bundle-candidates bundle))
             (top-info (nucleo-completion--bundle-top-info bundle)))
        (should (equal received-input '("same" "same")))
        (should (eq (car returned) cand-a))
        (should (eq (cadr returned) cand-b))
        (should (eq (caar top-info) cand-a))
        (should (eq (caadr top-info) cand-b))))))

(ert-deftest nucleo-completion-module-results-restores-copied-scrubbed-candidates-test ()
  "Copied scrubbed candidates still restore to their originals."
  (let* ((tofu-a (string #x200007))
         (tofu-b (string #x200008))
         (cand-a (concat "same" tofu-a))
         (cand-b (concat "same" tofu-b))
         (nucleo-completion-scrub-non-unicode-candidates t))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (let ((triples
                        (mapcar (lambda (candidate)
                                  (list (copy-sequence candidate) 100 nil))
                                candidates)))
                   (nucleo-completion-tests--bundle
                    triples return-all-scores)))))
      (let* ((bundle (nucleo-completion--module-results
                      "same" (list cand-a cand-b) nil 2))
             (returned (nucleo-completion--bundle-candidates bundle))
             (top-info (nucleo-completion--bundle-top-info bundle)))
        (should (eq (car returned) cand-a))
        (should (eq (cadr returned) cand-b))
        (should (eq (caar top-info) cand-a))
        (should (eq (caadr top-info) cand-b))))))

(ert-deftest nucleo-completion-module-results-restores-copied-scrub-collisions-test ()
  "Copied candidates restore correctly when clean and scrubbed text collide."
  (let* ((tofu (string #x20000a))
         (clean (propertize "same" 'nucleo-test-clean t))
         (scrubbed (concat "same" tofu))
         (nucleo-completion-scrub-non-unicode-candidates t))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (let ((triples
                        (cl-loop for candidate in candidates
                                 for score in '(100 100)
                                 collect
                                 (list (nucleo-completion--propertize-score
                                        (copy-sequence candidate) score)
                                       score nil))))
                   (nucleo-completion-tests--bundle
                    triples return-all-scores)))))
      (let* ((bundle (nucleo-completion--module-results
                      "same" (list clean scrubbed) nil 2 t))
             (returned (nucleo-completion--bundle-candidates bundle))
             (top-info (nucleo-completion--bundle-top-info bundle)))
        (should (equal (mapcar #'substring-no-properties returned)
                       (list clean scrubbed)))
        (should (get-text-property 0 'nucleo-test-clean (car returned)))
        (should (equal (nucleo-completion--candidate-score (car returned))
                       100))
        (should (equal (nucleo-completion--candidate-score (cadr returned))
                       100))
        (should (eq (caar top-info) clean))
        (should (eq (caadr top-info) scrubbed))))))

(ert-deftest nucleo-completion-native-module-restores-reordered-scrub-collisions-test ()
  "Native module results keep identity when scrubbed collisions reorder."
  (unless (nucleo-completion--module-supports-history-p)
    (ert-skip "History-aware Rust module is not available"))
  (let* ((tofu (string #x20000b))
         (clean (propertize "same" 'nucleo-test-clean t))
         (scrubbed (concat "same" tofu))
         (nucleo-completion-scrub-non-unicode-candidates t)
         (bundle (nucleo-completion--module-results
                  "same" (list clean scrubbed) nil 2 t '(1 0)))
         (returned (nucleo-completion--bundle-candidates bundle))
         (top-info (nucleo-completion--bundle-top-info bundle)))
    (should (equal (mapcar #'substring-no-properties returned)
                   (list scrubbed clean)))
    (should-not (get-text-property 0 'nucleo-test-clean (car returned)))
    (should (get-text-property 0 'nucleo-test-clean (cadr returned)))
    (should (equal (nucleo-completion--candidate-score (car returned))
                   (car (nucleo-completion--bundle-full-scores bundle))))
    (should (equal (mapcar #'substring-no-properties
                           (mapcar #'nucleo-completion--top-info-candidate
                                   top-info))
                   (list scrubbed clean)))))

(ert-deftest nucleo-completion-module-results-skips-non-unicode-scan-by-default-test ()
  "Ordinary module calls avoid the per-candidate non-Unicode scan by default."
  (let ((nucleo-completion-scrub-non-unicode-candidates nil))
    (cl-letf (((symbol-function 'nucleo-completion--scrub-non-unicode-string)
               (lambda (_candidates)
                 (error "Non-Unicode scrub should not run")))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (should (equal candidates '("foo" "bar")))
                 (nucleo-completion-tests--bundle
                  '(("foo" 100 nil) ("bar" 90 nil))
                  return-all-scores))))
      (should (equal (nucleo-completion--bundle-candidates
                      (nucleo-completion--module-results
                       "f" '("foo" "bar") nil 0))
                     '("foo" "bar"))))))

(ert-deftest nucleo-completion-module-results-retries-non-unicode-scrub-test ()
  "Module Unicode encoder failures enable scrub retry for that call."
  (let* ((tofu (string #x200006))
         (consult-cand (concat "\"日本太郎\" <taro@example.invalid>" tofu))
         (nucleo-completion-scrub-non-unicode-candidates nil)
         (nucleo-completion--force-scrub-non-unicode-candidates nil)
         calls received-inputs)
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (push candidates received-inputs)
                 (setq calls (1+ (or calls 0)))
                 (if (= calls 1)
                     (signal 'wrong-type-argument
                             (list 'unicode-string-p (car candidates)))
                   (nucleo-completion-tests--bundle
                    (mapcar (lambda (c) (list c 100 nil)) candidates)
                    return-all-scores)))))
      (let* ((bundle (nucleo-completion--module-results
                      "m" (list consult-cand) nil 1))
             (returned (nucleo-completion--bundle-candidates bundle)))
        (should (= calls 2))
        (should (equal (nreverse received-inputs)
                       (list (list consult-cand)
                             '("\"日本太郎\" <taro@example.invalid>"))))
        (should-not nucleo-completion--force-scrub-non-unicode-candidates)
        (should (eq (car returned) consult-cand))))))

(ert-deftest nucleo-completion-module-results-keeps-propertized-candidates-test ()
  "Propertized candidates are passed to the module unchanged."
  (let* ((consult-cand (propertize
                        "\"日本太郎\" <taro@example.invalid>"
                        'consult-location 'marker
                        'invisible t))
         (nucleo-completion-scrub-non-unicode-candidates nil)
         received-input)
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (setq received-input candidates)
                 (should (eq (car candidates) consult-cand))
                 (should (eq (get-text-property 0 'consult-location
                                                (car candidates))
                             'marker))
                 (nucleo-completion-tests--bundle
                  (mapcar (lambda (c) (list c 100 nil)) candidates)
                  return-all-scores))))
      (let* ((bundle (nucleo-completion--module-results
                      "aa" (list consult-cand) nil 1 t))
             (returned (nucleo-completion--bundle-candidates bundle))
             (top-info (nucleo-completion--bundle-top-info bundle)))
        (should received-input)
        (should (equal (substring-no-properties (car returned))
                       (substring-no-properties consult-cand)))
        (should (equal (nucleo-completion--candidate-score (car returned))
                       100))
        (should (eq (caar top-info) consult-cand))
        (should (eq (get-text-property 0 'consult-location (car returned))
                    'marker))))))

(ert-deftest nucleo-completion-cache-wrapped-entry-point-test ()
  "Lisp replacements must receive the public list even for large tables."
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (table (list "foo" "bar")))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_query items &rest _) (should (eq items table)))))
      (nucleo-completion--call-module "fo" table nil 0 nil))))

(ert-deftest nucleo-completion-cache-mutable-table-test ()
  "Revalidate even when the list, its length and its strings keep their identity."
  (skip-unless (fboundp 'nucleo-completion-prepare-candidates))
  (let* ((nucleo-completion--cache-minimum-candidates 1)
         (nucleo-completion--candidate-cache nil)
         (table (list (copy-sequence "foo") "bar")))
    (should (equal (nucleo-completion-all-completions "fo" table) '("foo")))
    (should nucleo-completion--candidate-cache)
    (aset (car table) 0 ?z)
    (should-not (nucleo-completion-all-completions "fo" table))
    (should (equal (nucleo-completion-try-completion "zo" table nil 2)
                   '("zoo" . 3)))
    (cl-rotatef (car table) (cadr table))
    (should (equal (nucleo-completion-all-completions "zo" table) '("zoo")))
    (put-text-property 0 1 'completion--unquoted "mouse" (cadr table))
    (should (equal (nucleo-completion-all-completions "mo" table) '("mouse")))
    (should-not (nucleo-completion-all-completions "zo" table))))

(ert-deftest nucleo-completion-cache-current-properties-test ()
  "Reusing text must still return the current objects for duplicate rows."
  (skip-unless (fboundp 'nucleo-completion-prepare-candidates))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil))
    (nucleo-completion--module-filter "ca" '("café" "café" "other") nil)
    (let* ((cache nucleo-completion--candidate-cache)
           (one (propertize "café" 'id 1))
           (two (propertize "café" 'id 2))
           (hits (nucleo-completion--module-filter
                  "cafe" (list one two "other") nil)))
      (should cache)
      (should (eq cache nucleo-completion--candidate-cache))
      (should (eq (car hits) one))
      (should (eq (cadr hits) two)))))

(ert-deftest nucleo-completion-cache-options-test ()
  "Recompute rankings, scores, indices and language matches on every query."
  (skip-unless (fboundp 'nucleo-completion-prepare-candidates))
  (let* ((nucleo-completion--cache-minimum-candidates 1)
         (nucleo-completion--candidate-cache nil)
         (items '("kensaku" "検索結果" "kensaku-2" "café" "" "Kensaku"))
         (entry #'nucleo-completion-candidates-with-options))
    (dolist (query '("kensaku" "ksk" "cafe"))
      (dolist (ties '(nil t))
        (let* ((options (list nil ties ties (and ties '(("kensaku-2" . 1)))
                              5 t '(("検索")) 'before t))
               (expected (apply entry query items options)))
          ;; Exercise both the first pass and a repeated scan for every option.
          (setq nucleo-completion--candidate-cache nil)
          (dotimes (_ 2)
            (should (equal-including-properties
                     (apply #'nucleo-completion--scan-native-candidates
                            entry query items options)
                     expected))
            (should nucleo-completion--candidate-cache)))))))

(ert-deftest nucleo-completion-cache-frozen-strings-test ()
  "Keep independent text and exact row boundaries without retaining properties."
  (let* ((text (copy-sequence "a\0b"))
         (values (vector "" text "検索" "" "end"))
         (original (copy-sequence values))
         (nucleo-completion--native-cache-scan nil)
         (nucleo-completion--cache-max-bytes 12)
         (calls 0))
    (put-text-property 1 2 'location (current-buffer) text)
    (cl-letf (((symbol-function 'nucleo-completion-prepare-candidates-sized)
               (lambda (strings longest)
                 (cl-incf calls)
                 (should (= longest (string-bytes "検索")))
                 (should (equal strings original))
                 'native)))
      (let* ((cache (nucleo-completion--build-candidate-cache values))
             (saved (car cache)))
        (should (eq (cdr cache) 'native))
        (should-not (eq saved values))
        (should-not (text-properties-at 1 (aref saved 1)))
        (should (eq (get-text-property 1 'location text) (current-buffer)))
        (aset text 0 ?z)
        (aset values 2 "changed")
        (should (equal saved ["" "a\0b" "検索" "" "end"]))
        (should-not (nucleo-completion--build-candidate-cache values))
        (should (= calls 1))))))

(ert-deftest nucleo-completion-cache-row-boundaries-test ()
  "Moving a character across adjacent rows invalidates equal concatenated text."
  (skip-unless (fboundp 'nucleo-completion-prepare-candidates))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil)
        (items (list "foo" "bar")))
    (should (equal (nucleo-completion--module-filter "foo" items nil) '("foo")))
    (setcar items "fo")
    (setcar (cdr items) "obar")
    (should-not (nucleo-completion--module-filter "foo" items nil))
    (should (equal (nucleo-completion--module-filter "ob" items nil) '("obar")))))

(ert-deftest nucleo-completion-cache-sized-copy-test ()
  "Buffered copies preserve boundaries, scores and positions, including empty rows."
  (skip-unless (fboundp 'nucleo-completion-prepare-candidates-sized))
  (let* ((items (list "" "a\0b" "ab\0" "検索-123.txt" "café.txt"
                      (concat (make-string 8192 ?a) "z") "" "検索-123.txt"))
         (values (vconcat items))
         (bytes (apply #'max (mapcar #'string-bytes items)))
         (cache (nucleo-completion-prepare-candidates-sized values bytes))
         (legacy (nucleo-completion-prepare-candidates values)))
    (dolist (query '("ab" "検索" "cafe" "az"))
      (let ((expected (nucleo-completion-candidates
                       query items nil t t 10 t)))
        (dolist (snapshot (list cache legacy))
          (should (equal-including-properties
                   (nucleo-completion-candidates
                    query (cons snapshot values) nil t t 10 t)
                   expected)))))))

(ert-deftest nucleo-completion-cache-old-builder-test ()
  "Older native modules can still prepare a snapshot without a byte count."
  (skip-unless (fboundp 'nucleo-completion-prepare-candidates))
  (let ((nucleo-completion--native-cache-scan nil)
        (nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil))
    (cl-letf (((symbol-function 'nucleo-completion-prepare-candidates-sized) nil))
      (should (equal (nucleo-completion--module-filter
                      "ca" '("café" "other") nil) '("café")))
      (should nucleo-completion--candidate-cache))))

(ert-deftest nucleo-completion-cache-first-scan-test ()
  "Score the first query without a separate preparation or a cached hit list."
  (skip-unless nucleo-completion--native-cache-scan)
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil)
        (items (list (propertize "foo" 'id 1) (propertize "bar" 'id 2))))
    (cl-letf (((symbol-function 'nucleo-completion-prepare-candidates-sized)
               (lambda (&rest _) (ert-fail "Unexpected separate build")))
              ((symbol-function 'nucleo-completion-prepare-candidates)
               (lambda (&rest _) (ert-fail "Unexpected legacy build"))))
      (should-not (nucleo-completion--module-filter "xyz" items nil))
      (let ((cache nucleo-completion--candidate-cache))
        (should (eq (type-of (cdr cache)) 'user-ptr))
        (should (eq (car (nucleo-completion--module-filter "ba" items nil))
                    (cadr items)))
        (should (eq cache nucleo-completion--candidate-cache))
        (setcar items (propertize "baz" 'id 3))
        (should (eq (car (nucleo-completion--module-filter "baz" items nil))
                    (car items)))
        (should-not (eq cache nucleo-completion--candidate-cache))))))

(ert-deftest nucleo-completion-cache-interrupted-bundle-test ()
  "Cancellation after all rows were scored must preserve the previous cache."
  (skip-unless nucleo-completion--native-cache-scan)
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil)
        (calls 0))
    (nucleo-completion--module-filter "old" '("old") nil)
    (let ((old nucleo-completion--candidate-cache))
      ;; With fewer than 256 candidates the second poll is after the scan.
      (cl-letf (((symbol-function 'input-pending-p)
                 (lambda (&optional _) (= 2 (cl-incf calls)))))
        (should (nucleo-completion--bundle-interrupted-p
                 (nucleo-completion--call-module "new" '("new") nil 0 nil))))
      (should (eq old nucleo-completion--candidate-cache)))))

(ert-deftest nucleo-completion-cache-unsupported-groups-test ()
  "A declined native regexp must leave no half-built snapshot."
  (skip-unless nucleo-completion--native-cache-scan)
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil))
    (should (eq (nucleo-completion--call-module
                 "foo" '("foo") nil 0 nil nil '(("\\(")))
                'nucleo-completion-unsupported-regexp))
    (should-not nucleo-completion--candidate-cache)
    (should (equal (nucleo-completion--module-filter "fo" '("foo") nil) '("foo")))
    (should nucleo-completion--candidate-cache)))

(ert-deftest nucleo-completion-cache-interrupted-build-test ()
  "A cancelled build leaves the previous complete snapshot intact."
  (skip-unless (fboundp 'nucleo-completion-prepare-candidates))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil)
        (items (make-list 600 "other"))
        (calls 0))
    (nucleo-completion--module-filter "old" '("old") nil)
    (let ((old nucleo-completion--candidate-cache))
      (cl-letf (((symbol-function 'input-pending-p)
                 (lambda (&optional _) (> (cl-incf calls) 1))))
        (should (eq (catch 'nucleo-completion-interrupted
                      (nucleo-completion--module-filter "ot" items nil))
                    nucleo-completion--interrupted-sentinel)))
      (should (eq old nucleo-completion--candidate-cache))
      (should (= 600 (length (nucleo-completion--module-filter "ot" items nil)))))))

(ert-deftest nucleo-completion-cache-size-limits-test ()
  (skip-unless (fboundp 'nucleo-completion-prepare-candidates))
  (let ((nucleo-completion--cache-minimum-candidates 2)
        (nucleo-completion--cache-max-candidates 3)
        (nucleo-completion--cache-max-bytes 4)
        (nucleo-completion--candidate-cache nil))
    (dolist (items '(("a") ("a" "b" "c" "d") ("検索" "a")))
      (should (eq items (nucleo-completion--native-candidates items 'nucleo-completion-candidates)))
      (should-not nucleo-completion--candidate-cache))
    (should (equal (nucleo-completion--module-filter "a" '("a" "b") nil) '("a")))
    (should nucleo-completion--candidate-cache)))

(ert-deftest nucleo-completion-cache-minibuffer-cleanup-test ()
  (skip-unless (fboundp 'nucleo-completion-prepare-candidates))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil))
    (nucleo-completion--module-filter "outer" '("outer") nil)
    (let ((outer nucleo-completion--candidate-cache))
      (with-temp-buffer
        (cl-letf (((symbol-function 'minibufferp) (lambda (&optional _) t)))
          (let ((minibuffer-exit-hook nil))
            (nucleo-completion--module-filter "inner" '("inner") nil)
            (should (local-variable-p 'nucleo-completion--candidate-cache))
            (should-not (eq outer nucleo-completion--candidate-cache))
            (run-hooks 'minibuffer-exit-hook)
            (should-not nucleo-completion--candidate-cache))))
      (should (eq outer nucleo-completion--candidate-cache)))))

(ert-deftest nucleo-completion-native-module-smoke-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module is not available"))
  (let ((completion-ignore-case nil))
    (should (equal (nucleo-completion--module-filter
                    "fb" '("foobar" "fxxx" "foo-baz" "" "fb") nil)
                   '("fb" "foo-baz" "foobar")))))

(ert-deftest nucleo-completion-native-module-interrupts-candidate-list-build-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module is not available"))
  (let ((calls 0)
        (candidates (nucleo-completion-tests--numbered-a-candidates 600)))
    (cl-letf (((symbol-function 'input-pending-p)
               (lambda (&optional _check-timers)
                 (setq calls (1+ calls))
                 (>= calls 6))))
      (let ((bundle (nucleo-completion-candidates
                     "a" candidates nil nil nil 0 nil)))
        (should (nucleo-completion--bundle-interrupted-p bundle))
        (should (= calls 6))))))

(ert-deftest nucleo-completion-native-module-interrupts-top-info-build-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module is not available"))
  (let ((calls 0)
        (candidates (nucleo-completion-tests--numbered-a-candidates 300)))
    (cl-letf (((symbol-function 'input-pending-p)
               (lambda (&optional _check-timers)
                 (setq calls (1+ calls))
                 (>= calls 7))))
      (let ((bundle (nucleo-completion-candidates
                     "a" candidates nil nil nil 300 nil)))
        (should (nucleo-completion--bundle-interrupted-p bundle))
        (should (= calls 7))))))

(ert-deftest nucleo-completion-native-module-interrupts-full-score-build-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module is not available"))
  (let ((calls 0)
        (candidates (nucleo-completion-tests--numbered-a-candidates 300)))
    (cl-letf (((symbol-function 'input-pending-p)
               (lambda (&optional _check-timers)
                 (setq calls (1+ calls))
                 (>= calls 8))))
      (let ((bundle (nucleo-completion-candidates
                     "a" candidates nil nil nil 0 t)))
        (should (nucleo-completion--bundle-interrupted-p bundle))
        (should (= calls 8))))))

(ert-deftest nucleo-completion-native-module-score-property-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module is not available"))
  (let* ((bundle (nucleo-completion--module-results
                  "fb" '("foobar" "foo-baz" "fb") nil 0 t))
         (candidate (car (nucleo-completion--bundle-candidates bundle)))
         (score (car (nucleo-completion--bundle-full-scores bundle))))
    (should (integerp score))
    (should (equal (nucleo-completion--candidate-score candidate) score))
    (should (equal (nucleo-completion--candidate-score
                    (copy-sequence candidate))
                   score))))

(ert-deftest nucleo-completion-module-completion-results-ensures-scores-once-test ()
  (let ((completion-ignore-case nil)
        (calls 0)
        (original-ensure
         (symbol-function 'nucleo-completion--ensure-score-properties)))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (list '("foo" "fob")
                       nil
                       (when return-all-scores '(100 50)))))
              ((symbol-function 'nucleo-completion--ensure-score-properties)
               (lambda (bundle)
                 (setq calls (1+ calls))
                 (funcall original-ensure bundle))))
      (pcase-let ((`(,all ,_bundle ,_top-info ,_full-scores)
                   (nucleo-completion--legacy-module-completion-results
                    "" "fo" '("foo" "fob") nil 0 t)))
        (should (equal (nucleo-completion-tests--plain all)
                       '("foo" "fob")))
        (should (= calls 1))))))

(ert-deftest nucleo-completion-native-module-version-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module is not available"))
  (should (equal (nucleo-completion-module-version)
                 nucleo-completion-required-module-version)))

(ert-deftest nucleo-completion-native-module-history-sort-test ()
  (unless (nucleo-completion--module-supports-history-p)
    (ert-skip "Rust module with history sorting is not available"))
  (let ((bundle (nucleo-completion--module-results
                 "a" '("ab" "aa" "ba") nil 0 nil '(1 0 nil))))
    (should (equal (nucleo-completion--bundle-candidates bundle)
                   '("aa" "ab" "ba")))))

(ert-deftest nucleo-completion-native-module-short-history-ranks-test ()
  (unless (nucleo-completion--module-supports-history-p)
    (ert-skip "Rust module with history sorting is not available"))
  (let ((bundle (nucleo-completion-candidates-with-history
                 "a" '("aa" "ab" "ac") nil nil nil '(1 0) 0 t)))
    (should (equal (nucleo-completion--bundle-candidates bundle)
                   '("ab" "aa" "ac")))))

(ert-deftest nucleo-completion-module-path-sanitizes-highlight-limit-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-max-highlighted-completions -10))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically limit
                                &optional return-all-scores)
                 (should (= limit 0))
                 (nucleo-completion-tests--bundle '(("fb" 100 nil))
                                                  return-all-scores))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "fb" '("fb" "foo-baz")))
                     '("fb"))))))

(ert-deftest nucleo-completion-long-candidates-use-module-scoring-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-max-highlighted-completions 10)
        (long-match "foo-baz")
        (long-miss "foo-xxx"))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                &optional return-all-scores)
                 (should (equal candidates (list long-match "fb" long-miss)))
                 (nucleo-completion-tests--bundle `(("fb" 100 (0 1))
                                                    (,long-match 10 (0 4)))
                                                  return-all-scores))))
      (let ((all (nucleo-completion-all-completions
                  "fb" (list long-match "fb" long-miss))))
        (should (equal (nucleo-completion-tests--plain all)
                       '("fb" "foo-baz")))
        (should
         (memq 'nucleo-completion-low-score-face
               (ensure-list (get-text-property 0 'face (cadr all)))))))))

(ert-deftest nucleo-completion-native-normalization-tables-test ()
  "Match Vietnamese and superscript letters without changing the completion."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-ignore-case nil)
        (nucleo-completion-languages nil)
        (table '("tiến" "xⁱ" "xA")))
    (dolist (example '(("tien" "tiến") ("xi" "xⁱ")))
      (pcase-let ((`(,query ,match) example))
        (should (equal (completion-all-completions query table nil (length query))
                       (list match)))
        (should (equal (completion-try-completion query table nil (length query))
                       (cons match (length match))))))
    ;; The old table normalized ⁱ to A, making this exact match ambiguous.
    (should (equal (completion-all-completions "xA" table nil 2) '("xA")))
    (should (eq (completion-try-completion "xA" table nil 2) t))))

(ert-deftest nucleo-completion-native-normalization-missing-letters-test ()
  "ASCII queries find the original accented and subscripted candidates."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-ignore-case nil)
        (nucleo-completion-languages nil)
        (table '("trẻ" "Mỹ" "xₙ" "Čaj" "x₊")))
    (dolist (example '(("tre" "trẻ") ("My" "Mỹ") ("xn" "xₙ") ("Caj" "Čaj")))
      (pcase-let ((`(,query ,match) example))
        (should (equal (completion-all-completions query table nil (length query))
                       (list match)))
        (should (equal (completion-try-completion query table nil (length query))
                       (cons match (length match))))))
    (should-not (completion-all-completions "caj" table nil 3))
    (let ((completion-ignore-case t))
      (should (equal (completion-all-completions "caj" table nil 3) '("Čaj"))))))

(ert-deftest nucleo-completion-native-unicode-exclusion-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (completion-flex-nospace nil))
    (dolist (nucleo-completion-languages '(nil (japanese)))
      (dolist (completion-ignore-case '(nil t))
        (dolist (query '("!bar" "foo !bar"))
          (let ((table '("foo検索bar" "foobar" "foo検索baz")))
            (should (equal (completion-all-completions
                            query table nil (length query))
                           '("foo検索baz")))
            (should (equal (completion-try-completion
                            query table nil (length query))
                           '("foo検索baz" . 8)))))))))

(ert-deftest nucleo-completion-native-anchors-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((completion-styles '(nucleo))
        (table '("foobar" "barfoo" "xfoox")))
    (dolist (completion-ignore-case '(nil t))
      (dolist (example '(("^foo" "foobar") ("foo$" "barfoo")))
        (pcase-let ((`(,query ,match) example))
          (should (equal (completion-all-completions query table nil 4)
                         (list match)))
          (should (equal (completion-try-completion query table nil 4)
                         (cons match 6))))))
    (let ((completion-ignore-case nil))
      (should-not (completion-all-completions "^Foo" table nil 4))
      (should-not (completion-all-completions "Foo$" table nil 4)))))

(ert-deftest nucleo-completion-native-regexp-groups-integration-test ()
  "Native extras, including an empty list, bypass the Lisp scan."
  (dolist (extras '(nil ("日本語")))
    (let ((nucleo-completion--native-regexp-minimum-candidates 1)
          (nucleo-completion-languages '(japanese))
          (nucleo-completion-regexp-functions nil)
          (completion-ignore-case nil)
          (nucleo-completion-regexp-only-match-priority 'before))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
                ((symbol-function 'nucleo-completion--history-ranking) (lambda (&rest _) nil))
                ((symbol-function 'nucleo-completion--regexp-only-regexp-groups)
                 (lambda (_) '(("日本語"))))
                ((symbol-function 'nucleo-completion--regexp-only-candidates)
                 (lambda (&rest _) (error "Unexpected Lisp scan")))
                ((symbol-function 'nucleo-completion-candidates-with-regexp-groups)
                 (lambda (_needle _all _case _length _alpha _history _limit scores groups)
                   (should (equal groups '(("日本語"))))
                   (list '("nihon") '(("nihon" 10 (0))) (and scores '(10)) extras))))
        (let* ((result (nucleo-completion--legacy-module-completion-results
                        "" "nihon" '("nihon" "日本語") t 1 t))
               (bundle (nth 1 result)))
          (should (equal (nucleo-completion-tests--plain (car bundle))
                         (append extras '("nihon"))))
          (should (equal (nth 2 bundle) (if extras '(10 10) '(10)))))))))

(ert-deftest nucleo-completion-native-regexp-groups-unsupported-falls-back-test ()
  (let ((nucleo-completion--native-regexp-minimum-candidates 1)
        (nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (completion-ignore-case nil)
        (calls nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion--history-ranking) (lambda (&rest _) nil))
              ((symbol-function 'nucleo-completion--regexp-only-regexp-groups) (lambda (_) '(("x"))))
              ((symbol-function 'nucleo-completion-candidates-with-regexp-groups)
               (lambda (&rest _) (push 'native calls) 'nucleo-completion-unsupported-regexp))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _) (push 'legacy calls) (list nil nil nil)))
              ((symbol-function 'nucleo-completion--regexp-only-candidates)
               (lambda (&rest _) (push 'scan calls) '("x"))))
      (should (equal (car (nucleo-completion--legacy-module-completion-results
                           "" "x" '("x") t 0 nil)) '("x")))
      (should (equal calls '(scan legacy native))))))

(ert-deftest nucleo-completion-native-regexp-groups-guards-test ()
  (dolist (settings '((nil nil nil) ((japanese) (identity) nil) ((japanese) nil t)))
    (let ((nucleo-completion--native-regexp-minimum-candidates 1)
          (nucleo-completion-languages (nth 0 settings))
          (nucleo-completion-regexp-functions (nth 1 settings))
          (completion-ignore-case (nth 2 settings)))
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
                ((symbol-function 'nucleo-completion--history-ranking) (lambda (&rest _) nil))
                ((symbol-function 'nucleo-completion-candidates-with-regexp-groups)
                 (lambda (&rest _) (error "Unexpected native regexp call")))
                ((symbol-function 'nucleo-completion-candidates) (lambda (&rest _) (list nil nil nil)))
                ((symbol-function 'nucleo-completion--regexp-only-candidates) (lambda (&rest _) nil)))
        (nucleo-completion--legacy-module-completion-results "" "x" '("x") t 0 nil)))))

(ert-deftest nucleo-completion-native-regexp-groups-restores-extra-test ()
  (let* ((tofu (string #x3fff80))
         (first (propertize (concat "日本" tofu) 'source 1))
         (second (propertize (concat "日本" tofu tofu) 'source 2))
         (nucleo-completion-scrub-non-unicode-candidates t))
    (pcase-let* ((`(,cleaned . ,map)
                  (nucleo-completion--scrub-candidates (list first second) t))
                 (bundle (list nil nil nil (mapcar #'copy-sequence cleaned))))
      (nucleo-completion--restore-bundle-candidates bundle map)
      (should (eq (nth 0 (nth 3 bundle)) first))
      (should (eq (nth 1 (nth 3 bundle)) second)))))

(ert-deftest nucleo-completion-native-regexp-groups-scrub-falls-back-test ()
  (let* ((candidate (concat "日" (string #x3fff80) "本"))
         (nucleo-completion--native-regexp-minimum-candidates 1)
         (nucleo-completion-languages '(japanese))
         (nucleo-completion-regexp-functions nil)
         (nucleo-completion-scrub-non-unicode-candidates t)
         (completion-ignore-case nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion--history-ranking) (lambda (&rest _) nil))
              ((symbol-function 'nucleo-completion--regexp-only-regexp-groups)
               (lambda (_needle &optional _matcher) '(("日本"))))
              ((symbol-function 'nucleo-completion-candidates-with-regexp-groups)
               (lambda (&rest _) (error "Scrubbed regexp scan is unsafe")))
              ((symbol-function 'nucleo-completion-candidates) (lambda (&rest _) (list nil nil nil))))
      (should-not (car (nucleo-completion--legacy-module-completion-results
                        "" "nihon" (list candidate) t 0 nil))))))

(ert-deftest nucleo-completion-native-regexp-groups-interrupted-test ()
  (let ((nucleo-completion--native-regexp-minimum-candidates 1)
        (nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (completion-ignore-case nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion--history-ranking) (lambda (&rest _) nil))
              ((symbol-function 'nucleo-completion--regexp-only-regexp-groups) (lambda (_) '(("x"))))
              ((symbol-function 'nucleo-completion-candidates-with-regexp-groups)
               (lambda (&rest _) (list nucleo-completion--interrupted-sentinel nil nil nil))))
      (should (eq (catch 'nucleo-completion-interrupted
                    (nucleo-completion--legacy-module-completion-results "" "x" '("x") t 0 nil))
                  nucleo-completion--interrupted-sentinel)))))

(ert-deftest nucleo-completion-native-regexp-groups-match-legacy-test ()
  "Built-in expansion produces the same bundles as the Lisp scan."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-candidates-with-regexp-groups)
                    (fboundp 'nucleo-completion-migemo-regexp)
                    (fboundp 'nucleo-completion-pinyin-regexp)
                    (fboundp 'nucleo-completion-hangul-regexp)))
  (let ((nucleo-completion-regexp-functions nil)
        (completion-ignore-case nil))
    (dolist (case '(((japanese) "nihon txt" ("日本.txt" "nihon.txt" "日本.org" "日本\ntxt"))
                    ((chinese) "zhongg" ("中国" "zhongg" "中\n国" "中國"))
                    ((korean) "ㄱㅅ" ("감사" "가수" "나무" "ㄱㅅ"))))
      (let ((nucleo-completion--native-regexp-minimum-candidates 1)
            (nucleo-completion-languages (nth 0 case))
            (needle (nth 1 case))
            (all (nth 2 case)))
        (dolist (priority '(before after non-ascii))
          (dolist (scores '(nil t))
            (let* ((nucleo-completion-regexp-only-match-priority priority)
                   (legacy (cl-letf (((symbol-function 'nucleo-completion-candidates-with-regexp-groups)
                                      (lambda (&rest _) 'nucleo-completion-unsupported-regexp)))
                             (nucleo-completion--legacy-module-completion-results "" needle all t 5 scores)))
                   (native (nucleo-completion--legacy-module-completion-results "" needle all t 5 scores)))
              (should (equal-including-properties legacy native)))))))))

(ert-deftest nucleo-completion-native-regexp-groups-small-list-test ()
  "Small lists avoid the cost of compiling native regexps."
  (let ((nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (nucleo-completion--native-regexp-minimum-candidates 3)
        (completion-ignore-case nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion--history-ranking) (lambda (&rest _) nil))
              ((symbol-function 'nucleo-completion-candidates-with-regexp-groups)
               (lambda (&rest _) (error "Unexpected native regexp compilation")))
              ((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _) (list '("x") nil nil)))
              ((symbol-function 'nucleo-completion--regexp-only-candidates)
               (lambda (&rest _) '("日本"))))
      (should (equal (car (nucleo-completion--legacy-module-completion-results
                           "" "x" '("x" "日本") t 0 nil))
                     '("日本" "x"))))))

(ert-deftest nucleo-completion-native-fuzzy-duplicate-order-test ()
  "Both tie settings preserve distinct strings across a long run of misses."
  (skip-unless (fboundp 'nucleo-completion-candidates))
  (let* ((first (propertize "kensaku cafe" 'source 1))
         (second (propertize "kensaku cafe" 'source 2))
         (candidates (append (list first) (make-list 300 "other") (list second))))
    (dolist (query '("kensaku cafe" "cafe kensaku"))
      (dolist (ties '(nil t))
        (let ((matches (car (nucleo-completion-candidates
                             query candidates nil ties ties 0 nil))))
          (should (= (length matches) 2))
          (should (eq first (car matches)))
          (should (eq second (cadr matches))))))))

(ert-deftest nucleo-completion-native-regexp-groups-history-and-identity-test ()
  (skip-unless (fboundp 'nucleo-completion-candidates-with-regexp-groups))
  (let* ((first (propertize "日本" 'source 1))
         (second (propertize "日本" 'source 2))
         (candidates (list "a_b" first "a-b" second))
         (ranks '(1 nil 0 nil))
         (legacy (nucleo-completion-candidates-with-history
                  "ab" candidates nil t t ranks 2 t))
         (native (nucleo-completion-candidates-with-regexp-groups
                  "ab" candidates nil t t ranks 2 t '(("日本")))))
    (should (equal-including-properties legacy (cl-subseq native 0 3)))
    (should (eq first (car (nth 3 native))))
    (should (eq second (cadr (nth 3 native))))))

(ert-deftest nucleo-completion-native-regexp-groups-extra-build-interruption-test ()
  (skip-unless (fboundp 'nucleo-completion-candidates-with-regexp-groups))
  (let ((calls 0)
        (candidates (make-list 600 "日本")))
    (cl-letf (((symbol-function 'input-pending-p)
               (lambda (&optional _check-timers)
                 (setq calls (1+ calls))
                 (>= calls 10))))
      (should (nucleo-completion--bundle-interrupted-p
               (nucleo-completion-candidates-with-regexp-groups
                "no-match" candidates nil nil nil nil 0 nil '(("日本")))))
      (should (= calls 10)))))


(defun nucleo-completion-tests--equal-with-properties (left right)
  "Compare nested LEFT and RIGHT, including string text properties."
  (cond ((and (stringp left) (stringp right))
         (equal-including-properties left right))
        ((and (consp left) (consp right))
         (and (nucleo-completion-tests--equal-with-properties (car left) (car right))
              (nucleo-completion-tests--equal-with-properties (cdr left) (cdr right))))
        (t (equal left right))))

(ert-deftest nucleo-completion-native-options-match-legacy-test ()
  "Optimized history and regexp results retain the legacy bundle semantics."
  (skip-unless (and (fboundp 'nucleo-completion-candidates-with-options)
                    (fboundp 'nucleo-completion-migemo-regexp)))
  (let* ((first (propertize "日本" 'source 1))
         (second (propertize "日本" 'source 2))
         (all (list "nihon" first "nihon.txt" second "other"))
         (nucleo-completion--native-regexp-minimum-candidates 1)
         (nucleo-completion-languages '(japanese))
         (nucleo-completion-regexp-functions nil)
         (nucleo-completion-sort-ties-by-history t)
         (minibuffer-history-variable 'nucleo-completion-tests-history)
         (nucleo-completion-tests-history '("/tmp/nihon.txt" "/tmp/nihon"))
         (completion-ignore-case nil))
    (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t)))
      (dolist (priority '(before after non-ascii))
        (dolist (bands '(nil t))
          (dolist (scores '(nil t))
            (dolist (limit '(0 1 5))
              (let* ((nucleo-completion-regexp-only-match-priority priority)
                     (nucleo-completion-highlight-score-bands bands)
                     (legacy (nucleo-completion--legacy-module-completion-results
                              "/tmp/" "nihon" all t limit scores))
                     (native (nucleo-completion--module-completion-results
                              "/tmp/" "nihon" all t limit scores)))
                (should (nucleo-completion-tests--equal-with-properties legacy native))
                (unless bands
                  (should (memq first (car native)))
                  (should (memq second (car native))))))))))))

(ert-deftest nucleo-completion-native-options-no-fuzzy-matches-test ()
  (skip-unless (and (fboundp 'nucleo-completion-candidates-with-options)
                    (fboundp 'nucleo-completion-migemo-regexp)))
  (let ((nucleo-completion--native-regexp-minimum-candidates 1)
        (nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (completion-ignore-case nil))
    (dolist (all (list (list (propertize "日本" 'source 1) "日本語")
                       '("unrelated" "other")))
      (dolist (priority '(before after non-ascii))
        (dolist (bands '(nil t))
          (dolist (scores '(nil t))
            (dolist (limit '(0 2))
              (let ((nucleo-completion-regexp-only-match-priority priority)
                    (nucleo-completion-highlight-score-bands bands))
                (should
                 (nucleo-completion-tests--equal-with-properties
                  (nucleo-completion--legacy-module-completion-results
                   "" "nihon" all t limit scores)
                  (nucleo-completion--module-completion-results
                   "" "nihon" all t limit scores)))))))))))

(ert-deftest nucleo-completion-native-options-corfu-history-test ()
  (skip-unless (fboundp 'nucleo-completion-candidates-with-options))
  (let ((nucleo-completion-sort-ties-by-history t)
        (corfu-history-mode t)
        (corfu-history '("a-b" "a_b"))
        (all '("a_b" "a-b" "ab" "AB")))
    (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) nil)))
      (dolist (completion-ignore-case '(nil t))
        (dolist (by-length '(nil t))
          (dolist (alphabetically '(nil t))
            (let ((nucleo-completion-sort-ties-by-length by-length)
                  (nucleo-completion-sort-ties-alphabetically alphabetically))
              (should (nucleo-completion-tests--equal-with-properties
                       (nucleo-completion--legacy-module-completion-results
                        "" "ab" all nil 2 t)
                       (nucleo-completion--module-completion-results
                        "" "ab" all nil 2 t))))))))))

(ert-deftest nucleo-completion-native-options-avoids-lisp-ranking-and-merge-test ()
  (skip-unless (fboundp 'nucleo-completion-candidates-with-options))
  (let ((nucleo-completion-sort-ties-by-history t)
        (corfu-history-mode t)
        (corfu-history '("ab"))
        (nucleo-completion--native-regexp-minimum-candidates 1)
        (nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (completion-ignore-case nil))
    (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) nil))
              ((symbol-function 'nucleo-completion--regexp-only-regexp-groups)
               (lambda (_) '(("日本"))))
              ((symbol-function 'nucleo-completion--history-ranking)
               (lambda (&rest _) (error "Unexpected candidate history scan")))
              ((symbol-function 'nucleo-completion--merge-regexp-only-matches)
               (lambda (&rest _) (error "Unexpected Lisp merge"))))
      (should (equal (car (nucleo-completion--module-completion-results
                           "" "ab" '("ab" "日本") t 1 nil))
                     '("日本" "ab"))))))

(ert-deftest nucleo-completion-native-options-scrubbing-falls-back-test ()
  (let ((nucleo-completion-scrub-non-unicode-candidates t)
        (nucleo-completion-sort-ties-by-history t))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion-candidates-with-options)
               (lambda (&rest _) (error "Explicit scrubbing must use legacy path"))))
      (should (eq (nucleo-completion--native-completion-results
                   "" "a" '("a" "ab") nil 0 nil)
                  'nucleo-completion-unsupported-regexp)))))

(ert-deftest nucleo-completion-native-options-non-unicode-history-falls-back-test ()
  (let ((rank-table (make-hash-table :test #'equal)))
    (puthash (string #x3fff80) 0 rank-table)
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion--history-rank-table)
               (lambda (_) rank-table))
              ((symbol-function 'nucleo-completion-candidates-with-options)
               (lambda (&rest _) (error "Non-Unicode history must use legacy path"))))
      (should (eq (nucleo-completion--native-completion-results
                   "" "a" '("a" "ab") nil 0 nil)
                  'nucleo-completion-unsupported-regexp)))))

(ert-deftest nucleo-completion-native-options-interrupted-test ()
  (let ((rank-table (make-hash-table :test #'equal)))
    (puthash "ab" 0 rank-table)
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion--history-rank-table)
               (lambda (_) rank-table))
              ((symbol-function 'nucleo-completion-candidates-with-options)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil))))
      (should (eq (catch 'nucleo-completion-interrupted
                    (nucleo-completion--module-completion-results
                     "" "a" '("a" "ab") nil 0 nil))
                  nucleo-completion--interrupted-sentinel)))))

(ert-deftest nucleo-completion-native-options-unicode-error-falls-back-test ()
  (let ((rank-table (make-hash-table :test #'equal))
        (candidate (concat "a" (string #x3fff80))))
    (puthash "a" 0 rank-table)
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion--history-rank-table)
               (lambda (_) rank-table))
              ((symbol-function 'nucleo-completion-candidates-with-options)
               (lambda (&rest _) (signal 'wrong-type-argument
                                         (list 'unicode-string-p candidate))))
              ((symbol-function 'nucleo-completion--legacy-module-completion-results)
               (lambda (&rest _) 'legacy-result)))
      (should (eq (nucleo-completion--module-completion-results
                   "" "a" (list candidate "ab") nil 0 nil)
                  'legacy-result)))))

(ert-deftest nucleo-completion-native-options-unsupported-regexp-retries-test ()
  (let ((nucleo-completion--native-regexp-minimum-candidates 1)
        (nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (completion-ignore-case nil)
        (calls nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion--history-rank-table) (lambda (_) nil))
              ((symbol-function 'nucleo-completion--regexp-only-regexp-groups)
               (lambda (_) '(("日本"))))
              ((symbol-function 'nucleo-completion-candidates-with-options)
               (lambda (&rest args)
                 (push (nth 8 args) calls)
                 (if (nth 8 args) 'nucleo-completion-unsupported-regexp
                   (list '("ab") nil nil))))
              ((symbol-function 'nucleo-completion--regexp-only-candidates)
               (lambda (&rest _) '("日本")))
              ((symbol-function 'nucleo-completion--legacy-module-completion-results)
               (lambda (&rest _) (error "Should retry the new fuzzy API"))))
      (should (equal (car (nucleo-completion--module-completion-results
                           "" "ab" '("ab" "日本") t 0 nil))
                     '("日本" "ab")))
      (should (equal (nreverse calls) '((("日本")) nil))))))

(ert-deftest nucleo-completion-native-options-history-decode-interruption-test ()
  (skip-unless (fboundp 'nucleo-completion-candidates-with-options))
  (let ((calls 0)
        (history (cl-loop for i below 300 collect (cons (format "h%d" i) i))))
    (cl-letf (((symbol-function 'input-pending-p)
               (lambda (&optional _) (>= (cl-incf calls) 2))))
      ;; The first check is at entry; the second is while decoding history.
      (should (equal (nucleo-completion-candidates-with-options
                      "a" '("a") nil nil nil history 0 nil nil 'before nil)
                     (list nucleo-completion--interrupted-sentinel nil nil)))
      (should (= calls 2)))))

(ert-deftest nucleo-completion-native-options-extra-assembly-interruption-test ()
  (skip-unless (fboundp 'nucleo-completion-candidates-with-options))
  (let ((calls 0)
        (candidates (make-list 600 "日本")))
    (cl-letf (((symbol-function 'input-pending-p)
               (lambda (&optional _) (>= (cl-incf calls) 8))))
      ;; Checks 6 and 7 partition extras; check 8 builds their result list.
      (should (equal (nucleo-completion-candidates-with-options
                      "no-match" candidates nil nil nil nil 0 nil
                      '(("日本")) 'before nil)
                     (list nucleo-completion--interrupted-sentinel nil nil)))
      (should (= calls 8)))))

(ert-deftest nucleo-completion-native-options-non-unicode-real-fallback-test ()
  (skip-unless (fboundp 'nucleo-completion-candidates-with-options))
  (let* ((first (concat "same" (string #x200004)))
         (second (concat "same" (string #x200005)))
         (all (list first second "same"))
         (nucleo-completion-sort-ties-by-history t)
         (minibuffer-history-variable 'nucleo-completion-tests-history)
         (nucleo-completion-scrub-non-unicode-candidates nil)
         (nucleo-completion--force-scrub-non-unicode-candidates nil)
         (completion-ignore-case nil))
    (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t)))
      ;; The first case rejects history keys; the second reaches the module's
      ;; Unicode encoder before retrying through the scrub-capable legacy path.
      (dolist (nucleo-completion-tests-history
               (list (list second first) '("same")))
        (should (nucleo-completion-tests--equal-with-properties
                 (nucleo-completion--legacy-module-completion-results
                  "" "same" all nil 2 nil)
                 (nucleo-completion--module-completion-results
                  "" "same" all nil 2 nil)))))))

(ert-deftest nucleo-completion-native-options-unavailable-falls-back-test ()
  (let ((original-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'fboundp)
               (lambda (symbol)
                 (and (not (eq symbol 'nucleo-completion-candidates-with-options))
                      (funcall original-fboundp symbol))))
              ((symbol-function 'nucleo-completion--legacy-module-completion-results)
               (lambda (&rest _) 'legacy-result)))
      (should (eq (nucleo-completion--module-completion-results
                   "" "a" '("a" "ab") nil 0 nil)
                  'legacy-result)))))

(provide 'nucleo-completion-native-tests)
;;; nucleo-completion-native-tests.el ends here
