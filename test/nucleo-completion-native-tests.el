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
  (dolist (text (list (unibyte-string 255) (string #x80)
                      (string #xd7ff) (string #xe000) (string #x10ffff)))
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
    (should (eq result candidates))))

(ert-deftest nucleo-completion-scrub-candidates-strips-non-unicode-test ()
  (let* ((clean (propertize "foo" 'consult-location 'marker))
         (marked (concat "abc-def" (string #x200002)))
         (result (nucleo-completion--scrub-candidates (list clean marked))))
    (should (equal result '("foo" "abc-def")))
    (should (eq (car result) clean))))

(ert-deftest nucleo-completion-module-results-restores-original-candidates-test ()
  "Tofu-bearing candidates round-trip through the module unchanged."
  (let* ((tofu (string #x200003))
         (consult-cand (concat "abc-def" tofu))
         (nucleo-completion-scrub-non-unicode-candidates t)
         (received-input nil))
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                return-all-scores &rest _options)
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
  "Attach scores to the original candidates after scrubbing."
  (let* ((tofu (string #x200009))
         (consult-cand (concat "abc-def" tofu))
         (nucleo-completion-scrub-non-unicode-candidates t))
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                return-all-scores &rest _options)
                 (list candidates nil (when return-all-scores '(100 50)) '(0 . 2)))))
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
    (cl-letf (((symbol-function 'nucleo-completion-scan)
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
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                return-all-scores &rest _options)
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

(ert-deftest nucleo-completion-native-module-restores-reordered-scrub-collisions-test ()
  "Native module results keep identity when scrubbed collisions reorder."
  (unless (nucleo-completion--module-ready-p)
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

(ert-deftest nucleo-completion-module-results-propagates-other-type-errors-test ()
  "Only an encoding error permits a retry with altered candidates."
  (let ((nucleo-completion-scrub-non-unicode-candidates nil))
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _) (signal 'wrong-type-argument '(stringp 42)))))
      (should (equal (should-error (nucleo-completion--module-results
                                    "f" '("foo" "bar") nil 0)
                                   :type 'wrong-type-argument)
                     '(wrong-type-argument stringp 42))))))

(ert-deftest nucleo-completion-module-results-retries-non-unicode-scrub-test ()
  "Module Unicode encoder failures enable scrub retry for that call."
  (let* ((tofu (string #x200006))
         (consult-cand (concat "\"日本太郎\" <taro@example.invalid>" tofu))
         (nucleo-completion-scrub-non-unicode-candidates nil)
         calls received-inputs)
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                return-all-scores &rest _options)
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
        (should-not nucleo-completion-scrub-non-unicode-candidates)
        (should (eq (car returned) consult-cand))))))

(ert-deftest nucleo-completion-scrub-retry-is-local-test ()
  "A failed encoding must not strip markers from the next module request."
  (let* ((marked (propertize (concat "foo" (string #x200002)) 'source 1))
         (table (list marked))
         (nucleo-completion-scrub-non-unicode-candidates nil)
         inputs)
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (_needle candidates &rest _)
                 (push (car candidates) inputs)
                 (when (eq (car candidates) marked)
                   (signal 'wrong-type-argument (list 'unicode-string-p marked)))
                 (list (copy-sequence candidates) nil nil))))
      (dotimes (_ 2)
        (should (eq (caar (nucleo-completion--module-results "fo" table nil 0)) marked)))
      (should (equal (nreverse inputs) (list marked "foo" marked "foo")))
      (should (eq (car table) marked)))))

(ert-deftest nucleo-completion-module-results-keeps-propertized-candidates-test ()
  "Propertized candidates are passed to the module unchanged."
  (let* ((consult-cand (propertize
                        "\"日本太郎\" <taro@example.invalid>"
                        'consult-location 'marker
                        'invisible t))
         (nucleo-completion-scrub-non-unicode-candidates nil)
         received-input)
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                return-all-scores &rest _options)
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
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (_query items &rest _) (should (eq items table)))))
      (nucleo-completion--module-results "fo" table nil 0 nil))))

(ert-deftest nucleo-completion-cache-mutable-table-test ()
  "Revalidate even when the list, its length and its strings keep their identity."
  (skip-unless (nucleo-completion--module-ready-p))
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
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil))
    (nucleo-completion--module-results "ca" '("café" "café" "other") nil 0)
    (let* ((cache nucleo-completion--candidate-cache)
           (one (propertize "café" 'id 1))
           (two (propertize "café" 'id 2))
           (hits (car (nucleo-completion--module-results
                      "cafe" (list one two "other") nil 0))))
      (should cache)
      (should (eq cache nucleo-completion--candidate-cache))
      (should (eq (car hits) one))
      (should (eq (cadr hits) two)))))

(ert-deftest nucleo-completion-cache-options-test ()
  "Recompute rankings, scores, indices and language matches on every query."
  (skip-unless (nucleo-completion--module-ready-p))
  (let* ((nucleo-completion--cache-minimum-candidates 1)
         (nucleo-completion--candidate-cache nil)
         (items '("kensaku" "検索結果" "kensaku-2" "café" "" "Kensaku"))
         (groups '(("検索"))))
    (dolist (query '("kensaku" "ksk" "cafe"))
      (dolist (ties '(nil t))
        (let* ((nucleo-completion-sort-ties-by-length ties)
               (nucleo-completion-sort-ties-alphabetically ties)
               (nucleo-completion-regexp-only-match-priority 'before)
               (ranks (and ties '(nil nil 1 nil nil nil)))
               (expected (let ((nucleo-completion--cache-minimum-candidates 100))
                           (nucleo-completion--module-results query items nil 5 t ranks groups t))))
          (setq nucleo-completion--candidate-cache nil)
          (dotimes (_ 2)
            (should (equal-including-properties
                     (nucleo-completion--module-results query items nil 5 t ranks groups t)
                     expected))
            (should nucleo-completion--candidate-cache)))))))

(ert-deftest nucleo-completion-cache-frozen-strings-test ()
  "A cache request owns the text, but not the display properties."
  (let* ((text (propertize "a\0b" 'location (current-buffer)))
         (values (vector "" text "検索" "" "end"))
         (nucleo-completion--cache-max-bytes 12)
         (request (nucleo-completion--build-candidate-cache values))
         (saved (aref request 0)))
    (should-not (aref request 1))
    (should-not (eq saved values))
    (should-not (text-properties-at 1 (aref saved 1)))
    (should (eq (get-text-property 1 'location text) (current-buffer)))
    (aset text 0 ?z)
    (aset values 2 "changed")
    (should (equal saved ["" "a\0b" "検索" "" "end"]))
    (should-not (nucleo-completion--build-candidate-cache values))))

(ert-deftest nucleo-completion-cache-row-boundaries-test ()
  "Moving a character across adjacent rows invalidates equal concatenated text."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil)
        (items (list "foo" "bar")))
    (should (equal (car (nucleo-completion--module-results "foo" items nil 0)) '("foo")))
    (setcar items "fo")
    (setcar (cdr items) "obar")
    (should-not (car (nucleo-completion--module-results "foo" items nil 0)))
    (should (equal (car (nucleo-completion--module-results "ob" items nil 0)) '("obar")))))

(ert-deftest nucleo-completion-cache-string-boundaries-test ()
  "Frozen strings preserve boundaries, scores and positions, including empty rows."
  (skip-unless (nucleo-completion--module-ready-p))
  (let* ((items (list "" "a\0b" "ab\0" "検索-123.txt" "café.txt"
                      (concat (make-string 8192 ?a) "z") "" "検索-123.txt"))
         (nucleo-completion--candidate-cache nil))
    (dolist (query '("ab" "検索" "cafe" "az"))
      (let ((expected (let ((nucleo-completion--cache-minimum-candidates 100))
                        (nucleo-completion--module-results query items nil 10 t)))
            (nucleo-completion--cache-minimum-candidates 1))
        (should (equal-including-properties
                 (nucleo-completion--module-results query items nil 10 t) expected))))))

(ert-deftest nucleo-completion-native-surrogate-candidates-test ()
  "Restore the original candidate and its match positions after scrubbing."
  (skip-unless (nucleo-completion--module-ready-p))
  (dolist (nucleo-completion--cache-minimum-candidates '(100 1))
    (dolist (nucleo-completion-scrub-non-unicode-candidates '(nil t))
      (let* ((nucleo-completion--candidate-cache nil)
             (marked (string #xd800 ?b #xdfff ?a))
             (items (list marked "other")))
        (dotimes (_ 2)
          (pcase-let ((`(,hits ,top ,_)
                       (nucleo-completion--module-results "ba" items nil 1)))
            (should (eq (car hits) marked))
            (should (eq (caar top) marked))
            (should (equal (nth 2 (car top)) '(1 3)))))))))

(ert-deftest nucleo-completion-native-surrogate-query-test ()
  "Keep surrogate characters literal when matching a query in Lisp."
  (skip-unless (nucleo-completion--module-ready-p))
  (dolist (character '(#xd800 #xdfff))
    (let* ((query (string character))
           (marked (concat "a" query))
           (hits (nucleo-completion-all-completions query (list "a" marked))))
      (should (equal hits (list marked))))))

(ert-deftest nucleo-completion-native-scan-unibyte-test ()
  "Each byte occupies one Emacs position even if the bytes form valid UTF-8."
  (skip-unless (nucleo-completion--module-ready-p))
  (dolist (nucleo-completion--cache-minimum-candidates '(100 1))
    (let* ((nucleo-completion--candidate-cache nil)
           (pair (unibyte-string ?x #xc3 #xa9 ?z))
           (raw (unibyte-string ?x #xff ?z))
           (items (list pair raw "xéz")))
      (pcase-let ((`(,hits ,top ,_)
                   (nucleo-completion--module-results
                    (unibyte-string #xc3 #xa9 ?z) items nil 1)))
        (should (equal hits (list pair)))
        (should (eq (car hits) pair))
        (should (equal (nth 2 (car top)) '(1 2 3))))
      (pcase-let ((`(,hits ,top ,_)
                   (nucleo-completion--module-results
                    (unibyte-string #xff ?z) items nil 1)))
        (should (equal hits (list raw)))
        (should (eq (car hits) raw))
        (should (equal (nth 2 (car top)) '(1 2)))))))

(ert-deftest nucleo-completion-native-scan-nul-test ()
  "A query must match every NUL, including those at the end of a string."
  (skip-unless (nucleo-completion--module-ready-p))
  (dolist (nucleo-completion--cache-minimum-candidates '(100 1))
    (let ((nucleo-completion--candidate-cache nil)
          (items '("a" "a\0" "a\0\0" "ab" "a\0b")))
      (dolist (query '("a\0\0" "a\0b"))
        (pcase-let ((`(,hits ,top ,_)
                     (nucleo-completion--module-results query items nil 1)))
          (should (equal hits (list query)))
          (should (equal (nth 2 (car top)) '(0 1 2)))))
      (should (equal (car (nucleo-completion--module-results
                           "a\0" '("a" "a\0") nil 0))
                     '("a\0"))))))

(ert-deftest nucleo-completion-cache-multilingual-scan-test ()
  "First and repeated scans must return the same rows and metadata as a live scan."
  (skip-unless (nucleo-completion--module-ready-p))
  (let* ((nucleo-completion--cache-minimum-candidates 1)
         (nucleo-completion--candidate-cache nil)
         (word (propertize "検索X" 'id 1))
         (items (list "" "a\0b" "ab\0" word "é" "👩‍💻" "検索" "" ""
                      "漢字\ufe0f" "漢字\u0301" "é.txt" "検\r\nfile" "漢\u0600abc"
                      "foo㐀䶿一鿿~" "検索abc\tdef" "検索-00000.txt")))
    (dolist (query '("検索" "ab" "e" "👩" "漢" "txt" "file" "foo" "abc"))
      (let ((expected (let ((nucleo-completion--cache-minimum-candidates 100))
                        (nucleo-completion--module-results query items nil 20 t))))
        (setq nucleo-completion--candidate-cache nil)
        (dotimes (_ 2)
          (should (equal-including-properties
                   (nucleo-completion--module-results query items nil 20 t)
                   expected)))))
    (should nucleo-completion--candidate-cache)
    (aset word 2 ?Y)
    (should-not (car (nucleo-completion--module-results "検索X" items nil 0)))
    (should (eq word (caar (nucleo-completion--module-results "検索Y" items nil 0))))))

(ert-deftest nucleo-completion-cache-first-scan-test ()
  "Score the first query without a separate preparation or a cached hit list."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil)
        (items (list (propertize "foo" 'id 1) (propertize "bar" 'id 2))))
    (should-not (car (nucleo-completion--module-results "xyz" items nil 0)))
    (let ((cache nucleo-completion--candidate-cache))
      (should (eq (type-of (cdr cache)) 'user-ptr))
      (should (eq (caar (nucleo-completion--module-results "ba" items nil 0))
                  (cadr items)))
      (should (eq cache nucleo-completion--candidate-cache))
      (setcar items (propertize "baz" 'id 3))
      (should (eq (caar (nucleo-completion--module-results "baz" items nil 0))
                  (car items)))
      (should-not (eq cache nucleo-completion--candidate-cache)))))

(ert-deftest nucleo-completion-cache-interrupted-bundle-test ()
  "Cancellation after all rows were scored must preserve the previous cache."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil)
        (calls 0))
    (nucleo-completion--module-results "old" '("old") nil 0)
    (let ((old nucleo-completion--candidate-cache))
      ;; With fewer than 256 candidates the second poll is after the scan.
      (cl-letf (((symbol-function 'input-pending-p)
                 (lambda (&optional _) (= 2 (cl-incf calls)))))
        (should (nucleo-completion--bundle-interrupted-p
                 (nucleo-completion--module-results "new" '("new") nil 0 nil))))
      (should (eq old nucleo-completion--candidate-cache)))))

(ert-deftest nucleo-completion-cache-unsupported-groups-test ()
  "A declined native regexp must leave no half-built snapshot."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil))
    (should (eq (nucleo-completion--module-results
                 "foo" '("foo") nil 0 nil nil '(("\\(")))
                'nucleo-completion-unsupported-regexp))
    (should-not nucleo-completion--candidate-cache)
    (should (equal (car (nucleo-completion--module-results "fo" '("foo") nil 0)) '("foo")))
    (should nucleo-completion--candidate-cache)))

(ert-deftest nucleo-completion-cache-interrupted-build-test ()
  "A cancelled build leaves the previous complete snapshot intact."
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil)
        (items (make-list 600 "other"))
        (calls 0))
    (nucleo-completion--module-results "old" '("old") nil 0)
    (let ((old nucleo-completion--candidate-cache))
      (cl-letf (((symbol-function 'input-pending-p)
                 (lambda (&optional _) (> (cl-incf calls) 1))))
        (should (eq (catch 'nucleo-completion-interrupted
                      (nucleo-completion--module-completion-results "" "ot" items nil 0 nil))
                    nucleo-completion--interrupted-sentinel)))
      (should (eq old nucleo-completion--candidate-cache))
      (should (= 600 (length (car (nucleo-completion--module-results "ot" items nil 0))))))))

(ert-deftest nucleo-completion-cache-size-limits-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion--cache-minimum-candidates 2)
        (nucleo-completion--cache-max-candidates 3)
        (nucleo-completion--cache-max-bytes 4)
        (nucleo-completion--candidate-cache nil))
    (dolist (items '(("a") ("a" "b" "c" "d") ("検索" "a")))
      (should (eq items (nucleo-completion--native-candidates items)))
      (should-not nucleo-completion--candidate-cache))
    (should (equal (car (nucleo-completion--module-results "a" '("a" "b") nil 0)) '("a")))
    (should nucleo-completion--candidate-cache)))

(ert-deftest nucleo-completion-cache-minibuffer-cleanup-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let ((nucleo-completion--cache-minimum-candidates 1)
        (nucleo-completion--candidate-cache nil))
    (nucleo-completion--module-results "outer" '("outer") nil 0)
    (let ((outer nucleo-completion--candidate-cache))
      (with-temp-buffer
        (cl-letf (((symbol-function 'minibufferp) (lambda (&optional _) t)))
          (let ((minibuffer-exit-hook nil))
            (nucleo-completion--module-results "inner" '("inner") nil 0)
            (should (local-variable-p 'nucleo-completion--candidate-cache))
            (should-not (eq outer nucleo-completion--candidate-cache))
            (run-hooks 'minibuffer-exit-hook)
            (should-not nucleo-completion--candidate-cache))))
      (should (eq outer nucleo-completion--candidate-cache)))))

(ert-deftest nucleo-completion-native-module-smoke-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module is not available"))
  (let ((completion-ignore-case nil))
    (should (equal (car (nucleo-completion--module-results
                        "fb" '("foobar" "fxxx" "foo-baz" "" "fb") nil 0))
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
      (let ((bundle (nucleo-completion-scan
                     "a" candidates nil nil nil 0 nil nil nil nil nil)))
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
                 (>= calls 5))))
      (let ((bundle (nucleo-completion-scan
                     "a" candidates nil nil nil 300 nil nil nil nil nil)))
        (should (nucleo-completion--bundle-interrupted-p bundle))
        (should (= calls 5))))))

(ert-deftest nucleo-completion-native-module-interrupts-full-score-build-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module is not available"))
  (let ((calls 0)
        (candidates (nucleo-completion-tests--numbered-a-candidates 300)))
    (cl-letf (((symbol-function 'input-pending-p)
               (lambda (&optional _check-timers)
                 (setq calls (1+ calls))
                 (>= calls 5))))
      (let ((bundle (nucleo-completion-scan
                     "a" candidates nil nil nil 0 t nil nil nil nil)))
        (should (nucleo-completion--bundle-interrupted-p bundle))
        (should (= calls 5))))))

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

(ert-deftest nucleo-completion-scores-stay-aligned-test ()
  (let ((completion-ignore-case nil)
        (candidates (list (propertize "foo" 'id 1) "fob")))
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _) (list candidates nil '(100 50)))))
      (pcase-let ((`(,all ,top ,scores)
                   (nucleo-completion--module-completion-results
                    "" "fo" candidates nil 0 t)))
        (should (equal all candidates))
        (should-not top)
        (should (equal scores '(100 50)))
        (should (equal (mapcar #'nucleo-completion--candidate-score all) scores))
        (should (eq (get-text-property 0 'id (car all)) 1))
        (should-not (nucleo-completion--candidate-score (car candidates)))))))

(ert-deftest nucleo-completion-native-module-version-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module is not available"))
  (should (equal (nucleo-completion-module-version)
                 nucleo-completion-required-module-version)))

(ert-deftest nucleo-completion-native-module-history-sort-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module with history sorting is not available"))
  (let ((bundle (nucleo-completion--module-results
                 "a" '("ab" "aa" "ba") nil 0 nil '(1 0 nil))))
    (should (equal (nucleo-completion--bundle-candidates bundle)
                   '("aa" "ab" "ba")))))

(ert-deftest nucleo-completion-native-module-short-history-ranks-test ()
  (unless (nucleo-completion--module-ready-p)
    (ert-skip "Rust module with history sorting is not available"))
  (let ((bundle (nucleo-completion-scan
                 "a" '("aa" "ab" "ac") nil nil nil 0 t '(1 0) nil nil nil)))
    (should (equal (nucleo-completion--bundle-candidates bundle)
                   '("ab" "aa" "ac")))))

(ert-deftest nucleo-completion-module-path-sanitizes-highlight-limit-test ()
  (let ((completion-ignore-case nil)
        (nucleo-completion-max-highlighted-completions -10))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (_needle _candidates _ignore-case _by-length
                                _alphabetically limit
                                return-all-scores &rest _options)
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
              ((symbol-function 'nucleo-completion-scan)
               (lambda (_needle candidates _ignore-case _by-length
                                _alphabetically _limit
                                return-all-scores &rest _options)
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

(ert-deftest nucleo-completion-native-regexp-groups-empty-test ()
  "A successful scan with no extra matches must not repeat the Lisp scan."
  (cl-letf (((symbol-function 'nucleo-completion-scan)
             (lambda (&rest args)
               (should (equal (nth 8 args) '(("日本"))))
               '(("nihon") nil nil (0 . 1))))
            ((symbol-function 'nucleo-completion--regexp-only-candidates)
             (lambda (&rest _) (ert-fail "Unexpected Lisp scan"))))
    (should (equal (nucleo-completion--module-completion-results
                    "" "nihon" '("nihon" "other") 'expand 0 nil '(("日本")))
                   '(("nihon") nil nil)))))

(ert-deftest nucleo-completion-native-regexp-groups-scrub-test ()
  "Stripping a marker must not create a false regexp match."
  (let ((nucleo-completion-scrub-non-unicode-candidates t)
        (marked (concat "a" (string #x200001) "b")))
    (cl-letf (((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _) (ert-fail "Unsafe grouped scan"))))
      (should (eq (nucleo-completion--module-results "x" (list marked) nil 0 nil nil '(("ab")))
                  'nucleo-completion-unsupported-regexp)))))

(ert-deftest nucleo-completion-native-fuzzy-duplicate-order-test ()
  "Both tie settings preserve distinct strings across a long run of misses."
  (skip-unless (fboundp 'nucleo-completion-scan))
  (let* ((first (propertize "kensaku cafe" 'source 1))
         (second (propertize "kensaku cafe" 'source 2))
         (candidates (append (list first) (make-list 300 "other") (list second))))
    (dolist (query '("kensaku cafe" "cafe kensaku"))
      (dolist (ties '(nil t))
        (let ((matches (car (nucleo-completion-scan
                             query candidates nil ties ties 0 nil nil nil nil nil))))
          (should (= (length matches) 2))
          (should (eq first (car matches)))
          (should (eq second (cadr matches))))))))

(ert-deftest nucleo-completion-native-regexp-groups-history-and-identity-test ()
  (skip-unless (nucleo-completion--module-ready-p))
  (let* ((first (propertize "日本" 'source 1))
         (second (propertize "日本" 'source 2))
         (candidates (list "a_b" first "a-b" second))
         (bundle (nucleo-completion-scan "ab" candidates nil t t 2 t
                        '(1 nil 0 nil) '(("日本")) 'after nil)))
    (should (equal (car bundle) '("a-b" "a_b" "日本" "日本")))
    (should (eq first (nth 2 (car bundle))))
    (should (eq second (nth 3 (car bundle))))
    (should (equal (nth 3 bundle) '(0 . 2)))))

(defun nucleo-completion-tests--equal-with-properties (left right)
  "Compare nested LEFT and RIGHT, including string text properties."
  (cond ((and (stringp left) (stringp right))
         (equal-including-properties left right))
        ((and (consp left) (consp right))
         (and (nucleo-completion-tests--equal-with-properties (car left) (car right))
              (nucleo-completion-tests--equal-with-properties (cdr left) (cdr right))))
        (t (equal left right))))

(ert-deftest nucleo-completion-native-merge-matches-lisp-test ()
  "Optimized history and regexp results retain the lisp bundle semantics."
  (skip-unless (and (fboundp 'nucleo-completion-scan)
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
                     (lisp (nucleo-completion--module-completion-results
                            "/tmp/" "nihon" all 'expand limit scores))
                     (native (nucleo-completion--filter-completions
                              "/tmp/" "nihon" all t t limit scores)))
                (should (nucleo-completion-tests--equal-with-properties lisp native))
                (unless bands
                  (should (memq first (car native)))
                  (should (memq second (car native))))))))))))

(ert-deftest nucleo-completion-native-scan-no-fuzzy-matches-test ()
  (skip-unless (and (fboundp 'nucleo-completion-scan)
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
                  (nucleo-completion--module-completion-results
                   "" "nihon" all 'expand limit scores)
                  (nucleo-completion--filter-completions
                   "" "nihon" all t t limit scores)))))))))))

(ert-deftest nucleo-completion-native-scan-merged-score-order-test ()
  "Promoted language hits share the best score and keep their own metadata."
  (skip-unless (and (fboundp 'nucleo-completion-scan)
                    (fboundp 'nucleo-completion-migemo-matcher)))
  (let* ((nucleo-completion-sort-ties-by-history t)
         (corfu-history-mode t)
         (corfu-history '("nihon-b"))
         (nucleo-completion--native-regexp-minimum-candidates 1)
         (nucleo-completion-languages '(japanese))
         (nucleo-completion-regexp-only-match-priority 'before)
         (extra (propertize "日本" 'id 7))
         (table (list "nihon-a" extra "nihon-b")))
    (dolist (nucleo-completion-highlight-score-bands '(nil t))
      (pcase-let ((`(,all ,top ,scores)
                   (nucleo-completion--filter-completions
                    "" "nihon" table t t 1 t)))
        (should (equal all '("日本" "nihon-b" "nihon-a")))
        (should (equal (mapcar #'car top) '("nihon-b")))
        (should (= (length scores) 3))
        (should (= (car scores) (cadr scores)))
        (should (eq (get-text-property 0 'id (car all)) 7))
        (should (equal (nucleo-completion--candidate-score (car all))
                       (and nucleo-completion-highlight-score-bands (car scores))))
        (should-not (nucleo-completion--candidate-score extra))))))

(ert-deftest nucleo-completion-native-scan-interrupted-test ()
  (let ((rank-table (make-hash-table :test #'equal)))
    (puthash "ab" 0 rank-table)
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion--history-rank-table)
               (lambda (_) rank-table))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest _)
                 (list nucleo-completion--interrupted-sentinel nil nil))))
      (should (eq (catch 'nucleo-completion-interrupted
                    (nucleo-completion--module-completion-results
                     "" "a" '("a" "ab") nil 0 nil))
                  nucleo-completion--interrupted-sentinel)))))

(ert-deftest nucleo-completion-native-scan-unicode-error-falls-back-test ()
  "Reuse history and retry once with clean text, retaining the live candidate."
  (let ((rank-table (make-hash-table :test #'equal))
        (candidate (concat "a" (string #x3fff80)))
        (nucleo-completion-scrub-non-unicode-candidates nil)
        (lookups 0)
        calls)
    (puthash "ab" 0 rank-table)
    (cl-letf (((symbol-function 'nucleo-completion--history-rank-table)
               (lambda (_) (cl-incf lookups) rank-table))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (_ input _case _length _alpha _limit _scores ranks &rest _args)
                 (push (copy-sequence input) calls)
                 (should (equal ranks '(nil 0)))
                 (when (eq (car input) candidate)
                   (signal 'wrong-type-argument (list 'unicode-string-p candidate)))
                 (list input nil nil '(0 . 2)))))
      (let ((bundle (nucleo-completion--module-completion-results
                     "" "a" (list candidate "ab") nil 0 nil)))
        (should (eq (caar bundle) candidate))
        (should (= lookups 1))
        (should (equal (nreverse calls) (list (list candidate "ab") '("a" "ab"))))))))

(ert-deftest nucleo-completion-native-scan-unsupported-regexp-retries-test ()
  (let ((nucleo-completion--native-regexp-minimum-candidates 1)
        (nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (completion-ignore-case nil)
        (calls nil))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
              ((symbol-function 'nucleo-completion--history-rank-table) (lambda (_) nil))
              ((symbol-function 'nucleo-completion--native-regexp-groups)
               (lambda (_) '(("日本"))))
              ((symbol-function 'nucleo-completion-scan)
               (lambda (&rest args)
                 (push (nth 8 args) calls)
                 (if (nth 8 args) 'nucleo-completion-unsupported-regexp
                   (list '("ab") nil nil))))
              ((symbol-function 'nucleo-completion--regexp-only-candidates)
               (lambda (&rest _) '("日本"))))
      (should (equal (car (nucleo-completion--filter-completions
                           "" "ab" '("ab" "日本") t t 0 nil))
                     '("日本" "ab")))
      (should (equal (nreverse calls) '((("日本")) nil))))))

(ert-deftest nucleo-completion-native-scan-extra-assembly-interruption-test ()
  (skip-unless (fboundp 'nucleo-completion-scan))
  (let ((calls 0)
        (candidates (make-list 600 "日本")))
    (cl-letf (((symbol-function 'input-pending-p)
               (lambda (&optional _) (>= (cl-incf calls) 8))))
      ;; Checks 6 and 7 partition extras; check 8 builds their result list.
      (should (equal (nucleo-completion-scan
                      "no-match" candidates nil nil nil 0 nil nil
                      '(("日本")) 'before nil)
                     (list nucleo-completion--interrupted-sentinel nil nil)))
      (should (= calls 8)))))

(ert-deftest nucleo-completion-native-non-unicode-history-test ()
  "History ranks distinguish candidates even when their clean text is identical."
  (skip-unless (nucleo-completion--module-ready-p))
  (let* ((first (concat "same" (string #x200004)))
         (second (concat "same" (string #x200005)))
         (nucleo-completion-sort-ties-by-history t)
         (corfu-history-mode t)
         (corfu-history (list second first)))
    (dolist (nucleo-completion-scrub-non-unicode-candidates '(nil t))
      (let ((hits (car (nucleo-completion--module-completion-results
                        "" "same" (list first second "same") nil 2 nil))))
        (should (eq (car hits) second))
        (should (eq (cadr hits) first))
        (should (equal (nth 2 hits) "same"))))))

(provide 'nucleo-completion-native-tests)
;;; nucleo-completion-native-tests.el ends here
