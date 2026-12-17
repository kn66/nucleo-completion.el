;;; nucleo-completion-language-tests.el --- Language expansion tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-regexp-minimum-term-length-sanitizes-test ()
  (let ((nucleo-completion-regexp-minimum-term-length 0))
    (should (= (nucleo-completion--regexp-minimum-term-length) 0)))
  (let ((nucleo-completion-regexp-minimum-term-length 3))
    (should (= (nucleo-completion--regexp-minimum-term-length) 3)))
  (let ((nucleo-completion-regexp-minimum-term-length 1.5))
    (should (= (nucleo-completion--regexp-minimum-term-length) 2)))
  (let ((nucleo-completion-regexp-minimum-term-length -1))
    (should (= (nucleo-completion--regexp-minimum-term-length) 2)))
  (let ((nucleo-completion-regexp-minimum-term-length 'invalid))
    (should (= (nucleo-completion--regexp-minimum-term-length) 2))))

(ert-deftest nucleo-completion-japanese-pattern-syntax-test ()
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-regexp)))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages '(japanese)))
    (dolist (nucleo-completion--native-regexp-minimum-candidates '(1 4096))
      (dolist (completion-ignore-case '(nil t))
        (dolist (example '(("^foo kensaku" "foo検索" "x^foo検索")
                           ("kensaku foo$" "検索foo" "検索foo$x")
                           ("kensaku 'foo" "検索xfoo" "検索'f-o-o")
                           ("foo\tbar" "xfoo\tbar" "foo-bar")
                           ("kensaku foo\\ bar" "検索foo bar"
                            "検索foo-bar" "検索foo\\bar")
                           ("kensaku cafe" "検索café" "検索tea")))
          (pcase-let* ((`(,query . ,table) example)
                       (match (car table)))
            (ert-info ((format "Query %S" query))
              (should (equal (completion-all-completions query table nil (length query))
                             (list match)))
              (should (equal (completion-try-completion query table nil (length query))
                             (cons match (length match)))))))
        ;; Missing the normalized reading would falsely make the literal
        ;; match unique and insert it without letting the user choose.
        (let ((table '("kensakucafé" "検索café" "検索tea"))
              (query "kensaku cafe"))
          (should (equal (completion-all-completions query table nil (length query))
                         '("検索café" "kensakucafé")))
          (should (equal (completion-try-completion query table nil (length query))
                         (cons query (length query)))))))))

(ert-deftest nucleo-completion-japanese-exclusion-test ()
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-regexp)))
  (let ((completion-styles '(nucleo))
        (nucleo-completion-languages '(japanese)))
    (dolist (threshold '(1 4096))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (should-not (completion-all-completions "foo !bar" '("foo!bar") nil 8))
        (should-not (completion-try-completion "foo !bar" '("foo!bar") nil 8))
        (let ((table '("検索" "検索bar" "検索barbaz" "kensakubar")))
          (should (equal (completion-all-completions "kensaku !bar" table nil 12)
                         '("検索")))
          (should (equal (completion-try-completion "kensaku !bar" table nil 12)
                         '("検索" . 2))))
        (should (equal (completion-all-completions
                        "kensaku !bar !baz" '("検索baz" "検索b-a-r" "検索bar") nil 17)
                       '("検索b-a-r")))
        (should (equal (completion-all-completions
                        "kensaku !bar\\ baz" '("検索bar baz" "検索bar") nil 17)
                       '("検索bar")))))))

(ert-deftest nucleo-completion-language-expander-selection-test ()
  (let ((nucleo-completion-languages '(japanese korean))
        (nucleo-completion-regexp-functions (list (lambda (_) "custom")))
        (original-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (function)
                 (unless (memq function '(nucleo-completion-language-matcher
                                         nucleo-completion-migemo-matcher))
                   (funcall original-fboundp function))))
              ((symbol-function 'nucleo-completion-migemo-regexp)
               (lambda (_) "日本"))
              ((symbol-function 'nucleo-completion-pinyin-regexp)
               (lambda (_) "中国"))
              ((symbol-function 'nucleo-completion-hangul-regexp)
               (lambda (_) "감사")))
      (should (equal (nucleo-completion--regexp-function-regexps "abc")
                     '("custom" "日本" "감사")))
      (with-temp-buffer
        (setq-local nucleo-completion-languages nil)
        (should (equal (nucleo-completion--regexp-function-regexps "abc")
                       '("custom")))))))

(ert-deftest nucleo-completion-language-missing-function-test ()
  (let ((nucleo-completion-languages '(japanese chinese korean))
        (nucleo-completion-regexp-functions nil)
        (original-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (function)
                 (unless (memq function '(nucleo-completion-language-matcher
                                          nucleo-completion-migemo-matcher
                                          nucleo-completion-migemo-regexp
                                          nucleo-completion-pinyin-regexp
                                          nucleo-completion-hangul-regexp))
                   (funcall original-fboundp function)))))
      (should-not (nucleo-completion--regexp-expanders))
      (should-not (nucleo-completion--regexp-function-regexps "abc")))))

(ert-deftest nucleo-completion-language-completion-paths-test ()
  (let ((nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions
         (list (lambda (term) (when (equal term "go") "語"))))
        (completion-ignore-case nil)
        (original-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (function)
                 (unless (eq function 'nucleo-completion-migemo-matcher)
                   (funcall original-fboundp function))))
              ((symbol-function 'nucleo-completion-migemo-regexp)
               (lambda (term) (when (equal term "nihon") "日本"))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "nihon go" '("日本語" "日本史")))
                     '("日本語")))
      (should (equal (nucleo-completion-try-completion
                      "nihon go" '("日本語") nil 8)
                     '("日本語" . 3)))
      (let ((candidate (copy-sequence "日本語")))
        (nucleo-completion-highlight "nihon go" candidate '(0))
        (should (get-text-property 1 'face candidate))
        (should (get-text-property 2 'face candidate))))))

(ert-deftest nucleo-completion-native-language-smoke-test ()
  (skip-unless (and (fboundp 'nucleo-completion-migemo-regexp)
                    (fboundp 'nucleo-completion-pinyin-regexp)
                    (fboundp 'nucleo-completion-hangul-regexp)))
  (dolist (case '((nucleo-completion-migemo-regexp "kensaku" "検索")
                  (nucleo-completion-migemo-regexp "nihon" "日本")
                  (nucleo-completion-pinyin-regexp "zhongguo" "中国")
                  (nucleo-completion-pinyin-regexp "xian" "西安")
                  (nucleo-completion-pinyin-regexp "xian" "先")
                  (nucleo-completion-pinyin-regexp "zhongg" "中国")
                  (nucleo-completion-hangul-regexp "ㄱㅅ" "감사")
                  (nucleo-completion-hangul-regexp "가ᄂ" "가나")))
    (let ((regexp (funcall (nth 0 case) (nth 1 case))))
      (should (and (stringp regexp) (not (string-empty-p regexp))))
      (should (string-match-p regexp (nth 2 case)))))
  (dolist (function '(nucleo-completion-migemo-regexp
                      nucleo-completion-pinyin-regexp
                      nucleo-completion-hangul-regexp))
    (should (member (funcall function "a*") '(nil "")))))

(ert-deftest nucleo-completion-native-language-completion-test ()
  (skip-unless (and (fboundp 'nucleo-completion-migemo-regexp)
                    (fboundp 'nucleo-completion-pinyin-regexp)
                    (fboundp 'nucleo-completion-hangul-regexp)))
  (let ((nucleo-completion--native-regexp-minimum-candidates 1)
        (nucleo-completion-languages '(japanese chinese korean))
        (nucleo-completion-regexp-functions nil))
    (dolist (case '(("nihon txt" "日本.txt" "日本.org")
                    ("zhongg" "中国" "日本")
                    ("ㄱㅅ" "감사" "나무")
                    ("가ᄂ" "가나" "나무")))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       (nth 0 case) (list (nth 1 case) (nth 2 case))))
                     (list (nth 1 case)))))))

(ert-deftest nucleo-completion-native-language-direct-matching-test ()
  "Match ambiguous pinyin and decomposed Hangul through completion APIs."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)))
  (let ((nucleo-completion-regexp-functions nil)
        (nucleo-completion--native-regexp-minimum-candidates 1))
    (let ((nucleo-completion-languages '(chinese)))
      (dolist (candidate '("银行" "銀行" "银行银行银行银行"))
        (let ((query (if (> (length candidate) 2)
                         "yinhangyinhangyinhangyinhang"
                       "yinhang")))
          (should (member candidate
                          (nucleo-completion-tests--plain
                           (nucleo-completion-all-completions
                            query (list candidate "无关")))))
          (should (equal (nucleo-completion-try-completion
                          query (list candidate) nil (length query))
                         (cons candidate (length candidate))))
          (let ((highlighted (nucleo-completion-highlight
                              query (copy-sequence candidate))))
            (dotimes (i (length candidate))
              (should (get-text-property i 'face highlighted)))))))
    (let ((nucleo-completion-languages '(korean))
          (candidate "😀감사.txt"))
      (dolist (completion-ignore-case '(nil t))
        (should (member candidate
                        (nucleo-completion-tests--plain
                         (nucleo-completion-all-completions
                          "ㄱㅅ txt" (list candidate "😀나무.txt")))))
        (let ((highlighted (nucleo-completion-highlight
                            "ㄱㅅ txt" (copy-sequence candidate))))
          (should-not (get-text-property 0 'face highlighted))
          (dolist (i '(1 2 3 4 5 7 8 9))
            (should (get-text-property i 'face highlighted))))))))

(ert-deftest nucleo-completion-native-japanese-direct-matching-test ()
  "Match Japanese words, incomplete readings and romaji punctuation."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)
                    (fboundp 'nucleo-completion-migemo-matcher)))
  (let ((nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (nucleo-completion-migemo-dictionary-files nil)
        (nucleo-completion--native-regexp-minimum-candidates 1))
    (dolist (case '(("keiji" "軽自") ("keiji" "軽自動車")
                    ("pa-to" "パート") ("ko-hi-" "コーヒー")
                    ("kan'i" "簡易") ("toiawase" "問い合わせ")
                    ("moushiko" "申し込み")))
      (let* ((query (car case))
             (candidate (cadr case))
             (results (nucleo-completion-tests--plain
                       (nucleo-completion-all-completions
                        query (list candidate "無関係")))))
        (should (member candidate results))
        (should-not (member "無関係" results))
        (should (get-text-property
                 0 'face (nucleo-completion-highlight
                          query (copy-sequence candidate))))))))

(ert-deftest nucleo-completion-native-japanese-short-prefix-test ()
  "Short prefixes remain safe with the bundled and a tiny local dictionary."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-matcher)
                    (fboundp 'nucleo-completion-migemo-load-dictionary)))
  (let* ((file (make-temp-file "nucleo-migemo-tiny-"))
         (nucleo-completion-languages '(japanese))
         (nucleo-completion-regexp-functions nil)
         (nucleo-completion--migemo-dictionary-cache nil))
    (unwind-protect
        (progn
          (with-temp-file file (insert "けいじ\t独自掲示\n"))
          (dolist (dictionary-files (list nil (list file)))
            (let ((nucleo-completion-migemo-dictionary-files dictionary-files))
              (dolist (case '(("keij" "軽自動車") ("keiz" "経済")))
                (should (member (cadr case)
                                (nucleo-completion-tests--plain
                                 (nucleo-completion-all-completions
                                  (car case) (list (cadr case) "無関係"))))))
              (when dictionary-files
                (should (member "独自掲示"
                                (nucleo-completion-tests--plain
                                 (nucleo-completion-all-completions
                                  "keij" '("独自掲示" "無関係")))))))))
      (delete-file file))))

(ert-deftest nucleo-completion-native-japanese-local-dictionary-test ()
  "Import local entries, reload a changed file, and tolerate missing files."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)
                    (fboundp 'nucleo-completion-migemo-matcher)
                    (fboundp 'nucleo-completion-migemo-load-dictionary)))
  (let* ((file (make-temp-file "nucleo-migemo-"))
         (nucleo-completion-languages '(japanese))
         (nucleo-completion-regexp-functions nil)
         (nucleo-completion-migemo-dictionary-files (list file))
         (nucleo-completion--migemo-dictionary-cache nil)
         (nucleo-completion--native-regexp-minimum-candidates 1))
    (unwind-protect
        (progn
          (with-temp-file file (insert "けんさく\t独自辞書語\n"))
          (let ((results (nucleo-completion-tests--plain
                          (nucleo-completion-all-completions
                           "kensaku" '("独自辞書語" "検索" "kensaku" "無関係")))))
            (dolist (candidate '("独自辞書語" "検索" "kensaku"))
              (should (member candidate results)))
            (should-not (member "無関係" results)))
          (let ((highlighted (nucleo-completion-highlight
                              "kensaku" (copy-sequence "独自辞書語"))))
            (dotimes (i (length highlighted))
              (should (get-text-property i 'face highlighted))))
          ;; A different size also makes this reliable on coarse timestamp filesystems.
          (with-temp-file file (insert "けんさく\t更新した辞書候補\n"))
          (let ((results (nucleo-completion-tests--plain
                          (nucleo-completion-all-completions
                           "kensaku" '("独自辞書語" "更新した辞書候補")))))
            (should (member "更新した辞書候補" results))
            (should-not (member "独自辞書語" results)))
          (delete-file file)
          (cl-letf (((symbol-function 'display-warning) #'ignore))
            (should (member "検索" (nucleo-completion-tests--plain
                                   (nucleo-completion-all-completions
                                    "kensaku" '("検索" "無関係")))))))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest nucleo-completion-native-japanese-filename-terms-test ()
  "Use language and fuzzy matches together when completing filenames."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-matcher)))
  (let ((nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (nucleo-completion-migemo-dictionary-files nil)
        (nucleo-completion--native-regexp-minimum-candidates 1))
    ;; Exercise both case settings with the native scan enabled.
    (dolist (completion-ignore-case '(nil t))
      (dolist (case '(("nihon rpt" "日本-report.txt" "米国-report.txt" "日本-notes.txt")
                      ("nihon.txt" "日本.txt" "日本Xtxt" "日本.org")
                      ("kaigi2026" "会議2026.org" "会議2025.org" "会議-2026.org")
                      ("kaigi2026.org" "会議2026.org" "会議2026.txt")
                      ("kaigi-2026" "会議-2026.org" "会議2026.org" "会議_2026.org")
                      ("nihon_report" "日本_report.txt" "日本-report.txt")
                      ("nihon-report" "日本-report.txt" "日本_report.txt")
                      ("nihon-report.txt" "日本-report.txt" "日本-report.org")
                      ("ko-hi-2026" "コーヒー2026" "コーヒー2025")
                      ("2026kaigi" "2026会議.org" "2025会議.org")
                      ("2026-kaigi" "2026-会議.org" "2026_会議.org")
                      ("2026_kaigi" "2026_会議.org" "2026-会議.org")
                      ("pa-to.txt" "パートナー.txt" "パートナー.pdf"
                       "パート/ナー.txt" "パート\\ナー.txt" "パート\nナー.txt")
                      ("pa-to" "パートナー" "相棒")))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions (car case) (cdr case)))
                       (list (cadr case))))))
    (should (equal (nucleo-completion-try-completion
                    "nihon.txt" '("日本.txt") nil 9)
                   '("日本.txt" . 6)))
    (let ((highlighted (nucleo-completion-highlight
                        "nihon rpt" (copy-sequence "日本-report.txt"))))
      (dolist (index '(0 1 3 5 8))
        (should (get-text-property index 'face highlighted)))
      (should-not (get-text-property 2 'face highlighted)))
    (let ((highlighted (nucleo-completion-highlight
                        "nihon.txt" (copy-sequence "日本.txt"))))
      (dotimes (index (length highlighted))
        (should (get-text-property index 'face highlighted))))
    (let ((highlighted (nucleo-completion-highlight
                        "pa-to.txt" (copy-sequence "パートナー.txt"))))
      (dotimes (index (length highlighted))
        (should (get-text-property index 'face highlighted))))
    (let ((regexp (nucleo-completion-migemo-regexp "nihon.txt")))
      (should (string-match-p regexp "日本.txt"))
      (should-not (string-match-p regexp "日本Xtxt")))
    (let ((regexp (nucleo-completion-migemo-regexp "pa-to.txt")))
      (should (string-match-p regexp "パートナー.txt"))
      (should-not (string-match-p regexp "パート/ナー.txt"))
      (should-not (string-match-p regexp "パート\\ナー.txt"))
      (should-not (string-match-p regexp "パート\nナー.txt")))))

(ert-deftest nucleo-completion-native-japanese-filename-order-test ()
  "Preserve priority partitions and stable filename ordering in both scans."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-matcher)
                    (fboundp 'nucleo-completion-filename-match-priority)))
  (let ((nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (nucleo-completion-migemo-dictionary-files nil))
    (dolist (completion-ignore-case '(nil t))
      (dolist (threshold '(1 100))
        (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
          (dolist (priority '(before after non-ascii))
            (let* ((nucleo-completion-regexp-only-match-priority priority)
                   (actual (nucleo-completion-tests--plain
                            (nucleo-completion-all-completions
                             "nihon.txt"
                             '("日本.txt.bak" "日本語.txt" "日本人.txt"
                               "新日本.txt" "nihon.txt" "日本.txt"))))
                   (language '("日本.txt" "日本語.txt" "日本人.txt" "新日本.txt"
                               "日本.txt.bak")))
              (should (equal actual
                             (if (eq priority 'after)
                                 (append '("nihon.txt") language)
                               (append language '("nihon.txt")))))))
          (should (equal (nucleo-completion-tests--plain
                          (nucleo-completion-all-completions
                           "pa-to.txt" '("パートナー.txt.bak" "パートナー.txt")))
                         '("パートナー.txt" "パートナー.txt.bak")))
          (let ((marked (concat "日本.txt" (string #x3fff80))))
            (should (equal (nucleo-completion-tests--plain
                            (nucleo-completion-all-completions
                             "nihon.txt" (list "日本語.txt" marked)))
                           (list marked "日本語.txt")))))))))

(ert-deftest nucleo-completion-native-language-filename-affixes-test ()
  "Match filename affixes and rank terminal extensions in both scan paths."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)
                    (fboundp 'nucleo-completion-filename-match-priority)))
  (let ((nucleo-completion-regexp-functions nil))
    (dolist (threshold '(1 100))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (dolist (case '(((chinese) "zhongguo.txt" "中国.txt" "中国人.txt" "中国.txt.bak")
                        ((korean) "ㄱㅅ.txt" "감사.txt" "감사합니다.txt" "감사.txt.bak")))
          (let* ((nucleo-completion-languages (car case))
                 (query (cadr case))
                 (exact (nth 2 case))
                 (terminal (nth 3 case))
                 (backup (nth 4 case))
                 (results (nucleo-completion-tests--plain
                           (nucleo-completion-all-completions
                            query (list backup terminal exact)))))
            (should (equal results (list exact terminal backup)))))
        (dolist (case '(((chinese) "zhongguo-2026" "中国-2026" "中国2026")
                        ((chinese) "zhongguo_report" "中国_report" "中国-report")
                        ((chinese) "2026zhongguo" "2026中国" "2025中国")
                        ((korean) "ㄱㅅ-2026" "감사-2026" "감사2026")
                        ((korean) "ㄱㅅ_report" "감사_report" "감사-report")
                        ((korean) "2026ㄱㅅ" "2026감사" "2025감사")
                        ((chinese) "zhongguo.txt" "中国人.txt" "中国/人.txt" "中国\\人.txt" "中国\n人.txt")
                        ((korean) "ㄱㅅ.txt" "감사합니다.txt" "감사/합니다.txt" "감사\\합니다.txt" "감사\n합니다.txt")))
          (let ((nucleo-completion-languages (car case)))
            (should (equal (nucleo-completion-tests--plain
                            (nucleo-completion-all-completions (cadr case) (cddr case)))
                           (list (nth 2 case))))))))
    (dolist (case '(((chinese) "zhongguo.txt" "😀中国.txt")
                    ((korean) "ㄱㅅ.txt" "😀감사.txt")))
      (let* ((nucleo-completion-languages (car case))
             (highlighted (nucleo-completion-highlight (cadr case) (copy-sequence (nth 2 case)))))
        (should-not (get-text-property 0 'face highlighted))
        (cl-loop for i from 1 below (length highlighted)
                 do (should (get-text-property i 'face highlighted)))))))

(ert-deftest nucleo-completion-native-compound-language-filenames-test ()
  "Match independent readings and preserve literal filename suffixes."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)))
  (let ((nucleo-completion-regexp-functions nil))
    (dolist (threshold '(1 100))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (dolist (case '(((chinese) "zhongguo_huiyi.txt" "中国_会议.txt"
                         "中国_会议.txt.bak" "中国_会议.org")
                        ((korean) "ㄱㅅ_ㅎㅇ.txt" "감사_회의.txt"
                         "감사_회의.txt.bak" "감사_회의.org")
                        ((korean) "ㄱㅅ_ㅎㅇ.txt" "감사_회의.txt"
                         "감사_회의.txt.bak" "감사_회의.org")))
          (let* ((nucleo-completion-languages (car case))
                 (query (nth 1 case))
                 (candidate (nth 2 case))
                 (results (nucleo-completion-tests--plain
                           (nucleo-completion-all-completions
                            query (list (nth 4 case) (nth 3 case) candidate))))
                 (highlighted (nucleo-completion-highlight
                               query (concat "😀" candidate))))
            (should (equal results (list candidate (nth 3 case))))
            (should-not (get-text-property 0 'face highlighted))
            (cl-loop for index from 1 below (length highlighted)
                     do (should (get-text-property index 'face highlighted)))))))
    (dolist (case '((nucleo-completion-pinyin-regexp "zhongguo_huiyi.txt"
                     "中国_会议.txt" "中国_huiyi.txt" "中国/会议.txt")
                    (nucleo-completion-hangul-regexp "ㄱㅅ_ㅎㅇ.txt"
                     "감사_회의.txt" "감사_ㅎㅇ.txt" "감사/회의.txt")))
      (let ((regexp (funcall (car case) (nth 1 case))))
        (should (string-match-p regexp (nth 2 case)))
        (should (string-match-p regexp (nth 3 case)))
        (should-not (string-match-p regexp (nth 4 case)))))))

(ert-deftest nucleo-completion-native-pinyin-initials-test ()
  "Initials are optional and rank after ordinary pinyin matches."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-match-priority)))
  (let ((nucleo-completion-regexp-functions nil)
        (nucleo-completion-languages '(chinese)))
    (dolist (threshold '(1 100))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (let ((nucleo-completion-pinyin-initials nil))
          (should-not (member "中国公司" (nucleo-completion-tests--plain
                                         (nucleo-completion-all-completions
                                          "zggs" '("中国公司"))))))
        (let ((nucleo-completion-pinyin-initials t))
          (dolist (query '("zggs" "ZGGS"))
            (should (member "中国公司" (nucleo-completion-tests--plain
                                        (nucleo-completion-all-completions
                                         query '("中国公司" "中国-公司"))))))
          (should-not (member "中国-公司" (nucleo-completion-tests--plain
                                          (nucleo-completion-all-completions
                                           "zggs" '("中国-公司")))))
          (should-not (member "中国" (nucleo-completion-tests--plain
                                      (nucleo-completion-all-completions
                                       "z" '("中国")))))
          (should (equal (nucleo-completion-tests--plain
                          (nucleo-completion-all-completions
                           "sh" '("四海" "时"))) '("时" "四海")))
          (should (equal (nucleo-completion-tests--plain
                          (nucleo-completion-all-completions
                           "zggs.txt" '("中国公司.txt.bak" "中国公司.txt")))
                         '("中国公司.txt" "中国公司.txt.bak")))
          (should (equal (nucleo-completion-tests--plain
                          (nucleo-completion-all-completions
                           "zhongguo_hy.txt" '("中国_会议.txt" "中国/会议.txt")))
                         '("中国_会议.txt")))
          (let ((highlighted (nucleo-completion-highlight
                              "zggs.txt" (copy-sequence "😀中国公司.txt"))))
            (should-not (get-text-property 0 'face highlighted))
            (cl-loop for index from 1 below (length highlighted)
                     do (should (get-text-property index 'face highlighted)))))
        (let ((nucleo-completion-languages nil)
              (nucleo-completion-pinyin-initials t))
          (should-not (member "中国公司" (nucleo-completion-tests--plain
                                         (nucleo-completion-all-completions
                                          "zggs" '("中国公司"))))))))))

(ert-deftest nucleo-completion-native-language-filename-parts-test ()
  "Match long literal affixes, literal prefixes, and independent readings."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)
                    (fboundp 'nucleo-completion-migemo-matcher)))
  (let ((nucleo-completion-regexp-functions nil)
        (nucleo-completion-migemo-dictionary-files nil))
    (dolist (threshold '(1 100))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (dolist (case '(((japanese) "nihon_report-2026-11-19-final-v03.txt" "日本_report-2026-11-19-final-v03.txt" "日本_report-2026-11-19-final-v04.txt")
                        ((chinese) "zhongguo_report-2026-11-19-final-v03.txt" "中国_report-2026-11-19-final-v03.txt" "中国_report-2026-11-19-final-v04.txt")
                        ((japanese) "report-nihon.txt" "report-日本.txt" "report-米国.txt")
                        ((japanese) "report_nihon.txt" "report_日本.txt" "report-日本.txt")
                        ((japanese) "kan'i_kaigi.txt" "簡易_会議.txt" "簡易/会議.txt")
                        ((chinese) "report-zhongguo.txt" "report-中国.txt" "report-美国.txt")
                        ((chinese) "report_zhongguo.txt" "report_中国.txt" "report-中国.txt")
                        ((korean) "report-감사.txt" "report-감사.txt" "report-강사.txt")
                        ((korean) "report_감사.txt" "report_감사.txt" "report-감사.txt")))
          (let ((nucleo-completion-languages (car case)))
            (should (equal (nucleo-completion-tests--plain
                            (nucleo-completion-all-completions (cadr case) (cddr case)))
                           (list (nth 2 case))))))
        (let ((nucleo-completion-languages '(japanese)))
          (should (equal (nucleo-completion-tests--plain
                          (nucleo-completion-all-completions
                           "nihon_kaigi.txt"
                           '("日本_会議.txt.bak" "日本_会議人.txt" "日本_会議.txt")))
                         '("日本_会議.txt" "日本_会議人.txt" "日本_会議.txt.bak")))
          (should (member "日本_kaigi.txt"
                          (nucleo-completion-tests--plain
                           (nucleo-completion-all-completions
                            "nihon_kaigi.txt" '("日本_kaigi.txt"))))))))
    (dolist (case '(((japanese) "report-nihon.txt" "😀report-日本.txt")
                    ((chinese) "report-zhongguo.txt" "😀report-中国.txt")
                    ((korean) "report-감사.txt" "😀report-감사.txt")
                    ((japanese) "nihon_kaigi.txt" "😀日本_会議.txt")))
      (let* ((nucleo-completion-languages (car case))
             (highlighted (nucleo-completion-highlight (cadr case) (copy-sequence (nth 2 case)))))
        (should-not (get-text-property 0 'face highlighted))
        (cl-loop for index from 1 below (length highlighted)
                 do (should (get-text-property index 'face highlighted)))))
    (dolist (case '((nucleo-completion-migemo-regexp "report-nihon.txt" "report-日本.txt")
                    (nucleo-completion-migemo-regexp "kan'i_kaigi.txt" "簡易_会議.txt")
                    (nucleo-completion-pinyin-regexp "report-zhongguo.txt" "report-中国.txt")
                    (nucleo-completion-hangul-regexp "report-감사.txt" "report-감사.txt")))
      (should (string-match-p (funcall (car case) (cadr case)) (nth 2 case))))))

(ert-deftest nucleo-completion-native-language-filename-length-limits-test ()
  "Allow long filename affixes without lifting the reading length limit."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)
                    (fboundp 'nucleo-completion-migemo-matcher)))
  (let ((nucleo-completion-regexp-functions nil)
        (nucleo-completion-migemo-dictionary-files nil))
    (dolist (case '(((japanese) "nihon" "日本")
                    ((chinese) "zhongguo" "中国")))
      (let* ((nucleo-completion-languages (car case))
             (reading (cadr case))
             (suffix (concat "_" (make-string (- 255 (length reading) 5) ?x) ".txt"))
             (query (concat reading suffix))
             (candidate (concat (nth 2 case) suffix)))
        (should (= (length query) 255))
        (dolist (threshold '(1 100))
          (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
            (should (member candidate (nucleo-completion-tests--plain
                                       (nucleo-completion-all-completions query (list candidate)))))))))
    (should-not (nucleo-completion-migemo-matcher
                 (apply #'concat (make-list 7 "nihon")) nil))
    (should-not (nucleo-completion-language-matcher
                 'chinese (apply #'concat (make-list 5 "yinhang"))))
    (should-not (nucleo-completion-migemo-matcher
                 (concat "nihon_" (make-string 250 ?x)) nil))
    (should-not (nucleo-completion-language-matcher
                 'chinese (concat "zhongguo_" (make-string 247 ?x))))))

(ert-deftest nucleo-completion-native-language-input-normalization-test ()
  "Accept fullwidth reading input and keep candidate names and offsets."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-matcher)
                    (fboundp 'nucleo-completion-language-matcher)))
  (let ((nucleo-completion-regexp-functions nil)
        (nucleo-completion-migemo-dictionary-files nil))
    (dolist (threshold '(1 100))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (dolist (case '(((japanese) "ｋｅｉｊｉ" "軽自" "無関係")
                        ((japanese) "ｐａ－ｔｏ" "パートナー" "相棒")
                        ((japanese) "nihon－report" "日本-report.txt" "日本_report.txt")
                        ((japanese) "kaigi－２０２６" "会議-2026.org" "会議-2025.org")
                        ((japanese) "kan’i" "簡易" "案内")
                        ((chinese) "xi’an" "西安" "先")
                        ((chinese) "ｚｈｏｎｇ１ｇｕｏ２" "中国" "无关")
                        ((chinese) "lu：" "绿" "蓝")
                        ((korean) "ㄱㅅ＿ｒｅｐｏｒｔ" "감사_report.txt" "감사-report.txt")))
          (let ((nucleo-completion-languages (car case)))
            (should (equal (nucleo-completion-tests--plain
                            (nucleo-completion-all-completions (cadr case) (cddr case)))
                           (list (nth 2 case))))))
        (let ((nucleo-completion-languages '(japanese)))
          (should (equal (nucleo-completion-tests--plain
                          (nucleo-completion-all-completions
                           "nihon．txt" '("日本.txt.bak" "日本語.txt" "日本.txt")))
                         '("日本.txt" "日本語.txt" "日本.txt.bak"))))))
    (let* ((nucleo-completion-languages '(japanese))
           (highlighted (nucleo-completion-highlight
                         "nihon－report．txt" (copy-sequence "😀日本-report.txt"))))
      (should (equal (substring-no-properties highlighted) "😀日本-report.txt"))
      (should-not (get-text-property 0 'face highlighted))
      (cl-loop for index from 1 below (length highlighted)
               do (should (get-text-property index 'face highlighted))))
    (dolist (case '((nucleo-completion-migemo-regexp "ｋｅｉｊｉ" "軽自")
                    (nucleo-completion-pinyin-regexp "xi’an" "西安")
                    (nucleo-completion-hangul-regexp "ㄱㅅ．ｔｘｔ" "감사.txt")))
      (let ((regexp (funcall (car case) (cadr case))))
        (should (string-match-p regexp (nth 2 case)))))))

(ert-deftest nucleo-completion-native-language-filename-width-test ()
  "Match wide filename affixes while keeping the original candidate text."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-matcher)
                    (fboundp 'nucleo-completion-language-matcher)))
  (let ((nucleo-completion-regexp-functions nil)
        (nucleo-completion-migemo-dictionary-files nil)
        (completion-ignore-case nil))
    (dolist (threshold '(1 100))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (dolist (case '(((japanese) "nihon-report.txt" "日本－ｒｅｐｏｒｔ．ｔｘｔ" "日本－ｒｅｐｏｒｔ．ｏｒｇ")
                        ((japanese) "kaigi2026" "会議２０２６.txt" "会議２０２５.txt")
                        ((japanese) "2026-kaigi" "２０２６－会議.txt" "２０２５－会議.txt")
                        ((chinese) "zhongguo.txt" "中国．ｔｘｔ" "中国．ｏｒｇ")
                        ((chinese) "2026-zhongguo.txt" "２０２６－中国．ｔｘｔ" "２０２５－中国．ｔｘｔ")
                        ((korean) "ㄱㅅ_report.txt" "감사＿ｒｅｐｏｒｔ．ｔｘｔ" "감사＿ｒｅｐｏｒｔ．ｏｒｇ")
                        ((korean) "ㄱㅅ2026" "감사２０２６.txt" "감사２０２５.txt")))
          (let ((nucleo-completion-languages (car case)))
            (should (equal (nucleo-completion-tests--plain
                            (nucleo-completion-all-completions (cadr case) (cddr case)))
                           (list (nth 2 case))))))
        (let ((nucleo-completion-languages '(japanese))
              (candidate "日本－ＲＥＰＯＲＴ．ＴＸＴ"))
          (should-not (nucleo-completion-all-completions "nihon-report.txt" (list candidate)))
          (let ((completion-ignore-case t))
            (should (equal (nucleo-completion-tests--plain
                            (nucleo-completion-all-completions "nihon-report.txt" (list candidate)))
                           (list candidate)))))))
    (let* ((nucleo-completion-languages '(korean))
           (candidate "😀감사．ｔｘｔ")
           (highlighted (nucleo-completion-highlight "감사.txt" (copy-sequence candidate))))
      (should (equal (substring-no-properties highlighted) candidate))
      (should-not (get-text-property 0 'face highlighted))
      (cl-loop for index from 1 below (length highlighted)
               do (should (get-text-property index 'face highlighted))))
    (dolist (case '((nucleo-completion-migemo-regexp "nihon-report.txt" "日本－ｒｅｐｏｒｔ．ｔｘｔ")
                    (nucleo-completion-pinyin-regexp "2026-zhongguo.txt" "２０２６－中国．ｔｘｔ")
                    (nucleo-completion-hangul-regexp "ㄱㅅ_report.txt" "감사＿ｒｅｐｏｒｔ．ｔｘｔ")))
      (let ((regexp (funcall (car case) (cadr case))))
        (should (string-match-p regexp (nth 2 case)))))))

(ert-deftest nucleo-completion-native-korean-syllable-normalization-test ()
  "Match composed and decomposed completed syllables as the same reading."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)))
  (let ((nucleo-completion-languages '(korean))
        (nucleo-completion-regexp-functions nil)
        (composed "감사")
        (decomposed "감사")
        (mixed "감사"))
    (dolist (threshold '(1 100))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (dolist (query (list composed decomposed mixed))
          (dolist (spelling (list composed decomposed mixed))
            (let ((candidate (concat spelling ".txt")))
              (should (equal (nucleo-completion-tests--plain
                              (nucleo-completion-all-completions
                               query (list candidate "강사.txt")))
                             (list candidate)))
              (should (equal (nucleo-completion-tests--plain
                              (nucleo-completion-all-completions
                               (concat query "．txt") (list candidate "강사.txt")))
                             (list candidate))))))))
    (let* ((candidate (concat "😀" decomposed ".txt"))
           (highlighted (nucleo-completion-highlight
                         (concat composed ".txt") (copy-sequence candidate))))
      (should (equal (substring-no-properties highlighted) candidate))
      (should-not (get-text-property 0 'face highlighted))
      (cl-loop for index from 1 below (length highlighted)
               do (should (get-text-property index 'face highlighted))))
    (should (equal (nucleo-completion-try-completion
                    composed (list decomposed) nil (length composed))
                   (cons decomposed (length decomposed))))
    (dolist (query (list composed decomposed mixed))
      (let ((regexp (nucleo-completion-hangul-regexp (concat query ".txt"))))
        (dolist (spelling (list composed decomposed mixed))
          (should (string-match-p regexp (concat spelling ".txt"))))
        (should-not (string-match-p regexp "강사.txt"))))
    (should-not (nucleo-completion-language-matcher 'korean "ascii"))))

(ert-deftest nucleo-completion-native-korean-single-syllable-normalization-test ()
  "Allow canonical matching for a complete syllable at the default floor."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)))
  (let ((nucleo-completion-languages '(korean))
        (nucleo-completion-regexp-minimum-term-length 2)
        (nucleo-completion-regexp-functions nil))
    (dolist (threshold '(1 100))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions
                         "감" '("감.txt" "강.txt")))
                       '("감.txt")))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions "감" '("감.txt" "강.txt")))
                       '("감.txt")))
        (should-not (nucleo-completion-all-completions "ㄱ" '("감.txt")))))
    (let ((nucleo-completion-regexp-minimum-term-length 3))
      (should-not (nucleo-completion-all-completions "감" '("감.txt"))))
    (let* ((custom-calls 0)
           (nucleo-completion-regexp-functions
            (list (lambda (_query) (cl-incf custom-calls) "강")))
           (candidate "😀감.txt")
           (highlighted (nucleo-completion-highlight "감" (copy-sequence candidate))))
      (should (equal (substring-no-properties highlighted) candidate))
      (should-not (get-text-property 0 'face highlighted))
      (dolist (index '(1 2 3))
        (should (get-text-property index 'face highlighted)))
      (should-not (get-text-property 4 'face highlighted))
      (should (= custom-calls 0)))))

(ert-deftest nucleo-completion-native-language-real-file-completion-test ()
  "Expand attached affixes through the Emacs file completion table."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)))
  (let ((directory (make-temp-file "nucleo-language-files-" t))
        (nucleo-completion-regexp-functions nil))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (dolist (name '("日本-report.txt" "中国.txt" "감사.txt"
                          "日本_report-2026-11-19-final-v03.txt" "report-中国.txt"
                          "日本_会議.txt" "中国_会议.txt" "감사_회의.txt"
                          "감사_회의.txt"))
            (with-temp-file name))
          (dolist (case '(((japanese) "nihon-report" "日本-report.txt")
                          ((japanese) "nihon_report-2026-11-19-final-v03.txt" "日本_report-2026-11-19-final-v03.txt")
                          ((japanese) "nihon_kaigi.txt" "日本_会議.txt")
                          ((chinese) "report-zhongguo.txt" "report-中国.txt")
                          ((japanese) "nihon－report．ｔｘｔ" "日本-report.txt")
                          ((chinese) "zhongguo.txt" "中国.txt")
                          ((chinese) "zhongguo_huiyi.txt" "中国_会议.txt")
                          ((korean) "ㄱㅅ_ㅎㅇ.txt" "감사_회의.txt")
                          ((korean) "ㄱㅅ_ㅎㅇ.txt" "감사_회의.txt")
                          ((korean) "ㄱㅅ.txt" "감사.txt")
                          ((korean) "감사.txt" "감사.txt")))
            (let* ((nucleo-completion-languages (car case))
                   (query (cadr case))
                   (results (nucleo-completion-all-completions
                             query #'read-file-name-internal nil (length query)))
                   (names (cl-loop for tail = results then (cdr tail)
                                   while (consp tail)
                                   collect (substring-no-properties (car tail)))))
              (should (member (nth 2 case) names)))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-native-language-opens-original-wide-file-name-test ()
  "Keep the on-disk file name when completing narrow input."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-migemo-matcher)))
  (let ((directory (make-temp-file "nucleo-wide-file-" t))
        (nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (nucleo-completion-migemo-dictionary-files nil)
        (query "nihon-report.txt")
        (name "日本－ｒｅｐｏｒｔ．ｔｘｔ"))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (with-temp-file name (insert "original file"))
          (let ((completion (nucleo-completion-try-completion
                             query #'read-file-name-internal nil (length query))))
            (should (equal (car completion) name))
            (with-temp-buffer
              (insert-file-contents (car completion))
              (should (equal (buffer-string) "original file")))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-native-pinyin-literal-number-order-test ()
  "Prefer written numerals within the existing extension tiers."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)
                    (fboundp 'nucleo-completion-filename-match-priority)))
  (let ((nucleo-completion-languages '(chinese))
        (nucleo-completion-regexp-functions nil)
        (candidates '("中国2.txt.bak" "中国人.txt" "中国.txt" "中国2.txt"))
        (ordered '("中国2.txt" "中国.txt" "中国人.txt" "中国2.txt.bak")))
    (dolist (threshold '(1 100))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions "zhongguo2.txt" candidates))
                       ordered))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions
                         "zhongguo2.txt" '("中国.txt" "中国２．ｔｘｔ")))
                       '("中国２．ｔｘｔ" "中国.txt")))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions "zhongguo2" '("中国" "中国2")))
                       '("中国" "中国2")))))))

(ert-deftest nucleo-completion-native-pinyin-tones-and-literal-numerals-test ()
  "Tone constraints coexist with literal numbers in filenames."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)
                    (fboundp 'nucleo-completion-pinyin-regexp)))
  (let ((nucleo-completion-languages '(chinese))
        (nucleo-completion-regexp-functions nil))
    (dolist (threshold '(1 100))
      (let ((nucleo-completion--native-regexp-minimum-candidates threshold))
        (dolist (query '("zhongguo" "zhōngguó" "zhong1guo2"))
          (should (member "中国" (nucleo-completion-tests--plain
                                (nucleo-completion-all-completions query '("中国" "无关"))))))
        ;; 中 has both first- and fourth-tone readings in pinyin data.
        (dolist (query '("zhong3guo2" "zhǒngguó" "zhong1guo3"))
          (should-not (nucleo-completion-all-completions query '("中国"))))
        (dolist (case '(("zhongguo2026" "中国2026")
                        ("zhong1guo2-2026" "中国-2026")
                        ("zhong1guo2.txt" "中国.txt")
                        ("zhongguo2" "中国2") ("zhongguo2" "中国")))
          (should (member (cadr case) (nucleo-completion-tests--plain
                                      (nucleo-completion-all-completions (car case) (list (cadr case)))))))))
    (dolist (case '(("zhōngguó" "中国") ("zhong1guo2" "中国")
                    ("zhongguo2026" "中国2026") ("zhongguo2" "中国2")))
      (let ((regexp (nucleo-completion-pinyin-regexp (car case))))
        (should (and (stringp regexp) (string-match-p regexp (cadr case))))))
    (should-not (string-match-p (nucleo-completion-pinyin-regexp "zhong3guo2") "中国"))))

(ert-deftest nucleo-completion-native-case-folded-language-scan-test ()
  "The large-list native scan agrees with Emacs case-folded Lisp matching."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-candidates-with-options)
                    (fboundp 'nucleo-completion-migemo-matcher)))
  (let* ((nucleo-completion-languages '(japanese))
         (nucleo-completion-regexp-functions nil)
         (nucleo-completion-migemo-dictionary-files nil)
         (completion-ignore-case t)
         (table (append '("日本Ä" "日本ä" "日本B" "米国Ä")
                        (make-list 4092 "無関係")))
         (query "nihon ä")
         (fallback (let ((nucleo-completion--native-regexp-minimum-candidates
                          (1+ (length table))))
                     (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions query table))))
         (native (cl-letf (((symbol-function
                             'nucleo-completion--merge-regexp-only-matches)
                            (lambda (&rest _) (error "Unexpected Lisp merge"))))
                   (nucleo-completion-tests--plain
                    (nucleo-completion-all-completions query table)))))
    (should (member "日本Ä" fallback))
    (should (member "日本ä" fallback))
    (should-not (member "日本B" fallback))
    (should (equal native fallback))
    (with-temp-buffer
      (let ((case-table (copy-case-table (standard-case-table)))
            (nucleo-completion--native-regexp-minimum-candidates 1))
        (set-case-syntax-pair #x2603 ?q case-table)
        (set-case-table case-table)
        (cl-letf (((symbol-function 'nucleo-completion--merge-regexp-only-matches)
                   (lambda (&rest _) (error "Unexpected Lisp merge"))))
          (should (equal (nucleo-completion-tests--plain
                          (nucleo-completion-all-completions
                           "nihon q" '("日本☃" "日本B" "米国☃")))
                         '("日本☃"))))))))

(ert-deftest nucleo-completion-native-language-non-unicode-offsets-test ()
  "Keep non-Unicode candidate boundaries and lazy highlight offsets."
  (skip-unless (and (nucleo-completion--module-ready-p)
                    (fboundp 'nucleo-completion-language-matcher)))
  (let* ((nucleo-completion-languages '(chinese))
         (nucleo-completion-regexp-functions nil)
         (completion-lazy-hilit t)
         (completion-lazy-hilit-fn nil)
         (tofu (string #x200001))
         (candidate (concat tofu "銀行" tofu "銀行" tofu))
         (interrupted-word (concat "銀" tofu "行")))
    (should (equal (nucleo-completion-tests--plain
                    (nucleo-completion-all-completions
                     "yinhang" (list candidate interrupted-word)))
                   (list candidate)))
    (garbage-collect)
    (let ((highlighted (funcall completion-lazy-hilit-fn
                                (copy-sequence candidate))))
      (dolist (i '(1 2 4 5))
        (should (get-text-property i 'face highlighted)))
      (dolist (i '(0 3 6))
        (should-not (get-text-property i 'face highlighted))))))

(ert-deftest nucleo-completion-native-language-lazy-priority-test ()
  (skip-unless (and (fboundp 'nucleo-completion-migemo-regexp)
                    (nucleo-completion--module-ready-p)))
  (let ((nucleo-completion--native-regexp-minimum-candidates 1)
        (nucleo-completion-languages '(japanese))
        (nucleo-completion-regexp-functions nil)
        (completion-lazy-hilit t)
        (nucleo-completion-highlight-score-bands t)
        (nucleo-completion-max-highlighted-completions 10))
    (dolist (priority '(before after))
      (let* ((nucleo-completion-regexp-only-match-priority priority)
             (all (nucleo-completion-all-completions
                   "nihon" '("nihon" "日本")))
             (language-match (cl-find "日本" all :test #'equal))
             (highlighted (funcall completion-lazy-hilit-fn
                                   (copy-sequence language-match))))
        (should (equal (nucleo-completion-tests--plain all)
                       (if (eq priority 'before)
                           '("日本" "nihon")
                         '("nihon" "日本"))))
        (should (nucleo-completion--candidate-score language-match))
        (should (nucleo-completion-tests--high-score-face-p
                 (get-text-property 0 'face highlighted)))
        (should (memq 'completions-common-part
                      (ensure-list (get-text-property 0 'face highlighted))))))))

(ert-deftest nucleo-completion-regexp-function-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (pcase term
                   ("nihon" "日本")
                   ("go" "語")))))
        (completion-ignore-case nil))
    (should (equal (nucleo-completion-tests--plain
                    (nucleo-completion-all-completions
                     "nihon" '("日本語" "nihon-go" "英語")))
                   '("日本語" "nihon-go")))
    (should (equal (nucleo-completion-tests--plain
                    (nucleo-completion-all-completions
                     "nihon go" '("日本語" "nihon-go" "英語" "日本史")))
                   '("日本語" "nihon-go")))))

(ert-deftest nucleo-completion-try-regexp-function-test ()
  (let* ((completion-styles '(nucleo))
         (nucleo-completion-regexp-functions
          (list (lambda (term)
                  (when (string= term "nihon")
                    "日本"))))
         (table '("日本語" "nihon-go"))
         (md (completion-metadata "nihon" table nil)))
    (should (equal (completion-try-completion "nihon" table nil 5 md)
                   '("nihon" . 5))))
  (let* ((completion-styles '(nucleo))
         (nucleo-completion-regexp-functions
          (list (lambda (term)
                  (when (string= term "nihon")
                    "日本"))))
         (table '("日本語"))
         (md (completion-metadata "nihon" table nil)))
    (should (equal (completion-try-completion "nihon" table nil 5 md)
                   '("日本語" . 3)))))

(ert-deftest nucleo-completion-regexp-function-list-and-invalid-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (pcase term
                   ("jp" '("日本" "["))
                   ("lang" '("語" nil 42)))))))
    (should (equal (nucleo-completion--regexp-function-regexps "jp")
                   '("日本")))
    (should (equal (nucleo-completion-tests--plain
                    (nucleo-completion-all-completions
                     "jp lang" '("日本語" "日本史" "英語" "jp-lang")))
                   '("日本語" "jp-lang")))))

(ert-deftest nucleo-completion-regexp-function-empty-regexp-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (_term) ""))))
    (should-not (nucleo-completion--regexp-function-regexps "zz"))
    (should-not (nucleo-completion-all-completions
                 "zz" '("foo" "bar") nil nil))))

(ert-deftest nucleo-completion-regexp-function-error-warning-test ()
  (let ((expander (lambda (_term)
                    (error "Regexp backend failed"))))
    (let ((nucleo-completion-regexp-functions (list expander))
          (nucleo-completion-report-regexp-function-errors nil)
          (nucleo-completion--regexp-function-error-warnings nil))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (&rest _)
                   (error "Regexp warning should be disabled"))))
        (should-not (nucleo-completion--regexp-function-regexps "fail"))))
    (let ((nucleo-completion-regexp-functions (list expander))
          (nucleo-completion-report-regexp-function-errors t)
          (nucleo-completion--regexp-function-error-warnings nil)
          warnings)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (type message &optional level buffer-name)
                   (push (list type message level buffer-name) warnings))))
        (should-not (nucleo-completion--regexp-function-regexps "fail"))
        (should-not (nucleo-completion--regexp-function-regexps "again"))
        (should (= (length warnings) 1))
        (should (eq (caar warnings) 'nucleo-completion))
        (should (string-match-p "Regexp backend failed"
                                (cadar warnings)))))))

(ert-deftest nucleo-completion-regexp-functions-skip-short-terms-test ()
  (let ((nucleo-completion-tests--regexp-calls 0)
        (nucleo-completion-regexp-minimum-term-length 2)
        (nucleo-completion-regexp-functions
         (list (lambda (_term)
                 (setq nucleo-completion-tests--regexp-calls
                       (1+ nucleo-completion-tests--regexp-calls))
                 "日本"))))
    (should-not (nucleo-completion--regexp-function-regexps "n"))
    (should (= nucleo-completion-tests--regexp-calls 0))
    (should (equal (nucleo-completion--regexp-function-regexps "ni")
                   '("日本")))
    (should (= nucleo-completion-tests--regexp-calls 1)))
  (let ((nucleo-completion-tests--regexp-calls 0)
        (nucleo-completion-regexp-minimum-term-length 1)
        (nucleo-completion-regexp-functions
         (list (lambda (_term)
                 (setq nucleo-completion-tests--regexp-calls
                       (1+ nucleo-completion-tests--regexp-calls))
                 "日本"))))
    (should (equal (nucleo-completion--regexp-function-regexps "n")
                   '("日本")))
    (should (= nucleo-completion-tests--regexp-calls 1))))

(ert-deftest nucleo-completion-expanded-regexp-skips-terms-without-functions-test ()
  (let ((nucleo-completion-regexp-functions nil))
    (cl-letf (((symbol-function 'nucleo-completion--terms)
               (lambda (_pattern)
                 (error "No regexp functions means no term expansion"))))
      (should-not (nucleo-completion--expanded-regexp-p "nihon")))))

(ert-deftest nucleo-completion-regexp-functions-cached-per-completion-test ()
  (let ((nucleo-completion-tests--regexp-calls 0)
        (nucleo-completion-max-highlighted-completions 10)
        (nucleo-completion-regexp-functions
         (list #'nucleo-completion-tests--nihon-regexp)))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions
                       "nihon" '("日本語" "nihon-go" "英語")))
                     '("日本語" "nihon-go")))
      (should (= nucleo-completion-tests--regexp-calls 1)))))

(ert-deftest nucleo-completion-regexp-functions-not-cached-between-completions-test ()
  (let ((nucleo-completion-tests--regexp-calls 0)
        (nucleo-completion-regexp-functions
         (list #'nucleo-completion-tests--nihon-regexp)))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () nil)))
      (nucleo-completion-all-completions
       "nihon" '("日本語" "nihon-go" "英語"))
      (nucleo-completion-all-completions
       "nihon" '("日本語" "nihon-go" "英語"))
      (should (= nucleo-completion-tests--regexp-calls 2)))))

(ert-deftest nucleo-completion-regexp-functions-buffer-local-disable-test ()
  (let ((nucleo-completion-regexp-functions
         (list (lambda (term)
                 (when (string= term "nihon")
                   "日本"))))
        (candidates '("日本語" "nihon-go" "英語")))
    (should (equal (nucleo-completion-tests--plain
                    (nucleo-completion-all-completions "nihon" candidates))
                   '("日本語" "nihon-go")))
    (with-temp-buffer
      (setq-local nucleo-completion-regexp-functions nil)
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions "nihon" candidates))
                     '("nihon-go"))))))

(ert-deftest nucleo-completion-native-language-case-and-pinyin-boundaries-test ()
  (skip-unless (and (fboundp 'nucleo-completion-migemo-regexp)
                    (fboundp 'nucleo-completion-pinyin-regexp)))
  (let ((nucleo-completion-languages '(japanese chinese))
        (nucleo-completion-regexp-functions nil))
    (dolist (needle '("FOO" "FOo"))
      (let ((completion-ignore-case nil))
        (should-not (member "foo" (nucleo-completion-tests--plain
                                   (nucleo-completion-all-completions needle '("foo"))))))
      (let ((completion-ignore-case t))
        (should (member "foo" (nucleo-completion-tests--plain
                               (nucleo-completion-all-completions needle '("foo")))))))
    (dolist (needle '("NIHON" "Nihon"))
      (should (member "日本" (nucleo-completion-tests--plain
                             (nucleo-completion-all-completions needle '("日本"))))))
    (dolist (case '(("lv" "绿") ("lü" "绿") ("LÜ" "绿") ("lu:" "绿")
                    ("nv" "女") ("nü" "女") ("NU:" "女")
                    ("xi'an" "西安") ("xian" "西安") ("xian" "先")))
      (let ((regexp (nucleo-completion-pinyin-regexp (car case))))
        (should (and (stringp regexp) (string-match-p regexp (cadr case))))))
    (let ((nucleo-completion-languages '(chinese)))
      (dolist (case '(("lü" "绿") ("lv" "绿") ("lu:" "绿")
                      ("nü" "女") ("nv" "女") ("nu:" "女")))
        (should (equal (nucleo-completion-tests--plain
                        (nucleo-completion-all-completions
                         (car case) (list (cadr case) "unrelated")))
                       (list (cadr case)))))
      (should (equal (nucleo-completion-tests--plain
                      (nucleo-completion-all-completions "xi'an" '("西安" "先")))
                     '("西安"))))
    (should-not (string-match-p (nucleo-completion-pinyin-regexp "xi'an") "先"))
    (dolist (needle '("'xian" "xian'" "xi''an"))
      (should (member (nucleo-completion-pinyin-regexp needle) '(nil ""))))))

(provide 'nucleo-completion-language-tests)
;;; nucleo-completion-language-tests.el ends here
