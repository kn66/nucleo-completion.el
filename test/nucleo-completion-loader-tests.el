;;; nucleo-completion-loader-tests.el --- Module discovery and loading tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)

(ert-deftest nucleo-completion-platform-triples-test ()
  (let ((system-type 'gnu/linux)
        (system-configuration "x86_64-pc-linux-gnu"))
    (should (equal (nucleo-completion--platform-triples)
                   '("x86_64-unknown-linux-gnu"
                     "x86_64-unknown-linux-musl"))))
  (let ((system-type 'gnu/linux)
        (system-configuration "aarch64-unknown-linux-gnu"))
    (should (equal (nucleo-completion--platform-triples)
                   '("aarch64-unknown-linux-gnu"
                     "aarch64-unknown-linux-musl"))))
  (let ((system-type 'darwin)
        (system-configuration "aarch64-apple-darwin"))
    (should (equal (nucleo-completion--platform-triples)
                   '("aarch64-apple-darwin"))))
  (let ((system-type 'darwin)
        (system-configuration "arm64-apple-darwin23.0.0"))
    (should (equal (nucleo-completion--platform-triples)
                   '("aarch64-apple-darwin"))))
  (let ((system-type 'windows-nt)
        (system-configuration "amd64-pc-windows-msvc"))
    (should (equal (nucleo-completion--platform-triples)
                   '("x86_64-pc-windows-msvc"
                     "x86_64-pc-windows-gnu"))))
  (let ((system-type 'windows-nt)
        (system-configuration "x86_64-w64-mingw32"))
    (should (equal (nucleo-completion--platform-triples)
                   '("x86_64-pc-windows-gnu"
                     "x86_64-pc-windows-msvc")))))

(ert-deftest nucleo-completion-unsupported-cpu-test ()
  "An unsupported CPU must not select a bundled or downloadable module."
  (dolist (platform '((gnu/linux "riscv64-unknown-linux-gnu")
                      (darwin "powerpc-apple-darwin")
                      (windows-nt "i686-w64-mingw32")
                      (windows-nt "arm64ec-pc-windows-msvc")))
    (let ((system-type (car platform))
          (system-configuration (cadr platform)))
      (ert-info (system-configuration)
        (should-not (nucleo-completion--platform-triples))
        (should-not (nucleo-completion--module-install-triple))))))

(ert-deftest nucleo-completion-module-candidates-test ()
  (let* ((nucleo-completion--directory "/tmp/nucleo-completion/")
         (nucleo-completion-module-directory "/tmp/nucleo-modules/")
         (nucleo-completion-required-module-version "9.8.7")
         (system-type 'gnu/linux)
         (system-configuration "x86_64-pc-linux-gnu")
         (candidates (nucleo-completion--module-candidates)))
    (should (member (expand-file-name
                     "v9.8.7/x86_64-unknown-linux-gnu/libnucleo_completion_module.so"
                     nucleo-completion-module-directory)
                    candidates))
    (should (member (expand-file-name
                     "bin/x86_64-unknown-linux-gnu/libnucleo_completion_module.so"
                     nucleo-completion--directory)
                    candidates))
    (should (member (expand-file-name
                     "bin/x86_64-unknown-linux-musl/libnucleo_completion_module.so"
                     nucleo-completion--directory)
                    candidates))
    (should (member (expand-file-name
                     "target/release/libnucleo_completion_module.so"
                     nucleo-completion--directory)
                    candidates))
    (should (member (expand-file-name
                     "target/debug/libnucleo_completion_module.so"
                     nucleo-completion--directory)
                    candidates))))

(ert-deftest nucleo-completion-module-candidates-load-path-test ()
  (skip-unless (bound-and-true-p module-file-suffix))
  (let* ((dir (make-temp-file "nucleo-load-path-" t))
         (load-path (cons dir load-path))
         (file (expand-file-name
                (concat "nucleo-completion-module" module-file-suffix) dir)))
    (unwind-protect
        (progn
          (with-temp-file file)
          (should (member file (nucleo-completion--module-candidates))))
      (delete-directory dir t))))

(ert-deftest nucleo-completion-module-candidates-prefers-versioned-paths-test ()
  (let* ((nucleo-completion--directory "/tmp/nucleo-completion/")
         (nucleo-completion-module-directory "/tmp/nucleo-modules/")
         (nucleo-completion-required-module-version "9.8.7")
         (system-type 'gnu/linux)
         (system-configuration "x86_64-pc-linux-gnu")
         (versioned
          (expand-file-name
           "v9.8.7/x86_64-unknown-linux-gnu/libnucleo_completion_module.so"
           nucleo-completion-module-directory))
         (target
          (expand-file-name
           "target/release/libnucleo_completion_module.so"
           nucleo-completion--directory))
         (generic "/tmp/old-load-path/libnucleo_completion_module.so"))
    (cl-letf (((symbol-function 'locate-library)
               (lambda (_library &rest _args)
                 generic)))
      (let ((candidates (nucleo-completion--module-candidates)))
        (should (< (cl-position versioned candidates :test #'equal)
                   (cl-position generic candidates :test #'equal)))
        (should (< (cl-position target candidates :test #'equal)
                   (cl-position generic candidates :test #'equal)))))))

(ert-deftest nucleo-completion-module-install-triple-test ()
  (let ((system-type 'windows-nt)
        (system-configuration "x86_64-w64-mingw32"))
    (should (equal (nucleo-completion--module-install-triple)
                   "x86_64-pc-windows-msvc")))
  (let ((system-type 'gnu/linux)
        (system-configuration "aarch64-unknown-linux-gnu"))
    (should-not (nucleo-completion--module-install-triple))))

(ert-deftest nucleo-completion-module-release-directory-name-test ()
  (let ((nucleo-completion-module-release-tag nil)
        (nucleo-completion-required-module-version "9.8.7"))
    (should (equal (nucleo-completion--module-release-directory-name)
                   "v9.8.7")))
  (let ((nucleo-completion-module-release-tag 'latest)
        (nucleo-completion-required-module-version "9.8.7"))
    (should (equal (nucleo-completion--module-release-directory-name)
                   "latest")))
  (let ((nucleo-completion-module-release-tag "v1.2.3")
        (nucleo-completion-required-module-version "9.8.7"))
    (should (equal (nucleo-completion--module-release-directory-name)
                   "v1.2.3"))))

(ert-deftest nucleo-completion-stale-installed-module-directories-test ()
  (let* ((root (make-temp-file "nucleo-completion-test-" t))
         (nucleo-completion-module-directory
          (expand-file-name "modules" root))
         (nucleo-completion-required-module-version "9.8.7")
         (system-type 'gnu/linux)
         (system-configuration "x86_64-pc-linux-gnu")
         (library "libnucleo_completion_module.so")
         (current-dir
          (expand-file-name
           "v9.8.7/x86_64-unknown-linux-gnu"
           nucleo-completion-module-directory))
         (old-dir
          (expand-file-name
           "v9.8.6/x86_64-unknown-linux-gnu"
           nucleo-completion-module-directory))
         (latest-dir
          (expand-file-name
           "latest/x86_64-unknown-linux-gnu"
           nucleo-completion-module-directory)))
    (unwind-protect
        (progn
          (dolist (dir (list current-dir old-dir latest-dir))
            (make-directory dir t)
            (with-temp-file (expand-file-name library dir)
              (insert "module")))
          (let* ((digest (secure-hash 'sha256 "module"))
                 (selected (concat "libnucleo_completion_module-" digest ".so")))
            (rename-file (expand-file-name library old-dir)
                         (expand-file-name selected old-dir))
            (with-temp-file (expand-file-name "current" old-dir)
              (insert digest "\n")))
          (let ((dirs (nucleo-completion--stale-installed-module-directories)))
            (should (member old-dir dirs))
            (should (member latest-dir dirs))
            (should-not (member current-dir dirs))))
      (delete-directory root t))))

(ert-deftest nucleo-completion-module-selector-falls-back-to-legacy-test ()
  (let* ((directory (make-temp-file "nucleo-selector-test-" t))
         (library "libnucleo_completion_module.so")
         (legacy (expand-file-name library directory))
         (selector (expand-file-name "current" directory)))
    (unwind-protect
        (progn
          (with-temp-file legacy (insert "legacy"))
          (dolist (contents (list nil "bad\n" (concat (make-string 64 ?a) "\n")
                                  (concat (make-string 64 ?A) "\n")))
            (if contents (with-temp-file selector (insert contents))
              (when (file-exists-p selector) (delete-file selector)))
            (should (equal (nucleo-completion--module-file-in-directory directory library)
                           legacy))))
      (delete-directory directory t))))

(ert-deftest nucleo-completion-no-dynamic-module-support-test ()
  (let ((nucleo-completion-module-load-errors 'stale))
    (cl-letf (((symbol-function 'nucleo-completion--dynamic-modules-supported-p)
               (lambda () nil))
              ((symbol-function 'module-load)
               (lambda (_file)
                 (error "Module-load must not be called"))))
      (should-not (nucleo-completion--module-candidates))
      (nucleo-completion--load-module)
      (should (equal nucleo-completion-module-load-errors 'stale)))))

(ert-deftest nucleo-completion-explicit-module-file-test ()
  (skip-unless (nucleo-completion--dynamic-modules-supported-p))
  (let ((nucleo-completion-module-file "~/build/nucleo.so")
        (nucleo-completion-module-install-policy 'prompt)
        (nucleo-completion--module-install-prompted nil))
    (should (equal (nucleo-completion--module-candidates)
                   (list (expand-file-name "~/build/nucleo.so"))))
    (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) #'ignore)
              ((symbol-function 'nucleo-completion--module-install-triple)
               (lambda () "x86_64-unknown-linux-gnu"))
              ((symbol-function 'nucleo-completion-install-module)
               (lambda (&rest _) (ert-fail "Unexpected installation"))))
      (let ((noninteractive nil))
        (nucleo-completion--maybe-prompt-module-install))
      (should-not nucleo-completion--module-install-prompted))))

(ert-deftest nucleo-completion-explicit-module-file-failure-test ()
  (skip-unless (nucleo-completion--dynamic-modules-supported-p))
  (let ((nucleo-completion-module-load-errors nil)
        (nucleo-completion-report-module-load-errors nil)
        (original-featurep (symbol-function 'featurep))
        report)
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &optional subfeature)
                 (unless (eq feature 'nucleo-completion-module)
                   (funcall original-featurep feature subfeature))))
              ((symbol-function 'message)
               (lambda (&rest args) (setq report (apply #'format args)))))
      (let ((invalid (make-temp-file "nucleo-invalid-" nil ".so")))
        (unwind-protect
            (dolist (nucleo-completion-module-file
                     (list invalid (concat invalid ".missing")))
              (setq report nil)
              (nucleo-completion--load-module)
              (should (equal (mapcar #'car nucleo-completion-module-load-errors)
                             (list nucleo-completion-module-file)))
              (should (string-search nucleo-completion-module-file report)))
          (delete-file invalid))))))

(ert-deftest nucleo-completion-module-load-errors-test ()
  (let ((nucleo-completion-module-load-errors 'stale)
        (nucleo-completion-report-module-load-errors nil)
        (original-featurep (symbol-function 'featurep)))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &optional subfeature)
                 (if (eq feature 'nucleo-completion-module)
                     nil
                   (funcall original-featurep feature subfeature))))
              ((symbol-function 'nucleo-completion--module-candidates)
               (lambda () '("/tmp/nucleo-a.so" "/tmp/nucleo-b.so")))
              ((symbol-function 'file-readable-p)
               (lambda (_file) t))
              ((symbol-function 'module-load)
               (lambda (file)
                 (error "Cannot load %s" file))))
      (nucleo-completion--load-module)
      (should (equal nucleo-completion-module-load-errors
                     '(("/tmp/nucleo-a.so" . "Cannot load /tmp/nucleo-a.so")
                       ("/tmp/nucleo-b.so" . "Cannot load /tmp/nucleo-b.so")))))))

(ert-deftest nucleo-completion-load-module-warns-stale-installed-module-test ()
  (let* ((root (make-temp-file "nucleo-completion-test-" t))
         (nucleo-completion-module-directory
          (expand-file-name "modules" root))
         (nucleo-completion-required-module-version "9.8.7")
         (nucleo-completion--loaded-module-file nil)
         (nucleo-completion--stale-module-warning-shown nil)
         (nucleo-completion--module-version-warning-shown nil)
         (old-file
          (expand-file-name
           "v9.8.6/x86_64-unknown-linux-gnu/libnucleo_completion_module.so"
           nucleo-completion-module-directory))
         warnings
         (original-featurep (symbol-function 'featurep)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory old-file) t)
          (with-temp-file old-file
            (insert "module"))
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feature &optional subfeature)
                       (if (eq feature 'nucleo-completion-module)
                           nil
                         (funcall original-featurep feature subfeature))))
                    ((symbol-function 'nucleo-completion--module-candidates)
                     (lambda () (list old-file)))
                    ((symbol-function 'module-load)
                     (lambda (_file) t))
                    ((symbol-function 'nucleo-completion-module-version)
                     (lambda () "9.8.7"))
                    ((symbol-function 'display-warning)
                     (lambda (type message &optional level buffer-name)
                       (push (list type message level buffer-name) warnings))))
            (nucleo-completion--load-module)
            (should (equal nucleo-completion--loaded-module-file old-file))
            (should (cl-some
                     (lambda (warning)
                       (string-match-p "expects module release v9.8.7"
                                       (cadr warning)))
                     warnings))))
      (delete-directory root t))))

(ert-deftest nucleo-completion-requires-bundle-module-api-test ()
  (cl-letf (((symbol-function 'nucleo-completion-candidates)
             (lambda (_needle _candidates _ignore-case _by-length
                              _alphabetically _limit)
               nil)))
    (should-error
     (nucleo-completion--call-module "fb" '("fb") nil 0 nil)
     :type 'wrong-number-of-arguments)))

(ert-deftest nucleo-completion-module-ready-checks-version-test ()
  (let ((nucleo-completion-required-module-version "9.8.7")
        (nucleo-completion--module-version-warning-shown nil)
        warnings)
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _) nil))
              ((symbol-function 'nucleo-completion-module-version)
               (lambda () "9.8.6"))
              ((symbol-function 'display-warning)
               (lambda (type message &optional level buffer-name)
                 (push (list type message level buffer-name) warnings))))
      (should-not (nucleo-completion--module-ready-p))
      (should (= (length warnings) 1))
      (should (string-match-p "expects 9.8.7" (cadar warnings)))
      (should-not (nucleo-completion--module-ready-p))
      (should (= (length warnings) 1))))
  (let ((nucleo-completion-required-module-version "9.8.7")
        (nucleo-completion--module-version-warning-shown nil))
    (cl-letf (((symbol-function 'nucleo-completion-candidates)
               (lambda (&rest _) nil))
              ((symbol-function 'nucleo-completion-module-version)
               (lambda () "9.8.7"))
              ((symbol-function 'display-warning)
               (lambda (&rest _)
                 (error "Compatible module must not warn"))))
      (should (nucleo-completion--module-ready-p)))))

(provide 'nucleo-completion-loader-tests)
;;; nucleo-completion-loader-tests.el ends here
