;;; nucleo-completion-install-tests.el --- Module installation tests  -*- lexical-binding: t -*-

(require 'nucleo-completion-test-helper)
(require 'nucleo-completion-install)

(ert-deftest nucleo-completion-module-asset-url-test ()
  (let ((system-type 'gnu/linux)
        (nucleo-completion-module-release-repository "example/repo")
        (nucleo-completion-module-release-tag nil)
        (nucleo-completion-required-module-version "9.8.7"))
    (should (equal
             (nucleo-completion--module-asset-url
              "x86_64-unknown-linux-gnu")
             "https://github.com/example/repo/releases/download/v9.8.7/nucleo-completion-module-x86_64-unknown-linux-gnu.so"))
    (should (equal
             (nucleo-completion--module-asset-url
              "x86_64-unknown-linux-gnu" t)
             "https://github.com/example/repo/releases/download/v9.8.7/nucleo-completion-module-x86_64-unknown-linux-gnu.so.sha256")))
  (let ((system-type 'gnu/linux)
        (nucleo-completion-module-release-repository "example/repo")
        (nucleo-completion-module-release-tag 'latest))
    (should (equal
             (nucleo-completion--module-asset-url
              "x86_64-unknown-linux-gnu")
             "https://github.com/example/repo/releases/latest/download/nucleo-completion-module-x86_64-unknown-linux-gnu.so")))
  (let ((system-type 'gnu/linux)
        (nucleo-completion-module-release-repository "example/repo")
        (nucleo-completion-module-release-tag "latest"))
    (should (equal
             (nucleo-completion--module-asset-url
              "x86_64-unknown-linux-gnu")
             "https://github.com/example/repo/releases/download/latest/nucleo-completion-module-x86_64-unknown-linux-gnu.so")))
  (let ((system-type 'darwin)
        (nucleo-completion-module-release-repository "example/repo")
        (nucleo-completion-module-release-tag "v1.2.3"))
    (should (equal
             (nucleo-completion--module-asset-url
              "aarch64-apple-darwin")
             "https://github.com/example/repo/releases/download/v1.2.3/nucleo-completion-module-aarch64-apple-darwin.dylib"))))

(ert-deftest nucleo-completion-sha256-preserves-match-data-test ()
  (let* ((digest (secure-hash 'sha256 "module"))
         (file (make-temp-file "nucleo-checksum-" nil nil (upcase digest))))
    (unwind-protect
        (progn
          (string-match "mod\\(ule\\)" "module")
          (let* ((before (match-data))
                 (result (nucleo-completion--sha256-from-file file)))
            (should (equal (match-data) before))
            (should (equal result digest))))
      (delete-file file))))

(ert-deftest nucleo-completion-download-file-reports-http-error-test ()
  (let ((buffer (generate-new-buffer " *nucleo-completion-http-error*"))
        (destination (make-temp-file "nucleo-completion-download-")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq-local url-http-response-status 404)
            (insert "Not found"))
          (cl-letf (((symbol-function 'url-retrieve-synchronously)
                     (lambda (_url &rest _args)
                       buffer)))
            (should-error
             (nucleo-completion--download-file
              "https://example.invalid/missing.sha256" destination)
             :type 'error)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (when (file-exists-p destination)
        (delete-file destination)))))

(ert-deftest nucleo-completion-install-module-downloads-and-verifies-test ()
  (let* ((root (make-temp-file "nucleo-completion-test-" t))
         (nucleo-completion-module-directory
          (expand-file-name "modules" root))
         (system-type 'gnu/linux)
         (system-configuration "x86_64-pc-linux-gnu")
         (payload "module contents")
         loaded
         (original-featurep (symbol-function 'featurep))
         downloads)
    (unwind-protect
        (cl-letf (((symbol-function 'nucleo-completion--download-file)
                   (lambda (url file)
                     (push url downloads)
                     (with-temp-file file
                       (insert
                        (if (string-suffix-p ".sha256" url)
                            (concat (secure-hash 'sha256 payload) "  asset\n")
                          payload)))))
                  ((symbol-function 'nucleo-completion--dynamic-modules-supported-p)
                   (lambda () t))
                  ((symbol-function 'nucleo-completion--load-module)
                   (lambda ()
                     (setq loaded t)))
                  ((symbol-function 'nucleo-completion--module-ready-p)
                   (lambda () loaded))
                  ((symbol-function 'featurep)
                   (lambda (feature &optional subfeature)
                     (and (not (eq feature 'nucleo-completion-module))
                          (funcall original-featurep feature subfeature))))
                  ((symbol-function 'yes-or-no-p)
                   (lambda (_prompt)
                     (error "Install test should not prompt"))))
          (let ((destination (nucleo-completion-install-module nil t)))
            (should (equal (file-name-nondirectory destination)
                           (concat "libnucleo_completion_module-"
                                   (secure-hash 'sha256 payload) ".so")))
            (should (equal (with-temp-buffer
                             (insert-file-contents destination)
                             (buffer-string))
                           payload))
            (should (= (length downloads) 2))))
      (delete-directory root t))))

(ert-deftest nucleo-completion-install-module-updates-loaded-module-for-restart-test ()
  (let* ((root (make-temp-file "nucleo-completion-test-" t))
         (nucleo-completion-module-directory
          (expand-file-name "modules" root))
         (nucleo-completion-required-module-version "9.8.7")
         (system-type 'gnu/linux)
         (system-configuration "x86_64-pc-linux-gnu")
         (payload "new module contents")
         (directory
          (expand-file-name
           "v9.8.7/x86_64-unknown-linux-gnu"
           nucleo-completion-module-directory))
         (old-destination
          (expand-file-name "libnucleo_completion_module.so" directory))
         (destination
          (expand-file-name (concat "libnucleo_completion_module-"
                                    (secure-hash 'sha256 payload) ".so") directory))
         (original-featurep (symbol-function 'featurep))
         downloads
         messages)
    (unwind-protect
        (progn
          (make-directory directory t)
          (with-temp-file old-destination
            (insert "old module contents"))
          (cl-letf (((symbol-function 'nucleo-completion--download-file)
                     (lambda (url file)
                       (push url downloads)
                       (with-temp-file file
                         (insert
                          (if (string-suffix-p ".sha256" url)
                              (concat (secure-hash 'sha256 payload) "  asset\n")
                            payload)))))
                    ((symbol-function 'nucleo-completion--dynamic-modules-supported-p)
                     (lambda () t))
                    ((symbol-function 'nucleo-completion--load-module)
                     (lambda ()
                       (error "Loaded module should not be reloaded")))
                    ((symbol-function 'featurep)
                     (lambda (feature &optional subfeature)
                       (or (eq feature 'nucleo-completion-module)
                           (funcall original-featurep feature subfeature))))
                    ((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages))))
            (should (equal (nucleo-completion-install-module t t)
                           destination))
            (should (equal (with-temp-buffer
                             (insert-file-contents destination)
                             (buffer-string))
                           payload))
            (should (equal (with-temp-buffer
                             (insert-file-contents old-destination)
                             (buffer-string))
                           "old module contents"))
            (should (= (length downloads) 2))
            (should (string-match-p
                     "restart Emacs"
                     (car messages)))))
      (delete-directory root t))))

(defmacro nucleo-completion-tests--with-module-install (&rest body)
  "Run BODY with downloads and module loading isolated in a temporary directory."
  (declare (indent 0))
  `(let* ((root (make-temp-file "nucleo-completion-install-test-" t))
          (nucleo-completion-module-directory (expand-file-name "modules" root))
          (nucleo-completion-required-module-version "9.8.7")
          (system-type 'gnu/linux)
          (system-configuration "x86_64-pc-linux-gnu")
          (directory (expand-file-name "v9.8.7/x86_64-unknown-linux-gnu"
                                       nucleo-completion-module-directory))
          (library "libnucleo_completion_module.so")
          (payload "first module")
          module-download)
     (unwind-protect
         (cl-letf (((symbol-function 'nucleo-completion--dynamic-modules-supported-p)
                    (lambda () t))
                   ((symbol-function 'nucleo-completion--module-ready-p) (lambda () t))
                   ((symbol-function 'nucleo-completion--download-file)
                    (lambda (url file)
                      (unless (string-suffix-p ".sha256" url)
                        (setq module-download file))
                      (with-temp-file file
                        (insert (if (string-suffix-p ".sha256" url)
                                    (concat (secure-hash 'sha256 payload) "  asset\n")
                                  payload))))))
           ,@body)
       (delete-directory root t))))

(ert-deftest nucleo-completion-install-module-reuses-immutable-digest-test ()
  (nucleo-completion-tests--with-module-install
    (let* ((first (nucleo-completion-install-module t t))
           (original-rename (symbol-function 'rename-file)))
      (should (equal (file-name-directory module-download)
                     (file-name-as-directory directory)))
      (cl-letf (((symbol-function 'rename-file)
                 (lambda (from to &optional overwrite)
                   (when (equal to first)
                     (error "Cannot overwrite a loaded module"))
                   (funcall original-rename from to overwrite))))
        (should (equal (nucleo-completion-install-module t t) first)))
      (should (equal (with-temp-buffer (insert-file-contents first) (buffer-string))
                     payload)))))

(ert-deftest nucleo-completion-install-module-retains-old-digest-test ()
  (nucleo-completion-tests--with-module-install
    (let ((first (nucleo-completion-install-module t t)))
      (setq payload "second module")
      (let ((second (nucleo-completion-install-module t t)))
        (should-not (equal first second))
        (should (equal (with-temp-buffer (insert-file-contents first) (buffer-string))
                       "first module"))
        (should (equal (with-temp-buffer (insert-file-contents second) (buffer-string))
                       payload))
        (should (equal (nucleo-completion--module-file-in-directory directory library)
                       second))))))

(ert-deftest nucleo-completion-install-module-rejects-corrupt-digest-file-test ()
  (nucleo-completion-tests--with-module-install
    (let ((first (nucleo-completion-install-module t t)))
      (setq payload "second module")
      (let ((conflict (expand-file-name
                       (concat "libnucleo_completion_module-"
                               (secure-hash 'sha256 payload) ".so") directory)))
        (with-temp-file conflict (insert "not the expected module"))
        (should-error (nucleo-completion-install-module t t))
        (should (equal (with-temp-buffer (insert-file-contents conflict)
                                         (buffer-string))
                       "not the expected module"))
        (should (equal (nucleo-completion--module-file-in-directory directory library)
                       first))))))

(ert-deftest nucleo-completion-install-module-selector-failure-preserves-selection-test ()
  (nucleo-completion-tests--with-module-install
    (let ((first (nucleo-completion-install-module t t))
          (original-rename (symbol-function 'rename-file)))
      (setq payload "second module")
      (cl-letf (((symbol-function 'rename-file)
                 (lambda (from to &optional overwrite)
                   (if (equal to (expand-file-name "current" directory))
                       (error "Simulated selector update failure")
                     (funcall original-rename from to overwrite)))))
        (should-error (nucleo-completion-install-module t t)))
      (should (equal (nucleo-completion--module-file-in-directory directory library)
                     first))
      (should-not (file-exists-p module-download))
      (should (equal (sort (cl-remove-if (lambda (file) (member file '("." "..")))
                                    (directory-files directory nil nil t))
                           #'string<)
                     (sort (list "current" (file-name-nondirectory first)
                                 (concat "libnucleo_completion_module-"
                                         (secure-hash 'sha256 payload) ".so"))
                           #'string<))))))

(ert-deftest nucleo-completion-install-module-incompatible-loaded-module-test ()
  (nucleo-completion-tests--with-module-install
    (let ((original-featurep (symbol-function 'featurep)) messages)
      (cl-letf (((symbol-function 'nucleo-completion--module-ready-p) (lambda () nil))
                ((symbol-function 'featurep)
                 (lambda (feature &optional subfeature)
                   (or (eq feature 'nucleo-completion-module)
                       (funcall original-featurep feature subfeature))))
                ((symbol-function 'nucleo-completion--load-module)
                 (lambda () (error "A loaded incompatible module cannot be reloaded")))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (push (apply #'format format-string args) messages))))
        (should (file-exists-p (nucleo-completion-install-module t t)))
        (should (string-match-p "restart Emacs" (car messages)))))))

(ert-deftest nucleo-completion-install-module-bad-checksum-preserves-selection-test ()
  (nucleo-completion-tests--with-module-install
    (let ((first (nucleo-completion-install-module t t)))
      (cl-letf (((symbol-function 'nucleo-completion--download-file)
                 (lambda (url file)
                   (unless (string-suffix-p ".sha256" url)
                     (setq module-download file))
                   (with-temp-file file
                     (insert (if (string-suffix-p ".sha256" url)
                                 (concat (make-string 64 ?0) "  asset\n")
                               "corrupt download"))))))
        (should-error (nucleo-completion-install-module t t)))
      (should-not (file-exists-p module-download))
      (should (equal (nucleo-completion--module-file-in-directory directory library)
                     first))
      (should (equal (sort (cl-remove-if (lambda (file) (member file '("." "..")))
                                        (directory-files directory nil nil t))
                           #'string<)
                     (sort (list "current" (file-name-nondirectory first))
                           #'string<))))))

(ert-deftest nucleo-completion-ensure-module-skips-ready-module-test ()
  (let (load-called install-called)
    (cl-letf (((symbol-function 'nucleo-completion--dynamic-modules-supported-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion--load-module)
               (lambda ()
                 (setq load-called t)))
              ((symbol-function 'nucleo-completion-install-module)
               (lambda (&rest _args)
                 (setq install-called t))))
      (should (eq (nucleo-completion-ensure-module) t))
      (should-not load-called)
      (should-not install-called))))

(ert-deftest nucleo-completion-ensure-module-loads-installed-module-test ()
  (let (install-called load-called
                       (ready nil))
    (cl-letf (((symbol-function 'nucleo-completion--dynamic-modules-supported-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () ready))
              ((symbol-function 'nucleo-completion--load-module)
               (lambda ()
                 (setq load-called t)
                 (setq ready t)))
              ((symbol-function 'nucleo-completion-install-module)
               (lambda (&rest _args)
                 (setq install-called t))))
      (should (eq (nucleo-completion-ensure-module) t))
      (should load-called)
      (should-not install-called))))

(ert-deftest nucleo-completion-ensure-module-installs-from-lisp-without-confirm-test ()
  (let ((ready nil)
        install-args)
    (cl-letf (((symbol-function 'nucleo-completion--dynamic-modules-supported-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () ready))
              ((symbol-function 'nucleo-completion--load-module)
               (lambda () nil))
              ((symbol-function 'nucleo-completion--current-installed-module-file)
               (lambda () nil))
              ((symbol-function 'nucleo-completion-install-module)
               (lambda (&optional force no-confirm)
                 (setq install-args (list force no-confirm))
                 (setq ready t)
                 "/tmp/nucleo-module")))
      (should (eq (nucleo-completion-ensure-module) t))
      (should (equal install-args '(nil t))))))

(ert-deftest nucleo-completion-ensure-module-interactive-install-confirms-test ()
  (let ((ready nil)
        install-args)
    (cl-letf (((symbol-function 'nucleo-completion--dynamic-modules-supported-p)
               (lambda () t))
              ((symbol-function 'nucleo-completion--module-ready-p)
               (lambda () ready))
              ((symbol-function 'nucleo-completion--load-module)
               (lambda () nil))
              ((symbol-function 'nucleo-completion-install-module)
               (lambda (&optional force no-confirm)
                 (setq install-args (list force no-confirm))
                 (setq ready t)
                 "/tmp/nucleo-module"))
              ((symbol-function 'called-interactively-p)
               (lambda (_kind) t)))
      (should (commandp 'nucleo-completion-ensure-module))
      (should (eq (nucleo-completion-ensure-module) t))
      (should (equal install-args '(nil nil))))))

(provide 'nucleo-completion-install-tests)
;;; nucleo-completion-install-tests.el ends here
