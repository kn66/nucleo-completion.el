;;; nucleo-completion-tests.el --- Run all nucleo-completion tests  -*- lexical-binding: t -*-

(setq load-prefer-newer t)
(eval-and-compile
  (let ((file (or load-file-name
                  (and (boundp 'byte-compile-current-file)
                       byte-compile-current-file)
                  buffer-file-name)))
    (when file
      (add-to-list 'load-path (file-name-directory file)))))

(require 'nucleo-completion-core-tests)
(require 'nucleo-completion-filter-tests)
(require 'nucleo-completion-highlight-tests)
(require 'nucleo-completion-install-tests)
(require 'nucleo-completion-isearch-tests)
(require 'nucleo-completion-language-tests)
(require 'nucleo-completion-loader-tests)
(require 'nucleo-completion-main-tests)
(require 'nucleo-completion-match-tests)
(require 'nucleo-completion-native-tests)
(require 'nucleo-completion-query-history-tests)
(require 'nucleo-completion-corfu-tests)
(require 'nucleo-completion-ranking-tests)
(require 'nucleo-completion-state-tests)

(provide 'nucleo-completion-tests)
;;; nucleo-completion-tests.el ends here
