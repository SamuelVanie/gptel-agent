;;; run-tests.el --- Discover Agent ERT suites -*- lexical-binding: t; -*-

(require 'ert)

;; Suites sometimes require one another and some don't provide a feature.
(let ((files (directory-files (file-name-directory load-file-name) t "-test\\.el\\'")))
  (unless files (error "No Agent test suites found"))
  (dolist (file files)
    (unless (featurep (intern (file-name-base file)))
      (load file nil t))))

(ert-run-tests-batch-and-exit)

;;; run-tests.el ends here
