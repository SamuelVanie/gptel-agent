;;; gptel-agent-session-verify-test.el --- Checkpoint write verification -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-agent-session-checkpoint-test)

(defun gptel-agent-session-verify-test--damage-write (prefix function)
  "Run FUNCTION with silent corruption of temporary writes matching PREFIX."
  (let ((write (symbol-function 'write-region)) damaged)
    (cl-letf (((symbol-function 'write-region)
               (lambda (start end file &rest args)
                 (if (not (string-prefix-p prefix (file-name-nondirectory file)))
                     (apply write start end file args)
                   (setq damaged t)
                   ;; Leave a valid header only, or alter one letter without
                   ;; changing the length or Lisp syntax of the manifest.
                   (if (equal prefix ".snapshot-")
                       (apply write start (save-excursion (goto-char start)
                                                          (forward-line 1) (point))
                              file args)
                     (apply write (replace-regexp-in-string
                                   "Parent" "parent" (buffer-string) t t)
                            nil file args))))))
      (funcall function))
    (should damaged)))

(ert-deftest gptel-agent-session-verify-failed-write-keeps-committed-family ()
  (dolist (prefix '(".snapshot-" ".checkpoint-"))
    (gptel-agent-session-test--with-store
      (let* ((parent (gptel-agent-session-test--buffer " *Parent*" "Old π"))
             (child (gptel-agent-session-manager-test--child parent " *Child*"))
             previous child-text)
        (gptel-agent-session-mode 1)
        (should (= 2 (gptel-agent-session-save)))
        (setq previous (gptel-agent-session--catalog)
              child-text (gptel-agent-session-checkpoint-test--text child))
        (gptel-agent-session-checkpoint-test--append parent " updated")
        (gptel-agent-session-checkpoint-test--append child " updated")
        (gptel-agent-session-verify-test--damage-write
         prefix (lambda () (should (zerop (gptel-agent-session-save)))))
        (should-not (directory-files-recursively
                     gptel-agent-session-directory "^\\.\\(?:snapshot\\|checkpoint\\)-"))
        (should (= 1 (gptel-agent-session-checkpoint--pending-families)))
        ;; Refresh from disk before reading either payload.
        (should (equal previous (gptel-agent-session--catalog)))
        (should (equal "Old π" (gptel-agent-session-checkpoint-test--text parent)))
        (should (equal child-text (gptel-agent-session-checkpoint-test--text child)))
        (should (= 2 (gptel-agent-session-save)))
        (should (equal "Old π updated" (gptel-agent-session-checkpoint-test--text parent)))
        (should (equal (concat child-text " updated")
                       (gptel-agent-session-checkpoint-test--text child)))))))

(ert-deftest gptel-agent-session-verify-failed-export-keeps-previous-file ()
  (gptel-agent-session-test--with-store
    (let ((chat (gptel-agent-session-test--buffer " *Export*" "Original"))
          (file (expand-file-name "export.eld" gptel-agent-session-directory)))
      (gptel-agent-session-export-buffer chat file)
      (gptel-agent-session-checkpoint-test--append chat " edited")
      (gptel-agent-session-verify-test--damage-write
       ".snapshot-" (lambda () (should-error (gptel-agent-session-export-buffer chat file)
                                             :type 'file-error)))
      (should-not (directory-files gptel-agent-session-directory nil "^\\.snapshot-"))
      (should (equal "Original" (plist-get (gptel-agent-session--read-record file) :text))))))

(provide 'gptel-agent-session-verify-test)
;;; gptel-agent-session-verify-test.el ends here
