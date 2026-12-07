;;; gptel-agent-session-autoload-test.el --- Session commands in a fresh Emacs -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'cl-lib)

(declare-function gptel-make-openai "gptel-openai")
(declare-function gptel-fsm-info "gptel-request")
(declare-function gptel-mode "gptel")
(declare-function gptel-send "gptel")

(defun gptel-agent-session-autoload-test--send (command)
  "Invoke autoloaded session COMMAND, then send a plain gptel request."
  (should (autoloadp (symbol-function command)))
  (call-interactively command)
  (let (data)
    (with-temp-buffer
      (text-mode)
      (setq-local gptel-use-curl nil
                  gptel-backend (gptel-make-openai "test" :host "example.invalid"
                                                   :key "unused" :models '(test))
                  gptel-model 'test)
      (gptel-mode 1)
      (insert "Plain request")
      (cl-letf (((symbol-function 'gptel--url-get-response)
                 (lambda (fsm) (setq data (plist-get (gptel-fsm-info fsm) :data)))))
        (call-interactively #'gptel-send)))
    (should (seq-some (lambda (msg) (equal (plist-get msg :content) "Plain request"))
                      (plist-get data :messages)))
    (should-not (plist-member data :tools))
    (should-not (featurep 'gptel-agent))))

(ert-deftest gptel-agent-session-autoload-plain-send ()
  (ert-with-temp-directory directory
    (let ((autoloads (expand-file-name "test-autoloads.el" directory)))
      (loaddefs-generate
       (mapcar (lambda (name) (file-name-directory (locate-library name)))
               '("gptel" "gptel-agent"))
       autoloads)
      ;; Each command must be the first agent entry point even in the full suite.
      (dolist (command '(gptel-agent-sessions gptel-agent-session-mode))
        (with-temp-buffer
          (let ((status
                 (call-process
                  (expand-file-name invocation-name invocation-directory) nil t nil
                  "-Q" "--batch" "--eval"
                  (prin1-to-string
                   `(setq load-path ',(cons directory load-path)
                          user-emacs-directory ,(file-name-as-directory directory)))
                  "-l" autoloads
                  "-l" (symbol-file 'gptel-agent-session-autoload-test--send 'defun)
                  "--eval" (format "(gptel-agent-session-autoload-test--send '%s)" command))))
            (ert-info ((format "%s\n%s" command (buffer-string)))
              (should (equal 0 status)))))))))

(provide 'gptel-agent-session-autoload-test)
;;; gptel-agent-session-autoload-test.el ends here
