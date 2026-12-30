;;; clean-startup.el --- First request from a compiled package -*- lexical-binding: t; -*-

;; Run in a separate Emacs before loading any other tests or optional packages.
(require 'ert)
(require 'cl-lib)

(ert-deftest gptel-agent-clean-startup-first-request ()
  (should-not (featurep 'gptel-agent))
  (dolist (library '("yaml" "orderless" "markdown-mode" "gptel-ui" "gptel-runner"))
    (should-not (locate-library library)))
  (require 'gptel-agent)
  (should (string-suffix-p ".elc" (symbol-file 'gptel-agent 'defun)))
  ;; A source-only load path or Straight build may have no generated
  ;; autoloads.  M-x must find the entry points without starting a host.
  (dolist (command '(gptel-canvas-open gptel-canvas-open-saved
                     gptel-canvas-save gptel-canvas-stop
                     gptel-canvas-history gptel-canvas-revert
                     gptel-canvas-edit-source))
    (should (commandp command)))
  (should-not (featurep 'gptel-canvas))
  (should-not (featurep 'gptel-canvas-edit))
  (require 'gptel-openai)
  (setq gptel-backend (gptel-make-openai "startup" :host "example.invalid"
                                         :key "unused" :models '(test))
        gptel-model 'test
        gptel-display-buffer-action '(display-buffer-same-window))
  (let ((default-directory (expand-file-name "~/"))
        requests)
    (gptel-agent-update)
    (dolist (preset '(gptel-agent gptel-plan ask))
      (should (gptel-get-preset preset)))
    (dolist (skill '("main-chat-messages" "managed-discussions"))
      (should (assoc skill gptel-agent--skills)))
    (cl-flet ((capture (fsm) (push (gptel-fsm-info fsm) requests)))
      (cl-letf (((symbol-function 'gptel-curl-get-response) #'capture)
                ((symbol-function 'gptel--url-get-response) #'capture))
        (should (equal (gptel-agent default-directory) "gptel-agent"))
        (with-current-buffer (window-buffer)
          (should (eq gptel--preset 'gptel-agent))
          (insert "What can you do?")
          (call-interactively #'gptel-send))))
    (should (= (length requests) 1))
    (let* ((data (plist-get (car requests) :data))
           (tools (plist-get data :tools)))
      (should (seq-some (lambda (message)
                          (equal (plist-get message :content) "What can you do?"))
                        (plist-get data :messages)))
      (should (= (length tools) 19))
      (dolist (name '("Agent" "Bash" "Read" "Skill"))
        (should (seq-some (lambda (tool)
                            (equal (map-nested-elt tool '(:function :name)) name))
                          tools)))))
  ;; Check the lazily loaded introspection tools without orderless, too.
  (require 'gptel-agent-tools-introspection))

;;; clean-startup.el ends here
