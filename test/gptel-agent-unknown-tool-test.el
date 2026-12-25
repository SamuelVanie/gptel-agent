;;; gptel-agent-unknown-tool-test.el --- Unavailable tool recovery -*- lexical-binding: t; -*-

(require 'gptel-agent-workers-test)

(defun gptel-agent-unknown-tool-test--feedback (fsm available)
  "Check the actual follow-up payload from FSM for AVAILABLE tool names."
  (should (eq (gptel-fsm-state fsm) 'WAIT))
  (let* ((info (gptel-fsm-info fsm))
         (messages (plist-get (plist-get info :data) :messages))
         (result (seq-find (lambda (item) (equal (plist-get item :role) "tool")) messages))
         (text (plist-get result :content)))
    (should (equal (plist-get result :tool_call_id) "call-test"))
    (should (string-search "MissingTool" text))
    (dolist (name available) (should (string-search name text)))
    (should-not (cl-find "MissingTool" (plist-get info :tools)
                         :key #'gptel-tool-name :test #'equal))
    text))

(ert-deftest gptel-agent-unknown-tool-chat-continues-with-normal-result-display ()
  (dolist (display '(auto t call nil))
    (gptel-agent-workers-test--with-chat
      (with-current-buffer parent
        (setq-local gptel-include-tool-results display)
        (let ((tools (mapcar #'gptel-tool-name (plist-get (gptel-fsm-info fsm) :tools))))
          (gptel-agent-workers-test--tool fsm "MissingTool" '(:path "x"))
          (should (= (length requests) 2))
          (let ((feedback (gptel-agent-unknown-tool-test--feedback fsm '("Agent" "WorkerTestTool"))))
            (should (string-search "not available" feedback))
            (should (equal tools (mapcar #'gptel-tool-name (plist-get (gptel-fsm-info fsm) :tools))))
            (if display
                (should (string-search "MissingTool" (buffer-string)))
              (should-not (string-search "MissingTool" (buffer-string))))
            (if (memq display '(auto t))
                (should (string-search feedback (buffer-string)))
              (should-not (string-search feedback (buffer-string)))))
          (gptel-agent-workers-test--answer fsm "Corrected.")
          (should (eq (gptel-fsm-state fsm) 'DONE)))))))

(ert-deftest gptel-agent-unknown-tool-worker-receives-feedback-and-completes ()
  (gptel-agent-workers-test--with-chat
    (with-current-buffer parent
      (setq-local gptel-agent-preset '(:tools ("Glob"))))
    (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
           (child (gptel-agent--run-fsm run)))
      (gptel-agent-workers-test--tool child "MissingTool" '(:path "x"))
      (should (= (length requests) 3))
      (gptel-agent-unknown-tool-test--feedback child '("Glob"))
      (gptel-agent-workers-test--answer child "Corrected.")
      (should (eq (gptel-agent--run-state run) 'completed)))))

(ert-deftest gptel-agent-unknown-tool-policy-denial-survives-post-hook ()
  (let ((gptel-agent-policy--definitions (make-hash-table)))
    (gptel-agent-define-tool-policy 'inspect :allow '((:tool "WorkerTestTool")))
    (gptel-agent-workers-test--with-chat
      (with-current-buffer parent
        ;; A post-hook rewriting the result inspects its tool spec even
        ;; before gptel hands the result to the renderer.
        (setq-local gptel-agent-tool-policy 'inspect
                    gptel-post-tool-call-functions
                    (list (lambda (item)
                            (list :result (concat (plist-get item :result) " [checked]")))))
        (gptel-agent-policy-request-capture fsm)
        (gptel-agent-workers-test--tool fsm "MissingTool" '(:path "x"))
        (let ((feedback (gptel-agent-unknown-tool-test--feedback fsm '("WorkerTestTool"))))
          (should (string-search "Tool policy denied" feedback))
          (should (string-search "[checked]" feedback))
          (should (string-search feedback (buffer-string))))))))

(ert-deftest gptel-agent-unknown-tool-display-preserves-batch-ids-and-visibility ()
  (with-temp-buffer
    (let* ((gptel-mode t)
           (gptel-include-tool-results 'auto)
           (tools (list (gptel--make-tool-internal :name "Hidden" :include nil)))
           (calls '((:name "MissingTool" :id "call_A" :args nil :result "first")
                    (:name "Hidden" :id "call_B" :args nil :result "private")
                    (:name "MissingTool" :id "call_C" :args nil :result "second")))
           (info (list :buffer (current-buffer) :position (point-marker)
                       :tools tools :tool-use calls :callback nil)))
      (setf (plist-get info :callback)
            (lambda (response state &optional raw)
              (should (eq state info))
              (should (eq (plist-get state :tools) tools))
              (should (eq (plist-get state :tool-use) calls))
              (gptel--insert-response response state raw)))
      ;; A direct renderer call can still contain native nil tool specs.
      (gptel--display-tool-results
       `((nil nil "second") (,(car tools) nil "private") (nil nil "first")) info)
      (should-not (string-search "private" (buffer-string)))
      (dolist (pair '(("first" . "call_A") ("second" . "call_C")))
        (goto-char (point-min))
        (search-forward (car pair))
        (should (equal (get-text-property (1- (point)) 'gptel) (cons 'tool (cdr pair))))))))

(provide 'gptel-agent-unknown-tool-test)
;;; gptel-agent-unknown-tool-test.el ends here
