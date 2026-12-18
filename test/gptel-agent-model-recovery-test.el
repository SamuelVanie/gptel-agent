;;; gptel-agent-model-recovery-test.el --- Model recovery through real handlers -*- lexical-binding: t; -*-

(require 'gptel-agent-tool-continuation-test)

(defun gptel-agent-model-test--deliver (fsm body &optional headers exit-code check)
  "Run BODY and HEADERS through FSM's gptel curl handler.
Call CHECK with the parser state before simulating curl EXIT-CODE."
  (let* ((info (gptel-fsm-info fsm))
         (stream (plist-get info :stream))
         (buffer (generate-new-buffer " *agent-test-curl*"))
         (process (make-pipe-process :name "agent-test" :noquery t
                                     :sentinel #'ignore :buffer buffer))
         (headers (or headers "HTTP/2 200 OK\r\n\r\n"))
         (uuid (md5 (process-name process)))
         (trailer (format "(%s . %d)" uuid (length headers))))
    (unwind-protect
        (progn
          (plist-put info :uuid uuid)
          (setf (alist-get process gptel--request-alist) (cons fsm #'ignore))
          (if stream
              (progn
                (gptel-curl--stream-filter process headers)
                (gptel-curl--stream-filter process body)
                (gptel-curl--stream-filter process trailer))
            (with-current-buffer buffer (insert headers body trailer)))
          (when check (funcall check info))
          (delete-process process)
          (let ((status (symbol-function 'process-status))
                (exit (symbol-function 'process-exit-status)))
            (cl-letf (((symbol-function 'process-status)
                       (lambda (p) (if (eq process p) 'exit (funcall status p))))
                      ((symbol-function 'process-exit-status)
                       (lambda (p) (if (eq process p) (or exit-code 0) (funcall exit p)))))
              (funcall (if stream #'gptel-curl--stream-cleanup #'gptel-curl--sentinel)
                       process "finished\n"))))
      (setf (alist-get process gptel--request-alist nil 'remove) nil)
      (when (process-live-p process) (delete-process process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun gptel-agent-model-test--chat (stream reason &optional tool)
  "Generate a Chat Completions response with STREAM, REASON and optional TOOL."
  (let* ((message (if tool
                      '(:role "assistant" :content :null
                        :tool_calls [(:index 0 :id "call_1" :type "function"
                                      :function (:name "WorkerTestTool" :arguments "{}"))])
                    '(:role "assistant" :content "partial")))
         (choice (list (if stream :delta :message) message :finish_reason reason))
         (body (gptel--json-encode (list :choices (vector choice)))))
    (if stream (concat "data: " body "\n\ndata: [DONE]\n\n") body)))

(ert-deftest gptel-agent-model-rejects-truncated-or-filtered-chat-before-dispatch ()
  (dolist (gptel-agent-workers-test--stream '(nil t))
    (dolist (reason '("length" "content_filter"))
      (dolist (tool '(nil t))
        (gptel-agent-workers-test--with-chat
          (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
                 (child (gptel-agent--run-fsm run))
                 (before (cdar requests)))
            (gptel-agent-model-test--deliver
             child (gptel-agent-model-test--chat gptel-agent-workers-test--stream reason tool))
            (should-not tool-callback)
            (should (eq (gptel-agent--run-state run) 'failed))
            (should (= (gptel-agent--run-retries run) 0))
            (should (string-match-p reason (gptel-agent--run-result run)))
            (should (equal before (plist-get (gptel-fsm-info child) :data)))))))))

(ert-deftest gptel-agent-model-rejects-failed-or-incomplete-responses ()
  (let ((gptel-agent-workers-test--backend
         (gptel-make-openai-responses "model-recovery" :key "unused" :models '(test) :stream t))
        (gptel-agent-max-request-retries 0))
    (dolist (gptel-agent-workers-test--stream '(nil t))
      (dolist (status '("failed" "incomplete"))
        (gptel-agent-workers-test--with-chat
          (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
                 (child (gptel-agent--run-fsm run))
                 (response
                  `(:status ,status :incomplete_details (:reason "max_output_tokens")
                    :error (:message "provider failure")
                    :output [(:type "message" :role "assistant"
                              :content [(:type "output_text" :text "The plan is to")])])))
            (gptel-agent-model-test--deliver
             child
             (if gptel-agent-workers-test--stream
                 (concat (gptel-agent-tool-continuation-test--event
                          "response.output_text.delta" '(:delta "The plan is to"))
                         (gptel-agent-tool-continuation-test--event
                          (concat "response." status) (list :response response)))
               (gptel--json-encode response)))
            (should (eq (gptel-agent--run-state run) 'failed))
            (should-not (string-match-p "The plan is to" (gptel-agent--run-result run)))))))))

(ert-deftest gptel-agent-model-recovers-missing-chat-done-without-partial-output ()
  (let ((gptel-agent-workers-test--stream t))
    (gptel-agent-workers-test--with-chat
      (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
             (child (gptel-agent--run-fsm run))
             (before (cdar requests)))
        (gptel-agent-model-test--deliver
         child (string-remove-suffix "data: [DONE]\n\n" (gptel-agent-model-test--chat t "stop")))
        (should (eq (gptel-agent--run-state run) 'retry-wait))
        (gptel-agent-tool-continuation-test--fire-retry run)
        (should (equal before (cdar requests)))
        (gptel-agent-model-test--deliver
         child (string-replace "partial" "recovered" (gptel-agent-model-test--chat t "stop")))
        (should (eq (gptel-agent--run-state run) 'completed))
        (should (= (gptel-agent--run-rounds run) 1))
        (should (string-match-p "recovered" (gptel-agent--run-result run)))
        (should-not (string-match-p "partial" (gptel-agent--run-result run)))))))

(ert-deftest gptel-agent-model-uses-only-final-answer-after-tools ()
  (dolist (gptel-agent-workers-test--stream '(nil t))
    (dolist (empty '(nil t))
      (gptel-agent-workers-test--with-chat
        (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
               (child (gptel-agent--run-fsm run)))
          (gptel-agent-tool-continuation-test--deliver
           child "COMMENTARY" "tool-id" gptel-agent-workers-test--stream nil)
          (funcall tool-callback "EVIDENCE")
          (when empty
            (gptel-agent-workers-test--answer child "")
            (should (eq (gptel-fsm-state child) 'WAIT))
            (should-not (plist-get (cdar requests) :tools))
            (should-not (plist-member (cdar requests) :parallel_tool_calls))
            (should-not (plist-get (gptel-fsm-info child) :tools))
            (should (string-match-p "EVIDENCE" (prin1-to-string (cdar requests)))))
          (gptel-agent-workers-test--answer child "FINAL")
          (should (= (gptel-agent--run-rounds run) (if empty 3 2)))
          (should (eq (gptel-agent--run-state run) 'completed))
          (should (string-match-p "FINAL" (gptel-agent--run-result run)))
          (should-not (string-match-p "COMMENTARY" (gptel-agent--run-result run))))))))

(ert-deftest gptel-agent-model-limits-empty-synthesis-and-prevents-tool-reentry ()
  (dolist (outcome '(empty tool budget))
    (gptel-agent-workers-test--with-chat
      (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
             (child (gptel-agent--run-fsm run))
             (count (length requests)))
        (when (eq outcome 'budget)
          (setf (gptel-agent--run-max-request-rounds run) 1))
        (gptel-agent-workers-test--answer child " ")
        (unless (eq outcome 'budget)
          (should (eq (gptel-fsm-state child) 'WAIT))
          (if (eq outcome 'tool)
              (gptel-agent-workers-test--tool child "WorkerTestTool" nil)
            (gptel-agent-workers-test--answer child "")))
        (should-not tool-callback)
        (should (= (length requests) (+ count (if (eq outcome 'budget) 0 1))))
        (should (eq (gptel-agent--run-state run) 'failed))
        (should-not (gptel-agent--run-retry-timer run))))))

(ert-deftest gptel-agent-model-honors-real-retry-after-without-running-tools ()
  (dolist (gptel-agent-workers-test--stream '(nil t))
    (gptel-agent-workers-test--with-chat
      (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
             (child (gptel-agent--run-fsm run))
             (now (current-time)))
        (gptel-agent-model-test--deliver
         child "{\"error\":{\"message\":\"Try again later\"}}"
         "HTTP/2 429 Too Many Requests\r\nRetry-After: 120\r\n\r\n")
        (should (eq (gptel-agent--run-state run) 'retry-wait))
        (should (>= (float-time (time-subtract
                                 (timer--time (gptel-agent--run-retry-timer run)) now)) 120))
        (should-not tool-callback)))))

(ert-deftest gptel-agent-model-native-retry-preserves-tools-and-draft ()
  (let ((gptel-agent-workers-test--stream t))
    (gptel-agent-workers-test--with-chat
      (gptel-agent-tool-continuation-test--deliver fsm "SAVED-INTRO" "id" t nil)
      (funcall tool-callback "SAVED-RESULT")
      (setq tool-callback nil)
      (with-current-buffer parent (goto-char (point-max)) (insert "\nUSER-DRAFT"))
      (let ((before (cdar requests)))
        (gptel-agent-model-test--deliver
         fsm (string-remove-suffix "data: [DONE]\n\n" (gptel-agent-model-test--chat t "stop")))
        (let ((timer (plist-get (gptel-fsm-info fsm) :agent-retry-timer)))
          (should (timerp timer))
          (cancel-timer timer)
          (apply (timer--function timer) (timer--args timer))
          (should (eq (gptel-fsm-state fsm) 'WAIT))
          (should (equal (cdar requests) before))
          (let ((count (length requests)))
            (apply (timer--function timer) (timer--args timer))
            (should (= (length requests) count))))
        (gptel-agent-model-test--deliver
         fsm (string-replace "partial" "RECOVERED" (gptel-agent-model-test--chat t "stop")))
        (should (eq (gptel-fsm-state fsm) 'DONE))
        (should-not tool-callback)
        (with-current-buffer parent
          (should-not (string-match-p "partial" (buffer-string)))
          (dolist (text '("SAVED-INTRO" "SAVED-RESULT" "USER-DRAFT" "RECOVERED"))
            (should (= 1 (gptel-agent-workers-test--count text (buffer-string))))))))))

(ert-deftest gptel-agent-model-abort-during-native-backoff-cancels-retry ()
  (gptel-agent-workers-test--with-chat
    (gptel-agent-model-test--deliver fsm "{\"error\":{\"message\":\"busy\"}}"
                                     "HTTP/2 503 Unavailable\r\n\r\n")
    (let ((timer (plist-get (gptel-fsm-info fsm) :agent-retry-timer)))
      (should (timerp timer))
      (gptel-abort parent)
      (should-not (plist-get (gptel-fsm-info fsm) :agent-retry-timer))
      (apply (timer--function timer) (timer--args timer))
      (should (eq (gptel-fsm-state fsm) 'ABRT))
      (should (= (length requests) 1)))))

(ert-deftest gptel-agent-model-native-empty-answer-gets-one-correction ()
  (gptel-agent-workers-test--with-chat
    (gptel-agent-workers-test--answer fsm "")
    (should (eq (gptel-fsm-state fsm) 'WAIT))
    (should-not (plist-get (cdar requests) :tools))
    (gptel-agent-workers-test--answer fsm "")
    (should (eq (gptel-fsm-state fsm) 'ERRS))
    (should (= 2 (length requests)))
    (should-not (plist-get (gptel-fsm-info fsm) :agent-transport))
    (should (buffer-local-value 'gptel-tools parent))))

(ert-deftest gptel-agent-model-recovery-keeps-host-and-unrelated-roots-independent ()
  (gptel-agent-workers-test--with-chat
    (with-current-buffer parent
      (dolist (owner '(unrelated runner))
        (let ((other (gptel-make-fsm :handlers gptel-send--handlers
                                     :table gptel-send--transitions)))
          (gptel-request "Another request" :fsm other :buffer parent
            :transforms
            (and (eq owner 'runner)
                 (list (lambda (request)
                         (plist-put (gptel-fsm-info request) :runner-request-managed t)
                         (gptel-agent--workers-install request)))))
          (dolist (key '(:agent-attempt :agent-provider :agent-transport))
            (should-not (plist-get (gptel-fsm-info other) key)))
          (gptel--fsm-transition other 'ABRT))))))

(ert-deftest gptel-agent-model-watchdog-retries-only-a-silent-network-attempt ()
  (let ((gptel--request-alist nil)
        (gptel-agent-network-timeout 60)
        (gptel-agent-workers-test--stream t))
    (gptel-agent-workers-test--with-chat
      (let (run process)
        (cl-letf (((symbol-function 'gptel-curl-get-response)
                   (lambda (child)
                     (let ((buffer (generate-new-buffer " *agent-test-stall*")))
                       (setq process (make-pipe-process :name "agent-test-stall"
                                                       :buffer buffer :noquery t))
                       (setf (alist-get process gptel--request-alist)
                             (cons child (lambda () (delete-process process)
                                           (kill-buffer buffer))))))))
          (setq run (gptel-agent-workers-test--launch fsm "test-worker")))
        (let* ((child (gptel-agent--run-fsm run))
               (info (gptel-fsm-info child))
               (watch (plist-get info :agent-transport))
               (timer (gptel-agent-transport--watch-timer watch)))
          (should (timerp timer))
          (gptel-curl--stream-filter process "HTTP/2 200\r\n\r\n")
          (setf (gptel-agent-transport--watch-activity watch) 0)
          (cancel-timer timer)
          (apply (timer--function timer) (timer--args timer))
          (should-not (process-live-p process))
          (should-not (assq process gptel--request-alist))
          (should (eq (gptel-agent--run-state run) 'retry-wait))
          (gptel-agent-tool-continuation-test--fire-retry run)
          (gptel-agent-workers-test--tool child "WorkerTestTool" nil)
          (should (eq (gptel-fsm-state child) 'TOOL))
          (should-not (plist-get info :agent-transport))
          (apply (timer--function timer) (timer--args timer))
          (should (eq (gptel-fsm-state child) 'TOOL))
          (funcall tool-callback "RESULT")
          (gptel-agent-workers-test--answer child "FINAL")
          (should (eq (gptel-agent--run-state run) 'completed))
          (should (= 1 (gptel-agent--run-retries run))))))))

(ert-deftest gptel-agent-model-classifies-http-success-with-stream-error ()
  (let ((gptel-agent-workers-test--backend
         (gptel-make-openai-responses "events" :key "unused" :models '(test) :stream t))
        (gptel-agent-workers-test--stream t))
    (dolist (code '("server_error" "invalid_request_error"))
      (gptel-agent-workers-test--with-chat
        (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
               (child (gptel-agent--run-fsm run)))
          (gptel-agent-model-test--deliver
           child (gptel-agent-tool-continuation-test--event "error" `(:error (:code ,code))))
          (should (eq (gptel-agent--run-state run)
                      (if (equal code "server_error") 'retry-wait 'failed))))))))

(ert-deftest gptel-agent-model-never-replays-a-tool-error-marked-retryable ()
  (gptel-agent-workers-test--with-chat
    (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
           (child (gptel-agent--run-fsm run)))
      (gptel-agent-workers-test--tool child "WorkerTestTool" nil)
      (should tool-callback)
      (plist-put (gptel-fsm-info child) :error '(:message "Network timeout" :retryable t))
      (gptel--fsm-transition child 'ERRS)
      (should (eq (gptel-agent--run-state run) 'failed))
      (should-not (gptel-agent--run-retry-timer run)))))

(ert-deftest gptel-agent-model-responses-distinguishes-explicit-commentary ()
  (let ((gptel-agent-workers-test--backend
         (gptel-make-openai-responses "phases" :key "unused" :models '(test) :stream t)))
    (dolist (gptel-agent-workers-test--stream '(nil t))
      (dolist (final '(nil t))
        (gptel-agent-workers-test--with-chat
          (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
                 (child (gptel-agent--run-fsm run))
                 (intro '(:type "message" :role "assistant" :phase "commentary"
                          :content [(:type "output_text" :text "Looking into it.")]))
                 (answer '(:type "message" :role "assistant" :phase "final_answer"
                           :content [(:type "output_text" :text "Verified.")]))
                 (body (list :status "completed" :output
                             (if final (vector intro answer) (vector intro)))))
            (gptel-agent-model-test--deliver
             child
             (if gptel-agent-workers-test--stream
                 (concat (gptel-agent-tool-continuation-test--event
                          "response.output_text.delta" '(:delta "Looking into it."))
                         (when final
                           (gptel-agent-tool-continuation-test--event
                            "response.output_text.delta" '(:delta "Verified.")))
                         (gptel-agent-tool-continuation-test--event
                          "response.completed" (list :response body)))
               (gptel--json-encode body)))
            (unless final
              (should (eq (gptel-fsm-state child) 'WAIT))
              (should-not (plist-get (cdar requests) :tools))
              (gptel-agent-workers-test--answer child "Verified."))
            (should (eq (gptel-agent--run-state run) 'completed))
            (should (string-match-p "Verified" (gptel-agent--run-result run)))
            (should-not (string-match-p "Looking into" (gptel-agent--run-result run)))))))))

(ert-deftest gptel-agent-model-superseded-chat-cannot-resume-after-backoff ()
  (gptel-agent-workers-test--with-chat
    (gptel-agent-model-test--deliver fsm "{\"error\":{\"message\":\"busy\"}}"
                                     "HTTP/2 503 Unavailable\r\n\r\n")
    (let ((timer (plist-get (gptel-fsm-info fsm) :agent-retry-timer)))
      (should (timerp timer))
      (with-current-buffer parent
        (gptel-request "New prompt" :buffer parent
          :fsm (gptel-make-fsm :table gptel-send--transitions :handlers gptel-send--handlers)
          :transforms '(gptel-agent--localize-agent-tool)))
      (should (eq (gptel-fsm-state fsm) 'ABRT))
      (apply (timer--function timer) (timer--args timer))
      (should (= (length requests) 2)))))

(ert-deftest gptel-agent-model-edited-partial-requires-manual-recovery ()
  (let ((gptel-agent-workers-test--stream t))
    (gptel-agent-workers-test--with-chat
      (gptel-agent-model-test--deliver
       fsm (string-remove-suffix "data: [DONE]\n\n" (gptel-agent-model-test--chat t "stop"))
       nil nil
       (lambda (info)
         (with-current-buffer parent
           (goto-char (plist-get info :position))
           (forward-char 1)
           (insert "USER-EDIT"))))
      (should (eq (gptel-fsm-state fsm) 'ERRS))
      (should-not (plist-get (gptel-fsm-info fsm) :agent-retry-timer))
      (should (string-match-p "USER-EDIT" (with-current-buffer parent (buffer-string)))))))

(provide 'gptel-agent-model-recovery-test)
;;; gptel-agent-model-recovery-test.el ends here
