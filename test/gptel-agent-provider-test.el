;;; gptel-agent-provider-test.el --- Provider completion checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-openai)
(require 'gptel-openai-responses)
(require 'gptel-anthropic)
(require 'gptel-gemini)
(require 'gptel-agent-provider)

(defun gptel-agent-provider-test--info (kind)
  "Prepare an isolated attempt of KIND, without starting a transport."
  (let* ((backend (pcase kind
                    ('chat (gptel--make-openai))
                    ('responses (gptel--make-openai-responses))
                    ('anthropic (gptel--make-anthropic))
                    ('gemini (gptel--make-gemini))))
         (data (pcase kind
                 ('responses (list :input []))
                 ('gemini (list :contents [(:role "user" :parts [(:text "Question")])]))
                 (_ (list :messages []))))
         (info (list :backend backend :data data)))
    (gptel-agent-provider-start info)
    info))

(defun gptel-agent-provider-test--stream (kind &rest chunks)
  "Feed CHUNKS incrementally to gptel's real stream parser for KIND."
  (let ((info (gptel-agent-provider-test--info kind)))
    (with-temp-buffer
      (dolist (chunk chunks)
        (save-excursion (goto-char (point-max)) (insert chunk))
        (gptel-curl--parse-stream (plist-get info :backend) info))
      (gptel-agent-provider-error info))))

(defun gptel-agent-provider-test--body (kind response)
  "Pass non-streaming RESPONSE to the real parser for KIND."
  (let ((info (gptel-agent-provider-test--info kind)))
    (gptel--parse-response (plist-get info :backend) response info)
    (gptel-agent-provider-error info)))

(ert-deftest gptel-agent-provider-chat-stream-requires-done-and-valid-finish ()
  (let ((partial "data: {\"choices\":[{\"delta\":{\"content\":\"Partial\"}}]}\n\n")
        (finish "data: {\"choices\":[{\"delta\":{},\"finish_reason\":\"%s\"}]}\n\n")
        (done "data: [DONE]\n\n"))
    (dolist (end (list "" (format finish "stop") "data: [DON"))
      (let ((err (gptel-agent-provider-test--stream 'chat partial end)))
        (should (eq (plist-get err :code) 'interrupted-stream))
        (should (plist-get err :retryable))))
    (should-not (gptel-agent-provider-test--stream 'chat partial (format finish "stop")
                                                   "data: [DO" "NE]\r\n\r\n"))
    (dolist (reason '("length" "content_filter"))
      (let ((err (gptel-agent-provider-test--stream 'chat partial (format finish reason) done)))
        (should (eq (plist-get err :code) 'incomplete-response))
        (should (string-match-p reason (plist-get err :message)))
        (should-not (plist-get err :retryable))))))

(ert-deftest gptel-agent-provider-non-streaming-stop-reasons ()
  (dolist (case '((chat (:choices [(:message (:content "Partial") :finish_reason "length")]))
                  (chat (:choices [(:message (:content "Partial") :finish_reason "content_filter")]))
                  (responses (:output [] :status "incomplete" :incomplete_details (:reason "max_output_tokens")))
                  (anthropic (:content [(:type "text" :text "Partial")] :stop_reason "max_tokens"))
                  (gemini (:candidates [(:content (:parts [(:text "Partial")]) :finishReason "SAFETY")]))
                  (gemini (:promptFeedback (:blockReason "PROHIBITED_CONTENT")))))
    (ert-info ((format "%S" case))
      (let ((err (apply #'gptel-agent-provider-test--body case)))
        (should (eq (plist-get err :code) 'incomplete-response))
        (should-not (plist-get err :retryable))))))

(ert-deftest gptel-agent-provider-responses-explicit-failure-and-interruption ()
  (let* ((partial "event: response.output_text.delta\ndata: {\"delta\":\"Partial\"}\n\n")
         (failed "event: response.failed\ndata: {\"response\":{\"status\":\"failed\",\"error\":{\"message\":\"server error\"}}}\n\n")
         (limit "event: response.incomplete\ndata: {\"response\":{\"status\":\"incomplete\",\"incomplete_details\":{\"reason\":\"max_output_tokens\"}}}\n\n")
         (complete "event: response.completed\ndata: {\"response\":{\"status\":\"completed\"}}\n\n")
         (err (gptel-agent-provider-test--stream 'responses partial failed))
         (incomplete (gptel-agent-provider-test--stream 'responses partial limit))
         (fatal (gptel-agent-provider-test--body
                 'responses '(:status "failed" :error (:code "invalid_request_error") :output []))))
    (should (eq (plist-get err :code) 'provider-error))
    (should (plist-get err :retryable))
    (should (string-match-p "server error" (plist-get err :message)))
    (should (eq (plist-get fatal :code) 'provider-error))
    (should-not (plist-get fatal :retryable))
    (should (string-match-p "max_output_tokens" (plist-get incomplete :message)))
    (should-not (plist-get incomplete :retryable))
    (should (eq (plist-get (gptel-agent-provider-test--stream 'responses partial) :code)
                'interrupted-stream))
    (should-not (gptel-agent-provider-test--stream 'responses partial complete))))

(ert-deftest gptel-agent-provider-streamed-arguments-must-be-complete ()
  ;; Some gptel parsers silently turn invalid JSON into empty arguments.
  ;; Others drop the call, potentially leaving a valid-looking partial batch.
  (let ((chat "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"id\":\"call_1\",\"type\":\"function\",\"function\":{\"name\":\"Tool\",\"arguments\":\"%s\"}}]}}]}\n\ndata: [DONE]\n\n")
        (responses "event: response.output_item.done\ndata: {\"item\":{\"type\":\"function_call\",\"name\":\"Tool\",\"call_id\":\"call_1\",\"arguments\":\"%s\"}}\n\n")
        (complete "event: response.completed\ndata: {\"response\":{\"status\":\"completed\"}}\n\n")
        (anthropic (concat
                    "event: content_block_start\ndata: {\"content_block\":{\"type\":\"tool_use\",\"id\":\"a\",\"name\":\"Tool\",\"input\":{}}}\n\n"
                    "event: content_block_delta\ndata: {\"delta\":{\"partial_json\":\"%s\"}}\n\n"
                    "event: content_block_stop\ndata: {}\n\n"
                    "event: message_delta\ndata: {\"delta\":{\"stop_reason\":\"tool_use\"}}\n\n"
                    "event: message_stop\ndata: {}\n\n")))
    (dolist (case (list (list 'chat chat) (list 'responses (concat responses complete))
                        (list 'anthropic anthropic)))
      (ert-info ((format "%S" (car case)))
        (should-not (gptel-agent-provider-test--stream (car case) (format (cadr case) "{}")))
        (let ((err (gptel-agent-provider-test--stream (car case) (format (cadr case) "{"))))
          (should (eq (plist-get err :code) 'incomplete-tool-response))
          (should (plist-get err :retryable)))))
    (should (eq (plist-get (gptel-agent-provider-test--stream
                            'responses (format responses "{}")) :code)
                'incomplete-tool-response))))

(defun gptel-agent-provider-test--responses-event (event key item)
  "Encode one Responses EVENT with KEY and ITEM."
  (concat "event: response." event "\ndata: "
          (gptel--json-encode (list key item)) "\n\n"))

(ert-deftest gptel-agent-provider-responses-rejects-incomplete-output-items ()
  (dolist (item '((:type "function_call" :call_id "a" :name "Tool" :arguments "{}" :status "incomplete")
                   (:type "message" :status "incomplete" :content [(:type "output_text" :text "Partial")])))
    (let ((body (list :status "completed" :output (vector item)))
          (done (gptel-agent-provider-test--responses-event "output_item.done" :item item)))
      (should (gptel-agent-provider-test--body 'responses body))
      (should (gptel-agent-provider-test--stream
               'responses done (gptel-agent-provider-test--responses-event
                                "completed" :response '(:status "completed")))))))

(ert-deftest gptel-agent-provider-responses-reconciles-terminal-output ()
  (let* ((a '(:type "function_call" :call_id "a" :name "Tool" :arguments "{}" :status "completed"))
         (b '(:type "function_call" :call_id "b" :name "Tool" :arguments "{}" :status "completed"))
         (done-a (gptel-agent-provider-test--responses-event "output_item.done" :item a))
         (done-b (gptel-agent-provider-test--responses-event "output_item.done" :item b)))
    (cl-flet ((terminal (output)
                (gptel-agent-provider-test--responses-event
                 "completed" :response (list :status "completed" :output output))))
      (should-not (gptel-agent-provider-test--stream
                   'responses done-b done-a (terminal (vector a b))))
      (dolist (output (list (vector a b) (vector b) []
                            (vector (plist-put (copy-sequence a) :name "Other"))
                            (vector (plist-put (copy-sequence a) :arguments "{\"path\":\"other\"}"))
                            (vector (plist-put (copy-sequence a) :status "incomplete"))))
        (let ((err (gptel-agent-provider-test--stream 'responses done-a (terminal output))))
          (should (eq (plist-get err :code) 'incomplete-tool-response))))
      (should (gptel-agent-provider-test--stream
               'responses done-a done-a (terminal (vector a a))))
      ;; Some providers omit the repeated output in the terminal event.
      (should (gptel-agent-provider-test--stream
               'responses done-a done-a (gptel-agent-provider-test--responses-event
                                         "completed" :response '(:status "completed")))))))

(ert-deftest gptel-agent-provider-responses-compares-arguments-by-value ()
  (let* ((item (list :type "function_call" :call_id "a" :name "Tool"
                     :arguments "{\"input\":{\"a\":1,\"b\":[2,3]}}"))
         (done (gptel-agent-provider-test--responses-event "output_item.done" :item item)))
    (dolist (case '(("{\"input\":{\"b\":[2,3],\"a\":1}}" nil)
                    ("{\"input\":{\"b\":[3,2],\"a\":1}}" incomplete-tool-response)))
      (let* ((final (plist-put (copy-sequence item) :arguments (car case)))
             (terminal (gptel-agent-provider-test--responses-event
                        "completed" :response (list :status "completed" :output (vector final))))
             (err (gptel-agent-provider-test--stream 'responses done terminal)))
        (should (eq (plist-get err :code) (cadr case)))))))

(ert-deftest gptel-agent-provider-non-streaming-arguments-must-be-objects ()
  (dolist (args '("{" "null" "null trailing" "[]" ""))
    (dolist (case
             `((chat (:choices [(:message (:tool_calls [(:id "a" :function (:name "Tool" :arguments ,args))])
                                          :finish_reason "tool_calls")]))
               (responses (:status "completed" :output [(:type "function_call" :call_id "a"
                                                               :name "Tool" :arguments ,args)]))))
      (should (eq (plist-get (apply #'gptel-agent-provider-test--body case) :code)
                  'incomplete-tool-response)))))

(ert-deftest gptel-agent-provider-gemini-and-anthropic-stream-termination ()
  (let ((gemini "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"text\"}]}}]}")
        (anthropic "event: content_block_delta\ndata: {\"delta\":{\"text\":\"text\"}}\n\n"))
    (should (gptel-agent-provider-test--stream 'gemini gemini))
    (should-not (gptel-agent-provider-test--stream
                 'gemini gemini "{\"candidates\":[{\"finishReason\":\"STOP\"}]}"))
    (should (gptel-agent-provider-test--stream
             'gemini gemini "{\"candidates\":[{\"finishReason\":\"MAX_TOKENS\"}]}"))
    (should (gptel-agent-provider-test--stream 'anthropic anthropic))
    (should-not (gptel-agent-provider-test--stream
                 'anthropic anthropic
                 "event: message_delta\ndata: {\"delta\":{\"stop_reason\":\"end_turn\"}}\n\n"
                 "event: message_stop\ndata: {}\n\n"))))

(ert-deftest gptel-agent-provider-rejects-absent-and-partial-tool-batches ()
  (dolist (case
           '((chat "data: {\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}\n\ndata: [DONE]\n\n")
             (responses
              "event: response.function_call_arguments.delta\ndata: {\"delta\":\"{\"}\n\n"
              "event: response.completed\ndata: {\"response\":{\"status\":\"completed\"}}\n\n")
             (responses
              "event: response.output_item.added\ndata: {\"item\":{\"type\":\"function_call\",\"call_id\":\"a\"}}\n\n"
              "event: response.output_item.done\ndata: {\"item\":{\"type\":\"function_call\",\"call_id\":\"b\",\"name\":\"Tool\",\"arguments\":\"{}\"}}\n\n"
              "event: response.completed\ndata: {\"response\":{\"status\":\"completed\"}}\n\n")
             (anthropic
              "event: content_block_start\ndata: {\"content_block\":{\"type\":\"tool_use\",\"id\":\"a\",\"name\":\"Tool\",\"input\":{}}}\n\n"
              "event: content_block_delta\ndata: {\"delta\":{\"partial_json\":\"{\"}}\n\n"
              "event: message_delta\ndata: {\"delta\":{\"stop_reason\":\"tool_use\"}}\n\n")))
    (ert-info ((format "%S" case))
      (should (eq (plist-get (apply #'gptel-agent-provider-test--stream case) :code)
                  'incomplete-tool-response))))
  (dolist (case '((chat (:choices [(:message (:content "Working") :finish_reason "tool_calls")]))
                  (anthropic (:content [(:type "tool_use" :id "call" :name "Tool" :input [])]
                                       :stop_reason "tool_use"))
                  (gemini (:candidates [(:content (:parts [(:functionCall (:name "Tool" :args :null))])
                                                  :finishReason "STOP")]))))
    (should (eq (plist-get (apply #'gptel-agent-provider-test--body case) :code)
                'incomplete-tool-response))))

(ert-deftest gptel-agent-provider-malformed-json-does-not-escape-the-parser ()
  (dolist (kind '(chat responses anthropic gemini))
    (let ((err (gptel-agent-provider-test--body kind 'json-read-error)))
      (should (eq (plist-get err :code) 'invalid-response))
      (should (plist-get err :retryable))))
  ;; A failed provider can send null for data gptel expects to iterate.
  (dolist (case '((responses (:status "failed" :error (:message "provider failure") :output :null))
                  (anthropic (:error (:message "provider failure") :content :null))))
    (should (eq (plist-get (apply #'gptel-agent-provider-test--body case) :code)
                'provider-error))))

(ert-deftest gptel-agent-provider-marker-after-broken-frame-is-not-success ()
  ;; gptel leaves point at the unreadable frame, even when curl has
  ;; already inserted the complete terminal event in its process buffer.
  (dolist (case
           '((chat "data: {bad}\n\ndata: [DONE]\n\n")
             (responses "event: response.output_text.delta\ndata: {bad}\n\n"
                        "event: response.completed\ndata: {\"response\":{\"status\":\"completed\"}}\n\n")
             (anthropic "event: content_block_delta\ndata: {bad}\n\n"
                        "event: message_delta\ndata: {\"delta\":{\"stop_reason\":\"end_turn\"}}\n\n")))
    (should (plist-get (apply #'gptel-agent-provider-test--stream case) :retryable))))

(ert-deftest gptel-agent-provider-isolates-attempts-and-unrelated-parsers ()
  (let* ((backend (gptel--make-openai))
         (info (list :backend backend :data (list :messages [])))
         (body '(:choices [(:message (:content "Partial") :finish_reason "length")])))
    (should (equal "Partial" (gptel--parse-response backend body info)))
    (should-not (plist-member info :agent-provider))
    (gptel-agent-provider-start info)
    (gptel--parse-response backend body info)
    (should (gptel-agent-provider-error info))
    (gptel-agent-provider-start info)
    (gptel--parse-response backend '(:choices [(:message (:content "Done") :finish_reason "stop")]) info)
    (should-not (gptel-agent-provider-error info))))

(provide 'gptel-agent-provider-test)
;;; gptel-agent-provider-test.el ends here
