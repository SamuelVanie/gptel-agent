;;; gptel-agent-provider.el --- Validate Agent model responses -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; gptel accepts partial text and can expose a tool before the stream's
;; terminal event.  Observe just the metadata gptel discards.  The owner
;; checks the outcome once, before accepting text or dispatching any tool.
;; Only attempts explicitly enrolled by the owner collect this state.

;;; Code:

(require 'cl-lib)
(require 'gptel-request)
(require 'gptel-agent-tool-identity)
(require 'subr-x)

(declare-function gptel-openai-p "gptel-openai")
(declare-function gptel-anthropic-p "gptel-anthropic")
(declare-function gptel-gemini-p "gptel-gemini")

(cl-defstruct (gptel-agent-provider--attempt
               (:conc-name gptel-agent-provider--)
               (:constructor gptel-agent-provider--make))
  kind stream complete failure tool-stop
  ;; Cursor into curl's accumulating buffer, independent of parser point.
  buffer position event
  (calls 0) pending reported-calls messages)

(defun gptel-agent-provider-start (info)
  "Start collecting completion metadata for a new Agent request in INFO."
  (let* ((backend (plist-get info :backend))
         (kind (cond
                ;; Copilot uses the selected model's wire format.
                ((plist-member (plist-get info :data) :input) 'responses)
                ((and (fboundp 'gptel-openai-p) (gptel-openai-p backend)) 'chat)
                ((and (fboundp 'gptel-anthropic-p) (gptel-anthropic-p backend)) 'anthropic)
                ((and (fboundp 'gptel-gemini-p) (gptel-gemini-p backend)) 'gemini))))
    (plist-put info :agent-provider (and kind (gptel-agent-provider--make :kind kind)))))

(defun gptel-agent-provider--problem (code message &optional retryable)
  "Describe an unsuccessful response with CODE, MESSAGE and RETRYABLE."
  (list :code code :message message :retryable retryable))

(defun gptel-agent-provider--reject (attempt reason)
  "Reject ATTEMPT with REASON, retaining the first specific diagnosis."
  (unless (gptel-agent-provider--failure attempt)
    (setf (gptel-agent-provider--failure attempt) reason)))

(defun gptel-agent-provider--incomplete-tool ()
  "Describe a tool proposal that must be discarded in its entirety."
  (gptel-agent-provider--problem
   'incomplete-tool-response "Incomplete tool response. No tools from this batch ran." t))

(defun gptel-agent-provider--json-object-p (arguments)
  "Whether ARGUMENTS is a complete JSON object, including an empty one.
A failed parse and an empty object can both become nil in gptel."
  (and (stringp arguments)
       (ignore-errors (hash-table-p (json-parse-string arguments)))))

(defun gptel-agent-provider--failure-detail (attempt error-data)
  "Record the provider's ERROR-DATA on ATTEMPT."
  (let* ((message (if (consp error-data)
                      (string-join
                       (delq nil (mapcar (lambda (key)
                                           (when-let* ((value (plist-get error-data key))
                                                       ((not (eq value :null))))
                                             (format "%s" value)))
                                         '(:type :code :message)))
                       " ")
                    (format "%s" error-data)))
         (case-fold-search t)
         (transient (string-match-p
                     (concat "server[_ -]error\\|internal[_ -]error\\|overloaded\\|"
                             "rate[_ -]limit\\|temporar\\|timeout\\|unavailable\\|"
                             "resource_exhausted\\|\\b\\(429\\|50[0-4]\\)\\b")
                     message)))
    (gptel-agent-provider--reject
     attempt (gptel-agent-provider--problem
              'provider-error (concat "Provider request failed. " message)
              (and transient t)))))

(defun gptel-agent-provider--stop (attempt reason &optional detail)
  "Check ATTEMPT's stop REASON and optional DETAIL."
  (unless (memq reason '(nil :null))
    (cond
     ((member reason '("stop" "end_turn" "stop_sequence" "completed" "STOP"
                       "tool_calls" "function_call" "tool_use"))
      (when (member reason '("tool_calls" "function_call" "tool_use"))
        (setf (gptel-agent-provider--tool-stop attempt) t))
      (unless (eq (gptel-agent-provider--kind attempt) 'chat)
        (setf (gptel-agent-provider--complete attempt) t)))
     ((member reason '("error" "failed" "cancelled" "canceled"))
      (gptel-agent-provider--failure-detail attempt (or detail reason)))
     ((member reason '("in_progress" "queued"))
      (gptel-agent-provider--reject
       attempt (gptel-agent-provider--problem
                'interrupted-stream (format "Responses request ended with status %s." reason) t)))
     (t
      (gptel-agent-provider--reject
       attempt (gptel-agent-provider--problem
                'incomplete-response (format "Incomplete model response (%s)." (or detail reason))))))))

(defun gptel-agent-provider--check-call (attempt call)
  "Reject raw CALL if its serialized arguments cannot be trusted."
  (unless (gptel-agent-provider--json-object-p (plist-get call :arguments))
    (gptel-agent-provider--reject attempt (gptel-agent-provider--incomplete-tool))))

(defun gptel-agent-provider--response-item (attempt item)
  "Check a finished Responses ITEM for ATTEMPT and return its tool ID."
  (let ((status (plist-get item :status))
        (id (plist-get item :call_id)))
    (if (equal (plist-get item :type) "function_call")
        (progn
          (unless (and (or (not status) (equal status "completed"))
                       (stringp id) (not (string-blank-p id)))
            (gptel-agent-provider--reject attempt (gptel-agent-provider--incomplete-tool)))
          (gptel-agent-provider--check-call attempt item)
          id)
      (when (equal (plist-get item :type) "message")
        (push item (gptel-agent-provider--messages attempt)))
      (when (and status (not (equal status "completed")))
        (gptel-agent-provider--reject
         attempt (gptel-agent-provider--problem
                  'incomplete-response (format "Incomplete response item (%s)." status))))
      nil)))

(defun gptel-agent-provider--response-output (attempt output)
  "Record the full OUTPUT declared by the provider for ATTEMPT.
An empty vector explicitly declares zero calls.  Some gateways omit
the field, in which case we still check each streamed item separately."
  (when (vectorp output)
    ;; The terminal output repeats items previously sent as item.done.
    (setf (gptel-agent-provider--messages attempt) nil)
    (let ((reported (make-hash-table :test #'equal)))
      (seq-doseq (item output)
        (when-let* ((id (gptel-agent-provider--response-item attempt item)))
          (when (gethash id reported)
            (gptel-agent-provider--reject attempt (gptel-agent-provider--incomplete-tool)))
          (puthash id item reported)))
      (setf (gptel-agent-provider--reported-calls attempt) reported))))

(defun gptel-agent-provider-final-text (info)
  "Return the answer from phased Responses messages in INFO.
Return nil for ordinary replies, or an empty string for commentary alone.
gptel concatenates all messages, losing the provider's phase distinction."
  (when-let* ((attempt (plist-get info :agent-provider))
              (messages (gptel-agent-provider--messages attempt))
              ((seq-some (lambda (item)
                           (member (plist-get item :phase) '("commentary" "final_answer")))
                         messages)))
    (mapconcat
     (lambda (item)
       (unless (equal (plist-get item :phase) "commentary")
         (mapconcat (lambda (part)
                      (when (equal (plist-get part :type) "output_text")
                        (plist-get part :text)))
                    (plist-get item :content) "")))
     (reverse messages) "")))

(defun gptel-agent-provider--body (attempt response)
  "Observe a parsed RESPONSE for ATTEMPT, including individual Gemini chunks."
  (cond
   ((not (listp response))
    (gptel-agent-provider--reject
     attempt (gptel-agent-provider--problem 'invalid-response "Invalid model response." t)))
   ((and (plist-get response :error) (not (eq (plist-get response :error) :null)))
    (gptel-agent-provider--failure-detail attempt (plist-get response :error)))
   (t
    (pcase (gptel-agent-provider--kind attempt)
      ('chat
       (let* ((choice (map-nested-elt response '(:choices 0)))
              (calls (map-nested-elt choice '(:message :tool_calls))))
         (gptel-agent-provider--stop attempt (plist-get choice :finish_reason))
         (when (vectorp calls)
           (seq-doseq (call calls)
             (gptel-agent-provider--check-call attempt (plist-get call :function))))))
      ('responses
       (gptel-agent-provider--stop attempt (plist-get response :status)
                                   (map-nested-elt response '(:incomplete_details :reason)))
       (gptel-agent-provider--response-output attempt (plist-get response :output)))
      ('anthropic (gptel-agent-provider--stop attempt (plist-get response :stop_reason)))
      ('gemini
       (gptel-agent-provider--stop
        attempt (or (map-nested-elt response '(:promptFeedback :blockReason))
                    (map-nested-elt response '(:candidates 0 :finishReason)))))))))

(defun gptel-agent-provider--parse-response (parse backend response info &rest args)
  "Observe RESPONSE while letting PARSE update INFO for BACKEND and ARGS.
Failed responses sometimes contain null where gptel expects an array.
Keep the original provider diagnostic and let the transport finish normally."
  (if-let* ((attempt (plist-get info :agent-provider)))
      (condition-case nil
          (progn
            (gptel-agent-provider--body attempt response)
            (apply parse backend response info args))
        ((wrong-type-argument args-out-of-range)
         (gptel-agent-provider--reject
          attempt (gptel-agent-provider--problem 'invalid-response "Invalid model response." t))
         nil))
    (apply parse backend response info args)))

(defun gptel-agent-provider--event-data (attempt event data)
  "Collect terminal and tool metadata for ATTEMPT from SSE EVENT and DATA."
  (let ((error-data (plist-get data :error)))
    (cond
     ((or (equal event "error") (and error-data (not (eq error-data :null))))
      (gptel-agent-provider--failure-detail attempt (or error-data data)))
     ((eq (gptel-agent-provider--kind attempt) 'chat)
      (let* ((choice (map-nested-elt data '(:choices 0)))
             (calls (map-nested-elt choice '(:delta :tool_calls))))
        (gptel-agent-provider--stop attempt (plist-get choice :finish_reason))
        (when (vectorp calls)
          (seq-doseq (call calls)
            (when (stringp (map-nested-elt call '(:function :name)))
              (cl-incf (gptel-agent-provider--calls attempt)))))))
     ((member event '("response.completed" "response.failed" "response.incomplete"))
      (let ((response (plist-get data :response)))
        (if (equal event "response.failed")
            (gptel-agent-provider--failure-detail attempt (or (plist-get response :error) "failed"))
          (gptel-agent-provider--stop
           attempt (if (equal event "response.incomplete") "incomplete"
                     (or (plist-get response :status) "completed"))
           (map-nested-elt response '(:incomplete_details :reason)))
          (when (equal event "response.completed")
            (gptel-agent-provider--response-output attempt (plist-get response :output))))))
     ((member event '("response.output_item.added" "response.output_item.done"))
      (let ((item (plist-get data :item)))
        (if (equal event "response.output_item.added")
            (when (equal (plist-get item :type) "function_call")
              (push (plist-get item :call_id) (gptel-agent-provider--pending attempt)))
          (when-let* ((id (gptel-agent-provider--response-item attempt item)))
            (setf (gptel-agent-provider--pending attempt)
                  (delete id (gptel-agent-provider--pending attempt)))
            (cl-incf (gptel-agent-provider--calls attempt))))))
     ((and (equal event "content_block_start")
           (equal (map-nested-elt data '(:content_block :type)) "tool_use"))
      (cl-incf (gptel-agent-provider--calls attempt))
      (setf (gptel-agent-provider--pending attempt) t))
     ((equal event "content_block_stop")
      (setf (gptel-agent-provider--pending attempt) nil))
     ((equal event "message_delta")
      (gptel-agent-provider--stop attempt (map-nested-elt data '(:delta :stop_reason)))))))

(defun gptel-agent-provider--line (attempt end parsed)
  "Inspect one SSE line for ATTEMPT up to END, with gptel at PARSED."
  (cond
   ((looking-at "event: *\\([^ \t\r\n]+\\)")
    (setf (gptel-agent-provider--event attempt) (match-string-no-properties 1)))
   ((looking-at "data: *")
    ;; A terminal marker after a malformed frame is not proof of success.
    ;; gptel rewinds to the unreadable data and never reaches the marker.
    (when (and (> (point) parsed)
               (or (member (gptel-agent-provider--event attempt)
                           '("message_delta" "response.completed"))
                   (looking-at "data: *\\[DONE\\]")))
      (gptel-agent-provider--reject
       attempt (gptel-agent-provider--problem
                'invalid-response "Stream parser stopped before the final event." t)))
    (goto-char (match-end 0))
    (let ((event (gptel-agent-provider--event attempt)))
      (cond
       ((and (eq (gptel-agent-provider--kind attempt) 'chat)
             (looking-at "\\[DONE\\][ \t\r]*$"))
        (setf (gptel-agent-provider--complete attempt) t))
       ;; Skip ordinary text deltas and null finish reasons.  Reparse only
       ;; metadata that gptel drops or normalizes before handing us a call.
       ((or (member event '("error" "response.completed" "response.failed"
                            "response.incomplete" "response.output_item.added" "response.output_item.done"
                            "content_block_start" "content_block_stop" "message_delta"))
            (and (eq (gptel-agent-provider--kind attempt) 'chat)
                 (save-excursion
                   (re-search-forward
                    "\"\\(?:finish_reason\"[ \t]*:[ \t]*\"\\|error\"[ \t]*:\\|tool_calls\"[ \t]*:\\)"
                    end t))))
        (condition-case nil
            (gptel-agent-provider--event-data attempt event (gptel--json-read))
          (error
           (gptel-agent-provider--reject
            attempt (gptel-agent-provider--problem
                     'invalid-response "Malformed event in model response." t))))))
      (setf (gptel-agent-provider--event attempt) nil)))))

(defun gptel-agent-provider--stream-parser (_backend info)
  "Collect stream metadata from curl's current buffer for INFO."
  (when-let* ((attempt (plist-get info :agent-provider)))
    (setf (gptel-agent-provider--stream attempt) t)
    (unless (eq (gptel-agent-provider--kind attempt) 'gemini)
      (save-match-data
        (save-excursion
          (let ((case-fold-search nil)
                (parsed (point)))
            (goto-char (if (eq (current-buffer) (gptel-agent-provider--buffer attempt))
                           (gptel-agent-provider--position attempt)
                         (point-min)))
            (while (search-forward "\n" nil t)
              (save-excursion
                (forward-line -1)
                (gptel-agent-provider--line attempt (line-end-position) parsed)))
            (setf (gptel-agent-provider--buffer attempt) (current-buffer)
                  (gptel-agent-provider--position attempt) (point-max))))))))

(advice-add 'gptel--parse-response :around #'gptel-agent-provider--parse-response)
(advice-add 'gptel-curl--parse-stream :after #'gptel-agent-provider--stream-parser)

(defun gptel-agent-provider--malformed-call-p (call)
  "Whether gptel's parsed CALL lacks a name or object arguments."
  (let ((name (plist-get call :name)))
    (not (and (stringp name) (not (string-blank-p name))
              (plistp (plist-get call :args))))))

(defun gptel-agent-provider--batch-matches-p (reported calls)
  "Match Responses CALLS to the optional REPORTED output in any order.
The terminal event may omit the output, but call IDs must still be unique."
  (let ((seen (make-hash-table :test #'equal)))
    (and (or (null reported) (= (hash-table-count reported) (length calls)))
         (cl-every
          (lambda (call)
            (let ((id (plist-get call :id)))
              (unless (gethash id seen)
                (puthash id t seen)
                (or (null reported)
                    (when-let* ((item (gethash id reported)))
                      (equal (gptel-agent--tool-signature
                              (plist-get item :name)
                              (gptel--json-read-string (plist-get item :arguments)))
                             (gptel-agent--tool-signature
                              (plist-get call :name) (plist-get call :args))))))))
          calls))))

(defun gptel-agent-provider-error (info)
  "Return a diagnostic plist for incomplete INFO, or nil on success.
Only actual streamed parses require stream delimiters.  Check this before
running any tool hooks, even when curl reports a successful exit."
  (when-let* ((attempt (plist-get info :agent-provider)))
    (let ((kind (gptel-agent-provider--kind attempt))
          (calls (plist-get info :tool-use))
          (reported (gptel-agent-provider--reported-calls attempt))
          (complete (gptel-agent-provider--complete attempt)))
      (or (gptel-agent-provider--failure attempt)
          (when (or (and (gptel-agent-provider--tool-stop attempt) (not calls))
                    (and (eq kind 'responses)
                         (not (gptel-agent-provider--batch-matches-p reported calls)))
                    (cl-some #'gptel-agent-provider--malformed-call-p calls))
            (gptel-agent-provider--incomplete-tool))
          (when (gptel-agent-provider--stream attempt)
            (cond
             ((and (eq kind 'responses)
                   (or (plist-get info :partial_json) (and calls (not complete))))
              (gptel-agent-provider--incomplete-tool))
             ((not complete)
              (gptel-agent-provider--problem
               'interrupted-stream "Connection interrupted before the stream completed." t))
             ((or (gptel-agent-provider--pending attempt)
                  (and (not (eq kind 'gemini))
                       (/= (gptel-agent-provider--calls attempt) (length calls))))
              (gptel-agent-provider--incomplete-tool))
             ((and calls (eq kind 'chat))
              (let* ((messages (plist-get (plist-get info :data) :messages))
                     (last (and (length> messages 0) (elt messages (1- (length messages)))))
                     (raw (plist-get last :tool_calls)))
                (unless (and (vectorp raw) (= (length raw) (length calls))
                             (cl-every (lambda (call)
                                         (gptel-agent-provider--json-object-p
                                          (map-nested-elt call '(:function :arguments))))
                                       raw))
                  (gptel-agent-provider--incomplete-tool))))))))))

(provide 'gptel-agent-provider)
;;; gptel-agent-provider.el ends here
