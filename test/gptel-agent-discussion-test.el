;;; gptel-agent-discussion-test.el --- Managed chat lifecycle -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-agent-tools-test)
(require 'gptel-agent-workers-test)
(require 'gptel-agent-discussion)

(defvar gptel-agent-discussion-test--mode #'text-mode)

(cl-defmacro gptel-agent-discussion-test--with-chat (&body body)
  "Run BODY through ordinary gptel-send with only network transport mocked."
  (declare (indent 0))
  `(let* ((parent (generate-new-buffer " *discussion-parent*"))
          (gptel-default-mode gptel-agent-discussion-test--mode)
          (gptel-post-response-functions nil)
          (gptel-post-request-hook nil)
          (gptel-pre-response-hook nil)
          (gptel-log-level nil)
          (gptel-prompt-prefix-alist '((fundamental-mode . "USER> ") (text-mode . "USER> ")))
          (gptel-response-prefix-alist '((fundamental-mode . "ASSISTANT> ") (text-mode . "ASSISTANT> ")))
          (gptel-agent--runs (make-hash-table :test #'equal))
          requests tool-callback (executions 0) fsm chat)
     (unwind-protect
         (cl-letf (((symbol-function 'gptel--update-status) #'ignore)
                   ((symbol-function 'gptel-curl-get-response)
                    (lambda (request) (push request requests)))
                   ((symbol-function 'gptel--url-get-response)
                    (lambda (request) (push request requests))))
           (with-current-buffer parent
             (fundamental-mode)
             (setq-local gptel-backend
                         (or gptel-agent-workers-test--backend
                             (gptel-make-openai "discussion-test" :key "unused"
                                                :host "example.invalid" :stream t :models '(test)))
                         gptel-model 'test gptel-stream gptel-agent-workers-test--stream
                         gptel-use-curl t gptel-mode t gptel-use-tools t
                         gptel-agent-preset nil gptel-confirm-tool-calls nil
                         gptel-pre-tool-call-functions nil gptel-post-tool-call-functions nil
                         gptel-prompt-transform-functions '(gptel-agent--localize-ask-tool
                                                            gptel-agent-discussion--localize)
                         gptel-tools
                         (list (gptel-get-tool "Discussion") (gptel-get-tool "DiscussionControl")
                               (gptel-get-tool "AskUserQuestion")
                               (gptel-make-tool :name "DiscussionDeferred" :async t :include t
                                                :description "Deferred operation" :args nil
                                                :function (lambda (callback) (setq tool-callback callback)))
                               (gptel-make-tool :name "DiscussionMutation" :include t :confirm t
                                                :description "Count executions" :args nil
                                                :function (lambda () (cl-incf executions) "changed"))))
             (insert "USER> Initial parent request")
             (gptel-send)
             (setq fsm gptel-agent-discussion--fsm))
           ,@body)
       ;; Detach owners before killing children so teardown never wakes a model.
       (when (buffer-live-p parent)
         (dolist (child (buffer-local-value 'gptel-agent-discussion--children parent))
           (setf (gptel-agent-discussion--chat-owner child) nil)
           (when (buffer-live-p (gptel-agent-discussion--chat-buffer child))
             (kill-buffer (gptel-agent-discussion--chat-buffer child))))
         (kill-buffer parent)))))

(defun gptel-agent-discussion-test--spawn (fsm parent &optional prompt)
  "Call Discussion through FSM's actual backend and tool dispatch in PARENT."
  (gptel-agent-workers-test--tool
   fsm "Discussion" (list :title "Independent chat" :prompt (or prompt "Child request")))
  (car (buffer-local-value 'gptel-agent-discussion--children parent)))

(defun gptel-agent-discussion-test--control (fsm action &optional chat message request-id ids offset)
  "Run the request-local management tool in FSM and return its synchronous result."
  (let ((tool (cl-find "DiscussionControl" (plist-get (gptel-fsm-info fsm) :tools)
                       :key #'gptel-tool-name :test #'equal)) result)
    (funcall (gptel-tool-function tool) (lambda (text) (setq result text))
             action (and chat (gptel-agent-discussion--chat-id chat)) message request-id ids offset)
    result))

(defun gptel-agent-discussion-test--buffer-text (buffer)
  "Return BUFFER's visible transcript."
  (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max))))

(defun gptel-agent-discussion-test--family-tag (buffer)
  "Return the shared ID in brackets, which must occur once in BUFFER's name."
  (let ((name (buffer-name buffer))
        (case-fold-search nil)
        (regexp (rx "[" (= 8 (any "0-9a-f")) "]")))
    (should (string-match regexp name))
    (let ((tag (match-string 0 name)))
      (should-not (string-match-p regexp name (match-end 0)))
      tag)))

(ert-deftest gptel-agent-discussion-same-titles-follow-the-owning-chat ()
  (gptel-agent-discussion-test--with-chat
    (let ((owner parent) (owner-fsm fsm))
      (gptel-agent-discussion-test--with-chat
        (gptel-agent-discussion-test--spawn fsm parent)
        ;; A request callback may run while a different main chat is current.
        (with-current-buffer parent
          (let* ((first (gptel-agent-discussion-test--spawn owner-fsm owner))
                 (second (gptel-agent-discussion-test--spawn owner-fsm owner))
                 (tag (gptel-agent-discussion-test--family-tag owner))
                 (name (format "*gptel:%s Independent chat*" tag)))
            (should-not (equal tag (gptel-agent-discussion-test--family-tag parent)))
            (should (equal name (buffer-name (gptel-agent-discussion--chat-buffer first))))
            (should (equal (concat name "<2>")
                           (buffer-name (gptel-agent-discussion--chat-buffer second))))))))))

(ert-deftest gptel-agent-discussion-startup-failure-releases-owner ()
  (dolist (entrypoint '(send request))
    (dolist (failure '(error quit))
      (ert-info ((format "Entrypoint: %s, failure: %s" entrypoint failure))
        (gptel-agent-discussion-test--with-chat
         (gptel-agent-workers-test--answer fsm "Initial request finished")
         (with-current-buffer parent
           (goto-char (point-max))
           (insert "Retry this user draft")
           (let* ((transforms gptel-prompt-transform-functions)
                  (count (length requests))
                  failed-fsm
                  (fail-transform
                   (lambda (request)
                     (setq failed-fsm request)
                     (signal failure '("Prompt transform failed")))))
             (setq-local gptel-prompt-transform-functions
                         (append transforms (list fail-transform)))
             (should
              (equal
               (condition-case err
                   (if (eq entrypoint 'send)
                       (gptel-send)
                     (gptel-request nil
                       :fsm (gptel-make-fsm :table gptel-send--transitions
                                            :handlers gptel-send--handlers)
                       :transforms gptel-prompt-transform-functions))
                 ((error quit) err))
               (list failure "Prompt transform failed")))
             (should (gptel-fsm-p failed-fsm))
             (should-not (gptel-agent-discussion--active-p failed-fsm))
             (should (eq (gptel-fsm-state failed-fsm)
                         (if (eq failure 'quit) 'ABRT 'ERRS)))
             (should gptel-agent-discussion--paused)
             (should-not gptel-agent--worker-requests)
             (should (= count (length requests)))
             (should (string-match-p "Retry this user draft" (buffer-string)))
             (setq-local gptel-prompt-transform-functions transforms)
             (gptel-send)
             (should (= (1+ count) (length requests)))
             (should (gptel-agent-discussion--active-p gptel-agent-discussion--fsm))
             (should-not (eq failed-fsm gptel-agent-discussion--fsm))
             (should (string-match-p
                      "Retry this user draft"
                      (gptel-agent-workers-test--data gptel-agent-discussion--fsm))))))))))

(ert-deftest gptel-agent-discussion-running-owner-send-has-actionable-error ()
  (gptel-agent-discussion-test--with-chat
   (with-current-buffer parent
     (let ((count (length requests))
           (error (should-error (gptel-send) :type 'user-error)))
       (should (string-match-p "gptel-abort" (error-message-string error)))
       (should-not (string-match-p "gptel-agent-discussion-send"
                                   (error-message-string error)))
       (should (= count (length requests)))
       (should (eq fsm gptel-agent-discussion--fsm))
       (should (gptel-agent-discussion--active-p fsm))))))

(ert-deftest gptel-agent-discussion-startup-cleanup-error-releases-owner ()
  (gptel-agent-discussion-test--with-chat
   (gptel-agent-workers-test--answer fsm "Initial request finished")
   (with-current-buffer parent
     (let ((transforms gptel-prompt-transform-functions)
           (kill (symbol-function 'kill-buffer))
           prompt failed-fsm)
       (unwind-protect
           (progn
             (setq-local
              gptel-prompt-transform-functions
              (append transforms
                      (list (lambda (request)
                              (setq prompt (current-buffer)
                                    failed-fsm request)
                              (error "Original startup failure")))))
             (cl-letf (((symbol-function 'kill-buffer)
                        (lambda (&optional buffer)
                          (if (eq buffer prompt)
                              (error "Prompt cleanup failure")
                            (funcall kill buffer)))))
               (should
                (equal (should-error (gptel-send))
                       '(error "Original startup failure"))))
             (should-not (gptel-agent-discussion--active-p failed-fsm))
             (should-not gptel-agent--worker-requests)
             (setq-local gptel-prompt-transform-functions transforms)
             (gptel-send)
             (should (gptel-agent-discussion--active-p gptel-agent-discussion--fsm))
             (should-not (eq failed-fsm gptel-agent-discussion--fsm)))
         (when (buffer-live-p prompt) (kill-buffer prompt)))))))

(ert-deftest gptel-agent-discussion-rejected-concurrent-request-preserves-owner ()
  (gptel-agent-discussion-test--with-chat
   (with-current-buffer parent
     (let ((count (length requests))
           (rejected-fsm (gptel-make-fsm :table gptel-send--transitions
                                        :handlers gptel-send--handlers)))
       (unwind-protect
           (progn
             (should-error
              (gptel-request nil :fsm rejected-fsm
                :transforms gptel-prompt-transform-functions)
              :type 'user-error)
             (should (= count (length requests)))
             (should (eq fsm gptel-agent-discussion--fsm))
             (should (gptel-agent-discussion--active-p fsm)))
         ;; Rejection precedes monitoring, so gptel still owns this prompt.
         (let ((prompt (plist-get (gptel-fsm-info rejected-fsm) :data)))
           (when (buffer-live-p prompt) (kill-buffer prompt))))))))

(ert-deftest gptel-agent-discussion-independent-completion-and-followup ()
  (dolist (backend (list (gptel-make-openai "d-openai" :key "unused" :models '(test) :stream t)
                         (gptel-make-openai-responses "d-responses" :key "unused" :models '(test) :stream t)
                         (gptel-make-anthropic "d-anthropic" :key "unused" :models '(test) :stream t)
                         (gptel-make-gemini "d-gemini" :key "unused" :models '(test) :stream t)))
    (dolist (stream '(nil t))
      (let ((gptel-agent-workers-test--backend backend)
            (gptel-agent-workers-test--stream stream))
        (gptel-agent-discussion-test--with-chat
         (setq chat (gptel-agent-discussion-test--spawn fsm parent))
         (let* ((child (gptel-agent-discussion--chat-buffer chat))
                (child-fsm (gptel-agent-discussion--chat-fsm chat)))
           (should (buffer-local-value 'gptel-mode child))
           (should-not (string-match-p "Initial parent request"
                                       (gptel-agent-workers-test--data child-fsm)))
           (gptel-agent-workers-test--answer fsm "Parent can finish now" stream)
           (should (eq (gptel-fsm-state fsm) 'DONE))
           (should (gptel-agent-discussion--live-p chat child-fsm))
           (gptel-agent-workers-test--answer child-fsm "CHILD-COMPLETION" stream)
           (should (eq (gptel-agent-discussion--chat-state chat) 'idle))
           (let ((count (length requests)))
             (gptel-agent-discussion--flush parent)
             (should (= count (length requests))))
           (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
           (should (eq (gptel-fsm-state fsm) 'DONE))
           (should-not (string-match-p "CHILD-COMPLETION" (gptel-agent-discussion-test--buffer-text parent)))
           (with-current-buffer parent
             (goto-char (point-max)) (insert "Ask the child for an update") (gptel-send)
             (setq fsm gptel-agent-discussion--fsm))
           (should (string-match-p "queued"
                                   (gptel-agent-discussion-test--control
                                    fsm "send" chat "FOLLOW-UP: please report your progress")))
           (gptel-agent-discussion--flush child)
           (should (= 2 (gptel-agent-discussion--chat-turn chat)))
           (setq child-fsm (gptel-agent-discussion--chat-fsm chat))
           (let ((data (gptel-agent-workers-test--data child-fsm)))
             (should (string-match-p "Child request" data))
             (should (string-match-p "CHILD-COMPLETION" data))
             (should (string-match-p "FOLLOW-UP" data)))
           (gptel-agent-workers-test--answer fsm "Parent can finish again" stream)
           (gptel-agent-workers-test--tool child-fsm "DiscussionReport" '(:message "CHOSEN-REPORT"))
           (gptel-agent-workers-test--answer child-fsm "LOCAL-FOLLOW-UP" stream)
           (gptel-agent-discussion--flush parent)
           (setq fsm (buffer-local-value 'gptel-agent-discussion--fsm parent))
           (should (gptel-agent-discussion--active-p fsm))
           (should (= 1 (gptel-agent-workers-test--count "CHOSEN-REPORT"
                                                        (gptel-agent-workers-test--data fsm))))
           (should (string-match-p "CHOSEN-REPORT" (gptel-agent-discussion-test--buffer-text parent)))
           (should-not (string-match-p "LOCAL-FOLLOW-UP" (gptel-agent-workers-test--data fsm)))))))))

(ert-deftest gptel-agent-discussion-steering-waits-for-tool-results ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let ((child-fsm (gptel-agent-discussion--chat-fsm chat)))
     (gptel-agent-workers-test--tool child-fsm "DiscussionDeferred" nil)
     (let ((count (length requests)))
       (gptel-agent-discussion-test--control fsm "send" chat "STEERING-CORRECTION")
       (gptel-agent-discussion--flush (gptel-agent-discussion--chat-buffer chat))
       (should (= count (length requests)))
       (funcall tool-callback "DEFERRED-RESULT")
       (should (= (1+ count) (length requests))))
     (let ((data (gptel-agent-workers-test--data child-fsm)))
       (should (< (string-match "DEFERRED-RESULT" data) (string-match "STEERING-CORRECTION" data))))
     (should (= 1 (gptel-agent-discussion--chat-turn chat))))))

(ert-deftest gptel-agent-discussion-parent-and-child-drafts-survive ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (gptel-agent-workers-test--answer fsm "Parent done")
   (with-current-buffer parent (goto-char (point-max)) (insert "UNSENT-DRAFT"))
   (gptel-agent-workers-test--tool (gptel-agent-discussion--chat-fsm chat)
                                 "DiscussionReport" '(:message "Chosen child report"))
   (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "Child done")
   (let ((count (length requests)))
     (gptel-agent-discussion--flush parent)
     (should (= count (length requests)))
     (should (buffer-local-value 'gptel-agent-discussion--inbox parent)))
   (with-current-buffer parent (goto-char (point-max)) (gptel-send)
                        (setq fsm gptel-agent-discussion--fsm))
   (should (string-match-p "UNSENT-DRAFT" (gptel-agent-workers-test--data fsm)))
   (should (string-match-p "Chosen child report" (gptel-agent-workers-test--data fsm)))
   (should-not (string-match-p "Child done" (gptel-agent-workers-test--data fsm)))
   (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
     (goto-char (point-max)) (insert "CHILD-DRAFT"))
   (gptel-agent-discussion-test--control fsm "send" chat "Parent followup")
   (let ((count (length requests)))
     (gptel-agent-discussion--flush (gptel-agent-discussion--chat-buffer chat))
     (should (= count (length requests))))))

(ert-deftest gptel-agent-discussion-narrowed-draft-detection ()
  (dolist (draft '("" " \n\t" "UNSENT-DRAFT"))
    (with-temp-buffer
      (insert "Earlier history\n")
      (setq gptel-agent-discussion--draft-start (point-marker))
      (insert draft)
      (dolist (end (list (1- gptel-agent-discussion--draft-start)
                        (marker-position gptel-agent-discussion--draft-start)))
        (save-restriction
          (narrow-to-region 2 end)
          (goto-char 3)
          (should (eq (not (null (gptel-agent-discussion--draft-p)))
                      (equal draft "UNSENT-DRAFT")))
          (should (= (point-min) 2))
          (should (= (point-max) end))
          (should (= (point) 3)))))))

(ert-deftest gptel-agent-discussion-narrowed-reports-stay-queued ()
  (dolist (restriction '(before-draft at-draft history-hidden))
    (ert-info ((format "Restriction: %s" restriction))
      (gptel-agent-discussion-test--with-chat
       (setq chat (gptel-agent-discussion-test--spawn fsm parent))
       (gptel-agent-workers-test--answer fsm "Parent done")
       (with-current-buffer parent
         (unless (eq restriction 'history-hidden)
           (goto-char (point-max)) (insert "UNSENT-DRAFT"))
         (let ((text (buffer-string)) (count (length requests)))
           (narrow-to-region
            (if (eq restriction 'history-hidden) 10 (point-min))
            (pcase restriction
              ('before-draft (1- gptel-agent-discussion--draft-start))
              ('at-draft gptel-agent-discussion--draft-start)
              (_ (point-max))))
           (goto-char (+ (point-min) 2))
           (let ((bounds (list (point-min) (point-max) (point))))
             (gptel-agent-discussion--emit chat 'report "QUEUED-REPORT")
             (let ((timer gptel-agent-discussion--timer))
               (should (timerp timer))
               (gptel-agent-discussion--flush parent)
               (should-not (memq timer timer-list)))
             (should (= count (length requests)))
             (should (eq fsm gptel-agent-discussion--fsm))
             (should (= 1 (length gptel-agent-discussion--inbox)))
             (should-not gptel-agent-discussion--timer)
             (should (equal bounds (list (point-min) (point-max) (point))))
             (widen)
             (should (equal text (buffer-string))))))))))

(ert-deftest gptel-agent-discussion-narrowed-resume-needs-full-context ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (gptel-agent-workers-test--answer fsm "Parent done")
   (with-current-buffer parent
     (goto-char (point-max)) (insert "UNSENT-DRAFT")
     (narrow-to-region 10 gptel-agent-discussion--draft-start)
     (goto-char 12)
     (gptel-agent-discussion--emit chat 'report "RESUMED-REPORT")
     (gptel-agent-discussion--flush parent)
     (setq gptel-agent-discussion--paused t)
     (let ((count (length requests))
           (bounds (list (point-min) (point-max) (point))))
       (should (string-match-p
                "[Ww]iden"
                (error-message-string
                 (should-error (gptel-agent-discussion-resume) :type 'user-error))))
       (should gptel-agent-discussion--paused)
       (should-not gptel-agent-discussion--timer)
       (should (= 1 (length gptel-agent-discussion--inbox)))
       (should (= count (length requests)))
       (should (equal bounds (list (point-min) (point-max) (point))))
       (widen)
       (should-error (gptel-agent-discussion-resume) :type 'user-error)
       (should gptel-agent-discussion--paused)
       (delete-region gptel-agent-discussion--draft-start (point-max))
       (goto-char 12)
       (gptel-agent-discussion-resume)
       (should-not gptel-agent-discussion--paused)
       (gptel-agent-discussion--flush parent)
       (should (= (1+ count) (length requests)))
       (should (= (point) 12))
       (should-not gptel-agent-discussion--inbox)
       (let ((data (gptel-agent-workers-test--data gptel-agent-discussion--fsm)))
         (should (string-match-p "Initial parent request" data))
         (should (string-match-p "Parent done" data))
         (should-not (string-match-p "UNSENT-DRAFT" data))
         (should (= 1 (gptel-agent-workers-test--count "RESUMED-REPORT" data))))
       (gptel-agent-discussion--flush parent)
       (should (= (1+ count) (length requests)))))))

(ert-deftest gptel-agent-discussion-narrowed-terminal-keeps-draft-boundary ()
  (dolist (state '(DONE ABRT ERRS))
    (ert-info ((format "Terminal state: %s" state))
      (gptel-agent-discussion-test--with-chat
       (let* (draft-start
              ;; Narrow after ordinary response finalization, before Discussion
              ;; records its boundary, as a user post-response hook can do.
              (gptel-post-response-functions
               (list (lambda (&rest _)
                       (setq draft-start (point-max))
                       (narrow-to-region 2 12)
                       (goto-char 4)))))
         (pcase state
           ('DONE (gptel-agent-workers-test--answer fsm "Parent done"))
           ('ABRT (gptel-abort parent))
           ('ERRS (setf (plist-get (gptel-fsm-info fsm) :error) "Test error")
                  (gptel--fsm-transition fsm 'ERRS)))
         (with-current-buffer parent
           (should (eq (gptel-fsm-state fsm) state))
           (should (= gptel-agent-discussion--draft-start draft-start))
           (should-not (gptel-agent-discussion--draft-p))
           (should (equal (list (point-min) (point-max) (point)) '(2 12 4)))
           (widen)
           (should-not (gptel-agent-discussion--draft-p))
           (goto-char (point-max)) (insert "NEW-DRAFT")
           (should (gptel-agent-discussion--draft-p))))))))

(ert-deftest gptel-agent-discussion-user-sends-ordinary-followup ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (gptel-agent-workers-test--answer fsm "Parent done")
   (let ((child (gptel-agent-discussion--chat-buffer chat)))
     (with-current-buffer child (should-error (gptel-send) :type 'user-error))
     (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "First answer")
     (with-current-buffer child (goto-char (point-max)) (insert "Direct user followup") (gptel-send))
     (should (= 2 (gptel-agent-discussion--chat-turn chat)))
     (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "Second answer")
     (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
     (let ((count (length requests)))
       (gptel-agent-discussion--flush parent)
       (should (= count (length requests))))
     (should (eq (gptel-fsm-state fsm) 'DONE)))))

(ert-deftest gptel-agent-discussion-direct-steering-identifies-the-user ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let ((child (gptel-agent-discussion--chat-buffer chat))
         (child-fsm (gptel-agent-discussion--chat-fsm chat)))
     (gptel-agent-workers-test--tool child-fsm "DiscussionDeferred" nil)
     (with-current-buffer child
       (gptel-agent-discussion-send "USER-STEERING"))
     (gptel-agent-discussion-test--control fsm "send" chat "MANAGER-STEERING")
     (funcall tool-callback "Deferred result")
     (let ((text (gptel-agent-discussion-test--buffer-text child)))
       (should (string-match-p "Message from the user in this discussion:\nUSER-STEERING" text))
       (should (string-match-p "Message from the managing conversation:\nMANAGER-STEERING" text)))
     (gptel-agent-workers-test--answer child-fsm "Local answer")
     (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent)))))

(ert-deftest gptel-agent-discussion-report-validates-message-and-request-lifetime ()
  (gptel-agent-discussion-test--with-chat
   (should-not (cl-find "DiscussionReport" (plist-get (gptel-fsm-info fsm) :tools)
                        :key #'gptel-tool-name :test #'equal))
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let* ((child (gptel-agent-discussion--chat-buffer chat))
          (child-fsm (gptel-agent-discussion--chat-fsm chat))
          (report (gptel-tool-function
                   (cl-find "DiscussionReport" (plist-get (gptel-fsm-info child-fsm) :tools)
                            :key #'gptel-tool-name :test #'equal))))
     (dolist (invalid '(nil "" " \n\t" 12))
       (should (string-prefix-p "Error:" (funcall report invalid))))
     (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
     (gptel-agent-workers-test--answer child-fsm "First answer")
     (should (string-prefix-p "Error:" (funcall report "Late report")))
     (with-current-buffer child (goto-char (point-max)) (insert "New user turn") (gptel-send))
     (should (string-prefix-p "Error:" (funcall report "Old request during new turn")))
     (setq report (gptel-tool-function
                   (cl-find "DiscussionReport"
                            (plist-get (gptel-fsm-info (gptel-agent-discussion--chat-fsm chat)) :tools)
                            :key #'gptel-tool-name :test #'equal)))
     (gptel-agent-discussion--close chat)
     (should (string-prefix-p "Error:" (funcall report "Closed report")))
     (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
     (with-current-buffer child (goto-char (point-max)) (insert "Ordinary chat now") (gptel-send))
     (should-not (cl-find "DiscussionReport"
                          (plist-get (gptel-fsm-info (car requests)) :tools)
                          :key #'gptel-tool-name :test #'equal)))))

(ert-deftest gptel-agent-discussion-nested-reports-go-only-to-immediate-owner ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let* ((child (gptel-agent-discussion--chat-buffer chat))
          (child-fsm (gptel-agent-discussion--chat-fsm chat))
          (nested (progn
                    (gptel-agent-discussion-test--spawn child-fsm child)
                    (when-let* ((pending (car (gptel-agent-discussion--chat-pending chat))))
                      (gptel--accept-tool-calls (gptel-agent-discussion--interaction-calls pending)))
                    (car (buffer-local-value 'gptel-agent-discussion--children child))))
          (nested-fsm (gptel-agent-discussion--chat-fsm nested)))
     (unwind-protect
         (progn
           (gptel-agent-workers-test--tool nested-fsm "DiscussionReport" '(:message "NESTED-REPORT"))
           (gptel-agent-workers-test--answer nested-fsm "Local nested answer")
           (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
           (let ((event (car (buffer-local-value 'gptel-agent-discussion--inbox child))))
             (should (equal (plist-get event :discussion-id) (gptel-agent-discussion--chat-id nested)))
             (should (equal (plist-get event :text) "NESTED-REPORT")))
           (should (string-match-p "NESTED-REPORT"
                                   (gptel-agent-discussion-test--control child-fsm "wait")))
           (gptel-agent-workers-test--answer child-fsm "Local child answer")
           (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent)))
       (kill-buffer (gptel-agent-discussion--chat-buffer nested))))))

(ert-deftest gptel-agent-discussion-reports-wait-for-parent-tool-results ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (gptel-agent-workers-test--tool fsm "DiscussionDeferred" nil)
   (gptel-agent-workers-test--tool (gptel-agent-discussion--chat-fsm chat)
                                 "DiscussionReport" '(:message "CHOSEN-UPDATE"))
   (let ((count (length requests)))
     (gptel-agent-discussion--flush parent)
     (should (= count (length requests))))
   (funcall tool-callback "PARENT-TOOL-RESULT")
   (let ((data (gptel-agent-workers-test--data fsm)))
     (should (< (string-match "PARENT-TOOL-RESULT" data) (string-match "CHOSEN-UPDATE" data)))
     (should (= 1 (gptel-agent-workers-test--count "CHOSEN-UPDATE" data))))))

(ert-deftest gptel-agent-discussion-silent-completion-does-not-wake-waiter ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (gptel-agent-workers-test--tool fsm "DiscussionControl" '(:action "wait"))
   (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "LOCAL-RESULT")
   (let ((count (length requests)))
     (gptel-agent-discussion--flush parent)
     (should (= count (length requests))))
   (should (eq (gptel-fsm-state fsm) 'TOOL))
   (let ((waiter (car (buffer-local-value 'gptel-agent-discussion--waiters parent))))
     (funcall (timer--function (nth 3 waiter))))
   (should (string-match-p "status: timeout" (gptel-agent-workers-test--data fsm)))
   (should-not (string-match-p "LOCAL-RESULT" (gptel-agent-workers-test--data fsm)))))

(ert-deftest gptel-agent-discussion-terminal-alerts-stay-local ()
  (dolist (outcome '(failed cancelled closed killed))
    (gptel-agent-discussion-test--with-chat
     (setq chat (gptel-agent-discussion-test--spawn fsm parent))
     (gptel-agent-workers-test--answer fsm "Parent finished")
     (gptel-agent-discussion--flush parent)
     (let ((child (gptel-agent-discussion--chat-buffer chat))
           (child-fsm (gptel-agent-discussion--chat-fsm chat))
           (count (length requests)))
       (pcase outcome
         ('failed
          (setf (plist-get (gptel-fsm-info child-fsm) :error) "LOCAL-FAILURE")
          (gptel--fsm-transition child-fsm 'ERRS)
          (should (string-match-p "LOCAL-FAILURE" (gptel-agent-discussion--read chat 0))))
         ('cancelled (gptel-abort child))
         ('closed (gptel-agent-discussion--close chat))
         ('killed (kill-buffer child)))
       (should (eq (gptel-agent-discussion--chat-state chat)
                   (if (eq outcome 'killed) 'closed outcome)))
       (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
       (should-not (buffer-local-value 'gptel-agent-discussion--timer parent))
       (gptel-agent-discussion--flush parent)
       (should (= count (length requests)))))))

(ert-deftest gptel-agent-discussion-question-one-winner-and-stale-answer ()
  (dolist (user-first '(nil t))
    (gptel-agent-discussion-test--with-chat
     (setq chat (gptel-agent-discussion-test--spawn fsm parent))
     (let ((child-fsm (gptel-agent-discussion--chat-fsm chat)))
       (gptel-agent-workers-test--tool
        child-fsm "AskUserQuestion"
        '(:questions [(:question "Which color?" :choices [(:value "Blue") (:value "Red")])]))
       (should-not (gptel-agent-discussion--chat-pending chat))
       (gptel-agent-workers-test--tool child-fsm "AskUserQuestion" '(:action "wait"))
       (let* ((pending (car (gptel-agent-discussion--chat-pending chat)))
              (id (gptel-agent-discussion--interaction-id pending))
              (ov (car (gptel-agent-discussion--interaction-overlays pending)))
              (ui-callback (overlay-get ov 'gptel-ask--callback))
              (count (length requests)))
         (should (eq (gptel-agent-discussion--chat-state chat) 'waiting-for-question))
         (gptel-agent-discussion--flush parent)
         (should (= count (length requests)))
         (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
         (should (string-match-p "Which color?"
                                 (gptel-agent-discussion-test--control fsm "read" chat)))
         (if user-first
             (progn (funcall ui-callback "Blue from user")
                    (should (string-prefix-p "Error:" (gptel-agent-discussion-test--control
                                                       fsm "answer" chat "Red" id))))
           (should (equal "Question answered." (gptel-agent-discussion-test--control
                                                fsm "answer" chat "Blue from parent" id)))
           (funcall ui-callback "Late user callback"))
         (should (= (1+ count) (length requests)))
         (should-not (overlay-buffer ov))
         (should-not (gptel-agent-discussion--chat-pending chat))
         (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent)))))))

(ert-deftest gptel-agent-discussion-early-final-keeps-question-answerable ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let ((child-fsm (gptel-agent-discussion--chat-fsm chat)))
     (gptel-agent-workers-test--tool
      child-fsm "AskUserQuestion"
      '(:questions [(:question "Which color?" :choices [(:value "Blue")])]))
     (gptel-agent-workers-test--answer child-fsm "Premature answer")
     (should (eq (gptel-fsm-state child-fsm) 'AGQA))
     (should (eq (gptel-agent-discussion--chat-state chat) 'waiting-for-question))
     (let* ((pending (car (gptel-agent-discussion--chat-pending chat)))
            (id (gptel-agent-discussion--interaction-id pending))
            (count (length requests)))
       (should (equal "Question answered."
                      (gptel-agent-discussion-test--control
                       fsm "answer" chat "Blue from parent" id)))
       (should-not (gptel-agent-discussion--chat-pending chat))
       (gptel-agent-workers-test--wake child-fsm)
       (should (= (1+ count) (length requests)))
       (should (eq (gptel-fsm-state child-fsm) 'WAIT))
       (should (string-match-p "Blue from parent"
                               (gptel-agent-workers-test--data child-fsm)))
       (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
         (save-excursion
           (goto-char (point-min))
           (search-forward "Blue from parent")
           (should-not (get-text-property (1- (point)) 'gptel))))
       (should (string-prefix-p "Error:" (gptel-agent-discussion-test--control
                                         fsm "answer" chat "Stale" id)))))))

(ert-deftest gptel-agent-discussion-approvals-stay-in-child-with-echo-notice ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let* ((child (gptel-agent-discussion--chat-buffer chat))
          (child-fsm (gptel-agent-discussion--chat-fsm chat))
          (parent-text (gptel-agent-discussion-test--buffer-text parent)) notices)
     (with-current-buffer child (setq-local gptel-confirm-tool-calls 'auto))
     (cl-letf (((symbol-function 'message)
                (lambda (format-string &rest args)
                  (push (apply #'format-message format-string args) notices))))
       (gptel-agent-workers-test--tool child-fsm "DiscussionMutation" nil))
     (should (cl-some (lambda (notice)
                       (string-match-p
                        (regexp-quote (concat "Tool approval waiting in " (buffer-name child))) notice))
                     notices))
     (let* ((pending (car (gptel-agent-discussion--chat-pending chat)))
            (id (gptel-agent-discussion--interaction-id pending))
            (calls (gptel-agent-discussion--interaction-calls pending)))
       (should (= 0 executions))
       (let ((count (length requests)))
         (gptel-agent-discussion--flush parent)
         (should (= count (length requests))))
       (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
       (should (= 1 (length (gptel-agent-discussion--interaction-overlays pending))))
       (dolist (action '("request_approval" "reject"))
         (should-not (member action (append (plist-get (car (gptel-tool-args
                                                            (gptel-get-tool "DiscussionControl"))) :enum) nil)))
         ;; Old request schemas must not move or resolve this approval either.
         (should (string-prefix-p "Error: Approve or reject tool calls in discussion buffer"
                                  (gptel-agent-discussion-test--control fsm action chat nil id))))
       (should (= 0 executions))
       (should (gptel-agent-discussion--pending pending))
       (should (= 1 (length (gptel-agent-discussion--interaction-overlays pending))))
       (should (equal parent-text (gptel-agent-discussion-test--buffer-text parent)))
       (with-current-buffer parent
         (should-not (cl-some (lambda (ov) (overlay-get ov 'gptel-tool))
                              (overlays-in (point-min) (point-max)))))
       (let ((overlays (copy-sequence (gptel-agent-discussion--interaction-overlays pending))))
         (should (eq (overlay-buffer (car overlays)) child))
         ;; Native user acceptance.  Stale callbacks cannot run the tool again.
         (with-current-buffer child (gptel--accept-tool-calls calls (car overlays)))
         (should (= 1 executions))
         (gptel--accept-tool-calls calls)
         (should (= 1 executions))
         (should (cl-every (lambda (ov) (not (overlay-buffer ov))) overlays)))
       (should (string-prefix-p "Error:" (gptel-agent-discussion-test--control
                                          fsm "request_approval" chat nil id)))))))

(ert-deftest gptel-agent-discussion-close-invalidates-approvals-and-late-callbacks ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let* ((child (gptel-agent-discussion--chat-buffer chat))
          (child-fsm (gptel-agent-discussion--chat-fsm chat)))
     (with-current-buffer child (setq-local gptel-confirm-tool-calls 'auto))
     (gptel-agent-workers-test--tool child-fsm "DiscussionMutation" nil)
     (let* ((pending (car (gptel-agent-discussion--chat-pending chat)))
            (calls (gptel-agent-discussion--interaction-calls pending)))
       (gptel-agent-discussion-test--control fsm "close" chat)
       (gptel--accept-tool-calls calls)
       (should (= 0 executions))
       (should-not (gptel-agent-discussion--chat-pending chat))))
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let ((child (gptel-agent-discussion--chat-buffer chat))
         (child-fsm (gptel-agent-discussion--chat-fsm chat)))
     (gptel-agent-workers-test--tool child-fsm "DiscussionDeferred" nil)
     (gptel-agent-discussion-test--control fsm "close" chat)
     (let ((count (length requests)))
       (funcall tool-callback "Late completion")
       (should (= count (length requests))))
     (should (eq (gptel-agent-discussion--chat-state chat) 'closed))
     (should (buffer-live-p child))
     (should-not (buffer-local-value 'gptel-agent-discussion--self child)))))

(ert-deftest gptel-agent-discussion-read-does-not-consume-and-wait-consumes-once ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (gptel-agent-workers-test--tool (gptel-agent-discussion--chat-fsm chat)
                                 "DiscussionReport" '(:message "WAIT-REPORT"))
   (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "Local answer")
   (should (string-match-p "WAIT-REPORT" (gptel-agent-discussion-test--control fsm "read" chat)))
   (should (string-match-p "WAIT-REPORT" (gptel-agent-discussion-test--control fsm "wait")))
   (should (string-match-p "no_eligible_work" (gptel-agent-discussion-test--control fsm "wait")))
   (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
   (should (string-prefix-p "Error:" (gptel-agent-discussion-test--control fsm "wait" nil nil nil ["foreign"])))))

(ert-deftest gptel-agent-discussion-waiter-wakes-from-explicit-report ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (gptel-agent-workers-test--tool fsm "DiscussionControl" '(:action "wait"))
   (should (eq (gptel-fsm-state fsm) 'TOOL))
   (gptel-agent-workers-test--tool (gptel-agent-discussion--chat-fsm chat)
                                 "DiscussionReport" '(:message "WAITED-REPORT"))
   (gptel-agent-discussion--flush parent)
   (should (eq (gptel-fsm-state fsm) 'WAIT))
   (should (= 1 (gptel-agent-workers-test--count "WAITED-REPORT" (gptel-agent-workers-test--data fsm))))
   (should-not (buffer-local-value 'gptel-agent-discussion--waiters parent))))

(ert-deftest gptel-agent-discussion-narrowed-waiter-preserves-history ()
  (dolist (delivery '(report timeout closed))
    (ert-info ((format "Waiter delivery: %s" delivery))
      (gptel-agent-discussion-test--with-chat
       (setq chat (gptel-agent-discussion-test--spawn fsm parent))
       (gptel-agent-workers-test--tool fsm "DiscussionControl" '(:action "wait"))
       (should (eq (gptel-fsm-state fsm) 'TOOL))
       (with-current-buffer parent
         (let ((before (buffer-string)) (end (point-max)) (count (length requests))
               (text (pcase delivery
                       ('report "NARROWED-WAITED-REPORT")
                       ('timeout "status: timeout")
                       ('closed "status: no_eligible_work"))))
           (narrow-to-region 2 12)
           (goto-char 4)
           (pcase delivery
             ('report (gptel-agent-discussion--emit chat 'report text))
             ('timeout (funcall (timer--function (nth 3 (car gptel-agent-discussion--waiters)))))
             ('closed (gptel-agent-discussion--close chat)))
           (gptel-agent-discussion--flush parent)
           (should (eq (gptel-fsm-state fsm) 'WAIT))
           (should (= (1+ count) (length requests)))
           (should-not gptel-agent-discussion--waiters)
           (should-not gptel-agent-discussion--inbox)
           (should (equal (list (point-min) (point-max) (point)) '(2 12 4)))
           (save-restriction
             (widen)
             (should (equal before (buffer-substring (point-min) end)))
             (should (string-match-p text (buffer-substring end (point-max)))))
           (let ((data (gptel-agent-workers-test--data fsm)))
             (should (string-match-p "Initial parent request" data))
             (should (= 1 (gptel-agent-workers-test--count text data))))))))))

(ert-deftest gptel-agent-discussion-owner-abort-pauses-notifications-child-survives ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (gptel-abort parent)
   (should (gptel-agent-discussion--live-p chat (gptel-agent-discussion--chat-fsm chat)))
   (gptel-agent-workers-test--tool (gptel-agent-discussion--chat-fsm chat)
                                 "DiscussionReport" '(:message "After parent abort"))
   (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "After parent abort")
   (let ((count (length requests)))
     (gptel-agent-discussion--flush parent)
     (should (= count (length requests))))
   (should (buffer-local-value 'gptel-agent-discussion--inbox parent))))

(ert-deftest gptel-agent-discussion-closing-waited-child-releases-owner ()
  (dolist (close '(close kill))
    (gptel-agent-discussion-test--with-chat
     (setq chat (gptel-agent-discussion-test--spawn fsm parent))
     (gptel-agent-workers-test--tool fsm "DiscussionControl" '(:action "wait"))
     (let* ((waiter (car (buffer-local-value 'gptel-agent-discussion--waiters parent)))
            (timer (nth 3 waiter))
            (late-timeout (timer--function timer))
            (count (length requests)))
       (if (eq close 'kill)
           (kill-buffer (gptel-agent-discussion--chat-buffer chat))
         (gptel-agent-discussion--close chat))
       ;; Finishing a pending tool must happen after close/kill hooks unwind.
       (should (= count (length requests)))
       (gptel-agent-discussion--flush parent)
       (should (eq (gptel-fsm-state fsm) 'WAIT))
       (should (string-match-p "status: no_eligible_work"
                               (gptel-agent-workers-test--data fsm)))
       (should-not (buffer-local-value 'gptel-agent-discussion--waiters parent))
       (should-not (memq timer timer-list))
       (let ((count (length requests)))
         (funcall late-timeout)
         (should (= count (length requests))))
       (gptel-agent-workers-test--answer fsm "Discussion closed")
       (with-current-buffer parent
         (goto-char (point-max))
         (insert "Continue in the original chat")
         (gptel-send)
         (should (gptel-agent-discussion--active-p gptel-agent-discussion--fsm)))))))

(ert-deftest gptel-agent-discussion-close-preserves-other-selected-work ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let ((other (gptel-agent-discussion-test--spawn fsm parent "Other work")))
     (gptel-agent-workers-test--tool fsm "DiscussionControl" '(:action "wait"))
     (gptel-agent-discussion--close chat)
     (gptel-agent-discussion--flush parent)
     (should (eq (gptel-fsm-state fsm) 'TOOL))
     (should (buffer-local-value 'gptel-agent-discussion--waiters parent))
     (gptel-agent-workers-test--tool (gptel-agent-discussion--chat-fsm other)
                                   "DiscussionReport" '(:message "OTHER-REPORT"))
     (gptel-agent-discussion--flush parent)
     (should (eq (gptel-fsm-state fsm) 'WAIT))
     (should (string-match-p "OTHER-REPORT" (gptel-agent-workers-test--data fsm)))
     ;; An explicitly selected closed child can no longer produce a report,
     ;; even when an unselected sibling is still running.
     (gptel-agent-discussion-test--spawn fsm parent "Unselected work")
     (gptel-agent-workers-test--tool
      fsm "DiscussionControl"
      (list :action "wait" :discussion_ids (vector (gptel-agent-discussion--chat-id other))))
     (gptel-agent-discussion--close other)
     (gptel-agent-discussion--flush parent)
     (should (eq (gptel-fsm-state fsm) 'WAIT))
     (should-not (buffer-local-value 'gptel-agent-discussion--waiters parent)))))

(ert-deftest gptel-agent-discussion-close-delivers-queued-report-before-ending-wait ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (gptel-agent-workers-test--tool fsm "DiscussionControl" '(:action "wait"))
   (gptel-agent-workers-test--tool (gptel-agent-discussion--chat-fsm chat)
                                 "DiscussionReport" '(:message "FINAL-REPORT"))
   (gptel-agent-discussion--close chat)
   (gptel-agent-discussion--flush parent)
   (should (eq (gptel-fsm-state fsm) 'WAIT))
   (should (string-match-p "FINAL-REPORT" (gptel-agent-workers-test--data fsm)))
   (should-not (string-match-p "no_eligible_work" (gptel-agent-workers-test--data fsm)))
   (should-not (buffer-local-value 'gptel-agent-discussion--waiters parent))
   (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))))

(ert-deftest gptel-agent-discussion-closing-last-active-child-releases-mixed-wait ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let ((other (gptel-agent-discussion-test--spawn fsm parent "Other work")))
     (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat)
                                      "Completed silently")
     (gptel-agent-workers-test--tool fsm "DiscussionControl" '(:action "wait"))
     (should (eq (gptel-fsm-state fsm) 'TOOL))
     (gptel-agent-discussion--close other)
     (gptel-agent-discussion--flush parent)
     (should (eq (gptel-fsm-state fsm) 'WAIT))
     (should (string-match-p "status: no_eligible_work"
                             (gptel-agent-workers-test--data fsm)))
     (should-not (buffer-local-value 'gptel-agent-discussion--waiters parent))
     (should-not (string-match-p "Completed silently"
                                 (gptel-agent-workers-test--data fsm))))))

(defun gptel-agent-discussion-test--kill-large-answer (chat weak-data close-first)
  "Finish CHAT with large data, weakly track it in WEAK-DATA, and kill it.
CLOSE-FIRST closes monitoring while the editable transcript is still live."
  (let ((child (gptel-agent-discussion--chat-buffer chat))
        (request (gptel-agent-discussion--chat-fsm chat)))
    (gptel-agent-workers-test--answer request (make-string 1000000 ?x))
    (puthash request 'request weak-data)
    (puthash (gptel-agent-discussion--chat-result chat) 'answer weak-data)
    (when close-first
      (gptel-agent-discussion--close chat)
      (should (buffer-live-p child))
      (should-not (buffer-local-value 'gptel-agent-discussion--self child))
      (should (string-match-p "xxxxxxxxxx" (gptel-agent-discussion--read chat 0))))
    (kill-buffer child)))

(ert-deftest gptel-agent-discussion-killed-chat-releases-request-and-full-answer ()
  (dolist (close-first '(nil t))
    (ert-info ((format "Close before kill: %s" close-first))
      (gptel-agent-discussion-test--with-chat
       (setq chat (gptel-agent-discussion-test--spawn fsm parent))
       (let ((weak-data (make-hash-table :test #'eq :weakness 'key))
             (id (gptel-agent-discussion--chat-id chat))
             (title (gptel-agent-discussion--chat-title chat))
             (turn (gptel-agent-discussion--chat-turn chat)))
         (gptel-agent-discussion-test--kill-large-answer chat weak-data close-first)
         ;; Drop the mocked transport's request log before checking reachability.
         (setq requests nil)
         ;; Emacs 32 can retain the last string searched by string-blank-p,
         ;; even without match data.  Replace that subject so we measure
         ;; references owned by the discussion, not the regexp engine.
         (string-match-p "x" "x")
         (garbage-collect)
         (should (= 0 (hash-table-count weak-data)))
         ;; The parent's registry keeps only the metadata needed for management.
         (should (eq chat (car (buffer-local-value 'gptel-agent-discussion--children parent))))
         (should (eq (gptel-agent-discussion--chat-owner chat) parent))
         (should (equal (gptel-agent-discussion--chat-id chat) id))
         (should (equal (gptel-agent-discussion--chat-title chat) title))
         (should (= (gptel-agent-discussion--chat-turn chat) turn))
         (should (eq (gptel-agent-discussion--chat-state chat) 'closed))
         (should-not (gptel-agent-discussion--chat-fsm chat))
         (should-not (gptel-agent-discussion--chat-result chat))
         (should (string-match-p (regexp-quote id)
                                 (gptel-agent-discussion-test--control fsm "list")))
         (should (string-match-p "buffer: (killed)"
                                 (gptel-agent-discussion-test--control fsm "read" chat)))
         (should (string-prefix-p "Error:"
                                  (gptel-agent-discussion-test--control fsm "send" chat "Too late"))))))))

(ert-deftest gptel-agent-discussion-killed-owner-detaches-child ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let ((child (gptel-agent-discussion--chat-buffer chat)))
     (unwind-protect
         (progn
           (let* ((child-fsm (gptel-agent-discussion--chat-fsm chat))
                  (report (gptel-tool-function
                           (cl-find "DiscussionReport" (plist-get (gptel-fsm-info child-fsm) :tools)
                                    :key #'gptel-tool-name :test #'equal))))
             (kill-buffer parent)
             (should (string-prefix-p "Error:" (funcall report "Detached report"))))
           (should-not (gptel-agent-discussion--chat-owner chat))
           (should (gptel-agent-discussion--live-p chat (gptel-agent-discussion--chat-fsm chat)))
           (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "Detached completion")
           (should (buffer-live-p child))
           (with-current-buffer child (goto-char (point-max)) (insert "Detached user turn") (gptel-send))
           (should-not (cl-find "DiscussionReport"
                                (plist-get (gptel-fsm-info (gptel-agent-discussion--chat-fsm chat)) :tools)
                                :key #'gptel-tool-name :test #'equal)))
       (kill-buffer child)))))

(ert-deftest gptel-agent-discussion-ownership-validation-and-pagination ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let ((child-fsm (gptel-agent-discussion--chat-fsm chat))
         (gptel-agent-discussion-report-limit 10))
     (should (string-prefix-p "Error:" (gptel-agent-discussion-test--control child-fsm "read" chat)))
     (should (string-match-p "next_offset: 10" (gptel-agent-discussion-test--control fsm "read" chat)))
     (should (string-match-p "transcript_offset: 10" (gptel-agent-discussion-test--control fsm "read" chat nil nil nil 10)))
     (should (string-prefix-p "Error:" (gptel-agent-discussion-test--control fsm "read" chat nil nil nil -1))))))

(ert-deftest gptel-agent-discussion-edited-approval-retains-guard-and-child-context ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let* ((child (gptel-agent-discussion--chat-buffer chat))
          (child-fsm (gptel-agent-discussion--chat-fsm chat)))
     (with-current-buffer child (setq-local gptel-confirm-tool-calls 'auto))
     (gptel-agent-workers-test--tool child-fsm "DiscussionMutation" nil)
     (let* ((pending (car (gptel-agent-discussion--chat-pending chat)))
            (call (car (gptel-agent-discussion--interaction-calls pending)))
            (edited (list (gptel-make-tool
                           :name "EditedMutation" :description "Edited by user"
                           :args nil :function (lambda ()
                                                 (should (eq (current-buffer) child))
                                                 (cl-incf executions) "edited"))
                          nil (nth 2 call))))
       ;; The inspector swaps even unchanged names back to the original tool
       ;; object. Simulate that boundary without relying on inspector UI text.
       (with-current-buffer child (gptel--accept-tool-calls (list edited)))
       (should (= executions 1))
       (gptel--accept-tool-calls (list edited))
       (gptel--accept-tool-calls (list call))
       (should (= executions 1))
        (should-not (gptel-agent-discussion--chat-pending chat))))))

(ert-deftest gptel-agent-discussion-native-cancel-stops-child-not-parent ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let* ((child (gptel-agent-discussion--chat-buffer chat))
          (child-fsm (gptel-agent-discussion--chat-fsm chat)))
     (with-current-buffer child (setq-local gptel-confirm-tool-calls 'auto))
     (gptel-agent-workers-test--tool child-fsm "DiscussionMutation" nil)
     (let* ((pending (car (gptel-agent-discussion--chat-pending chat)))
            (calls (gptel-agent-discussion--interaction-calls pending)))
       (let ((ov (car (gptel-agent-discussion--interaction-overlays pending))))
         (should (eq (overlay-buffer ov) child))
         (with-current-buffer child (gptel--reject-tool-calls calls ov)))
       (should (eq (gptel-fsm-state child-fsm) 'ABRT))
       (should (gptel-agent-discussion--active-p fsm))
       (should-not (gptel-agent-discussion--chat-pending chat))
       (gptel--accept-tool-calls calls)
       (should (= executions 0))
       (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
       (should (string-match-p "status: cancelled"
                               (gptel-agent-discussion-test--control fsm "read" chat)))))))

(ert-deftest gptel-agent-discussion-org-streaming-and-steering-history ()
  (let ((gptel-agent-discussion-test--mode #'org-mode)
        (gptel-agent-workers-test--stream t))
    (gptel-agent-discussion-test--with-chat
     (setq chat (gptel-agent-discussion-test--spawn fsm parent))
     (let* ((child (gptel-agent-discussion--chat-buffer chat))
            (child-fsm (gptel-agent-discussion--chat-fsm chat)))
       (gptel-agent-workers-test--tool child-fsm "DiscussionDeferred" nil)
       (gptel-agent-discussion-test--control fsm "send" chat "ORG-STEERING")
       (funcall tool-callback "Tool result")
       (with-current-buffer child
         (goto-char (point-min)) (search-forward "ORG-STEERING")
         (should-not (get-text-property (1- (point)) 'gptel)))
       (gptel-agent-workers-test--answer child-fsm "**Org response**" t)
       (gptel-agent-discussion-test--control fsm "send" chat "Org followup")
       (gptel-agent-discussion--flush child)
       (should (= 2 (gptel-agent-discussion--chat-turn chat)))
       (should (string-match-p "ORG-STEERING"
                               (gptel-agent-workers-test--data (gptel-agent-discussion--chat-fsm chat))))))))

(ert-deftest gptel-agent-discussion-wait-timeout-and-abort-cleanup ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (gptel-agent-workers-test--tool fsm "DiscussionControl" '(:action "wait"))
   (let* ((waiter (car (buffer-local-value 'gptel-agent-discussion--waiters parent)))
          (timer (nth 3 waiter)))
     (funcall (timer--function timer))
     (should (string-match-p "status: timeout" (gptel-agent-workers-test--data fsm)))
     (should-not (buffer-local-value 'gptel-agent-discussion--waiters parent)))
   (gptel-agent-workers-test--tool fsm "DiscussionControl" '(:action "wait"))
   (let* ((waiter (car (buffer-local-value 'gptel-agent-discussion--waiters parent)))
          (late-timeout (timer--function (nth 3 waiter))))
     (gptel-abort parent)
     (let ((count (length requests)))
       (funcall late-timeout)
       (should (= count (length requests))))
     (should-not (buffer-local-value 'gptel-agent-discussion--waiters parent)))))

(ert-deftest gptel-agent-discussion-multiple-approvals-remain-independent ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let ((second (gptel-agent-discussion-test--spawn fsm parent "Second request")) pending)
     (dolist (item (list chat second))
       (with-current-buffer (gptel-agent-discussion--chat-buffer item)
         (setq-local gptel-confirm-tool-calls 'auto))
       (gptel-agent-workers-test--tool (gptel-agent-discussion--chat-fsm item) "DiscussionMutation" nil)
       (let ((interaction (car (gptel-agent-discussion--chat-pending item))))
         (push interaction pending)))
     (let* ((first (car pending))
            (other (cadr pending))
            (ov (car (gptel-agent-discussion--interaction-overlays first))))
       (with-current-buffer (overlay-buffer ov)
         (gptel--accept-tool-calls (gptel-agent-discussion--interaction-calls first) ov))
       (should (= 1 executions))
       (should (gptel-agent-discussion--pending other))
       (let ((other-ov (car (gptel-agent-discussion--interaction-overlays other))))
         (should (eq (overlay-buffer other-ov)
                     (gptel-agent-discussion--chat-buffer
                      (gptel-agent-discussion--interaction-chat other))))
         (with-current-buffer (overlay-buffer other-ov)
           (gptel--accept-tool-calls (gptel-agent-discussion--interaction-calls other) other-ov)))
       (should (= 2 executions))))))

(ert-deftest gptel-agent-discussion-default-inherits-current-request-settings ()
  (let ((gptel-system-prompt "CURRENT-REQUEST-SYSTEM")
        (gptel-temperature 0.4)
        (gptel--known-presets nil))
    (gptel-make-preset 'discussion-parent :system "SAVED-PRESET-SYSTEM")
    (gptel-agent-discussion-test--with-chat
     ;; A saved preset and later buffer edits must not replace the settings
     ;; captured by the request that actually calls Discussion.
     (with-current-buffer parent
       (setq-local gptel--preset 'discussion-parent
                   gptel-system-prompt "LATER-BUFFER-SYSTEM"))
     (dolist (preset '(nil ""))
       (gptel-agent-workers-test--tool
        fsm "Discussion" (append '(:title "Inherited" :prompt "Fresh")
                                 (and preset (list :preset preset))))
       (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
       (let ((child (gptel-agent-discussion--chat-buffer chat)))
         (should (equal (buffer-local-value 'gptel-system-prompt child)
                        "CURRENT-REQUEST-SYSTEM"))
         (should (= (buffer-local-value 'gptel-temperature child) 0.4))
         (should (eq (buffer-local-value 'gptel-backend child)
                     (buffer-local-value 'gptel-backend parent)))
         (should (eq (buffer-local-value 'gptel-model child) 'test))
         (should (cl-find "DiscussionMutation" (buffer-local-value 'gptel-tools child)
                          :key #'gptel-tool-name :test #'equal)))))))

(ert-deftest gptel-agent-discussion-advertises-all-presets-per-request ()
  (let ((gptel--known-presets nil)
        (base-args (copy-tree (gptel-tool-args (gptel-get-tool "Discussion")))))
    (gptel-make-preset 'personal-coder :description "My implementation settings")
    (gptel-make-preset 'gptel-agent :description "Implementation agent")
    (gptel-agent-discussion-test--with-chat
     (let* ((tool (cl-find "Discussion" (plist-get (gptel-fsm-info fsm) :tools)
                          :key #'gptel-tool-name :test #'equal))
            (argument (cl-find "preset" (gptel-tool-args tool)
                               :key (lambda (arg) (plist-get arg :name)) :test #'equal))
            (description (plist-get argument :description)))
       (should (plist-get argument :optional))
       (should (string-match-p "personal-coder: My implementation settings" description))
       (should (string-match-p "gptel-agent: Implementation agent" description))
       (should (equal base-args (gptel-tool-args (gptel-get-tool "Discussion"))))
       (gptel-make-preset 'later-preset :description "Added after the request began")
       (setq chat (gptel-agent-discussion-test--spawn fsm parent))
       (let* ((child-fsm (gptel-agent-discussion--chat-fsm chat))
              (child-tool (cl-find "Discussion" (plist-get (gptel-fsm-info child-fsm) :tools)
                                   :key #'gptel-tool-name :test #'equal))
              (child-argument (cl-find "preset" (gptel-tool-args child-tool)
                                       :key (lambda (arg) (plist-get arg :name)) :test #'equal)))
         (should (string-match-p "later-preset: Added after the request began"
                                 (plist-get child-argument :description)))
         (should (= 1 (gptel-agent-workers-test--count
                       "Available gptel presets" (plist-get child-argument :description)))))
       (should-not (string-match-p "later-preset" (plist-get argument :description)))
       (should (equal base-args (gptel-tool-args (gptel-get-tool "Discussion"))))))))

(ert-deftest gptel-agent-discussion-advertises-models-per-request ()
  (let ((gptel--known-backends nil)
        (base-args (copy-tree (gptel-tool-args (gptel-get-tool "Discussion")))))
    (gptel-make-openai "First" :key "unused" :models '(shared model:version))
    (gptel-make-anthropic "Second" :key "unused" :models '(shared))
    (gptel-agent-discussion-test--with-chat
     (let* ((tool (cl-find "Discussion" (plist-get (gptel-fsm-info fsm) :tools)
                          :key #'gptel-tool-name :test #'equal))
            (argument (cl-find "model" (gptel-tool-args tool)
                               :key (lambda (arg) (plist-get arg :name)) :test #'equal))
            (description (plist-get argument :description)))
       (should (plist-get argument :optional))
       (dolist (choice '("First:shared" "First:model:version" "Second:shared"))
         (should (string-match-p (regexp-quote choice) description)))
       (gptel-make-openai "Later" :key "unused" :models '(new-model))
       (setq chat (gptel-agent-discussion-test--spawn fsm parent))
       (let* ((child-fsm (gptel-agent-discussion--chat-fsm chat))
              (child-tool (cl-find "Discussion" (plist-get (gptel-fsm-info child-fsm) :tools)
                                   :key #'gptel-tool-name :test #'equal))
              (child-argument (cl-find "model" (gptel-tool-args child-tool)
                                       :key (lambda (arg) (plist-get arg :name)) :test #'equal)))
         (should (string-match-p "Later:new-model" (plist-get child-argument :description)))
         (should (= 1 (gptel-agent-workers-test--count
                       "Available gptel models (backend:model):\n"
                       (plist-get child-argument :description)))))
       (should-not (string-match-p "Later:new-model" (plist-get argument :description)))
       (should (equal base-args (gptel-tool-args (gptel-get-tool "Discussion")))))
     ;; The backend qualifier disambiguates identical names without a preset.
     (dolist (backend '("First" "Second"))
       (gptel-agent-workers-test--tool
        fsm "Discussion" (list :title "Select model" :prompt "Fresh"
                                :model (concat backend ":shared")))
       (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
       (let ((info (gptel-fsm-info (gptel-agent-discussion--chat-fsm chat))))
         (should (eq (plist-get info :backend) (gptel-get-backend backend)))
         (should (eq (plist-get info :model) 'shared)))))))

(ert-deftest gptel-agent-discussion-inherits-worker-preset-without-applying-it-to-chat ()
  (gptel-agent-discussion-test--with-chat
    (gptel-agent-workers-test--answer fsm "Ready")
    (with-current-buffer parent
      (setf (gptel-backend-models gptel-backend) '(test worker-model))
      (setq-local gptel-agent-preset '(:model worker-model)
                  gptel-agent--agent-snapshot '(("worker" :system "Investigate")))
      (push (gptel-get-tool "Agent") gptel-tools)
      (goto-char (point-max))
      (insert "Open a discussion")
      (gptel-send)
      (setq fsm gptel-agent-discussion--fsm))
    (setq chat (gptel-agent-discussion-test--spawn fsm parent))
    (let ((discussion (gptel-agent-discussion--chat-fsm chat)))
      (should (eq (plist-get (gptel-fsm-info discussion) :model) 'test))
      (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
        (setq-local gptel-confirm-tool-calls nil))
      (gptel-agent-workers-test--tool
       discussion "Agent" '(:subagent_type "worker" :description "Check" :prompt "Inspect"))
      (let ((worker (car requests)))
        (should-not (eq worker discussion))
        (should (eq (plist-get (gptel-fsm-info worker) :model) 'worker-model))
        (gptel-agent-workers-test--answer worker "Evidence"))
      (gptel-agent-workers-test--answer discussion "Done"))))

(ert-deftest gptel-agent-discussion-model-overrides-preset-and-hooks ()
  (let* ((gptel--known-backends nil)
         (gptel--known-presets nil)
         (selected-model (make-symbol "shared:version"))
         (preset-backend (gptel-make-openai "Preset" :key "unused"
                                           :models '(preset-model post-model)))
         hook-ran)
    ;; A backend can use its own model symbol with metadata.  Looking up by
    ;; name and then interning it would silently lose that symbol's identity.
    (put selected-model :capabilities '(tool))
    (gptel-make-preset 'discussion-model-base
      :backend "Preset" :model 'preset-model :system "MODEL-PRESET" :temperature 0.25)
    (gptel-make-preset 'discussion-model-preset
      :parents 'discussion-model-base
      :post (lambda () (setq hook-ran t) (setq-local gptel-model 'post-model)))
    (dolist (make-backend '(gptel-make-openai gptel-make-openai-responses
                           gptel-make-anthropic gptel-make-gemini))
      (let ((selected-backend (funcall make-backend "Selected" :key "unused"
                                       :host "example.invalid"
                                       :models (list selected-model))))
        (should (eq (type-of selected-backend)
                    (pcase make-backend
                      ('gptel-make-openai 'gptel-openai)
                      ('gptel-make-openai-responses 'gptel-openai-responses)
                      ('gptel-make-anthropic 'gptel-anthropic)
                      ('gptel-make-gemini 'gptel-gemini))))
        (gptel-agent-discussion-test--with-chat
         (setq hook-ran nil)
         (gptel-agent-workers-test--tool
          fsm "Discussion" '(:title "Override" :prompt "Fresh"
                                     :preset "discussion-model-preset"
                                     :model "Selected:shared:version"))
         (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
         (should hook-ran)
         (let* ((child (gptel-agent-discussion--chat-buffer chat))
                (child-fsm (gptel-agent-discussion--chat-fsm chat))
                (info (gptel-fsm-info child-fsm)))
           (should (eq (gptel-agent-discussion--chat-state chat) 'running))
           (should (eq (buffer-local-value 'gptel-backend child) selected-backend))
           (should (eq (buffer-local-value 'gptel-model child) selected-model))
           (should (eq (plist-get info :backend) selected-backend))
           (should (eq (plist-get info :model) selected-model))
           (should (equal (buffer-local-value 'gptel-system-prompt child) "MODEL-PRESET"))
           (should (= (buffer-local-value 'gptel-temperature child) 0.25))
           (should (string-match-p "backend: Selected\nmodel: shared:version"
                                   (gptel-agent-discussion--status chat)))
           (should (eq (buffer-local-value 'gptel-model parent) 'test))
           (should (eq (buffer-local-value 'gptel-backend parent)
                       (plist-get (gptel-fsm-info fsm) :backend)))
           (should-not (eq (buffer-local-value 'gptel-backend parent) selected-backend))
           (should-not (eq selected-backend preset-backend))
           ;; Later user turns keep the chosen pair too.
           (gptel-agent-workers-test--answer child-fsm "Ready")
           (with-current-buffer child
             (goto-char (point-max)) (insert "Follow up") (gptel-send))
           (let ((next-info (gptel-fsm-info (gptel-agent-discussion--chat-fsm chat))))
             (should (eq (plist-get next-info :backend) selected-backend))
             (should (eq (plist-get next-info :model) selected-model)))))))))

(ert-deftest gptel-agent-discussion-omitted-model-keeps-inheritance-or-preset ()
  (let* ((gptel--known-backends nil)
         (gptel--known-presets nil)
         (backend (gptel-make-openai "Preset" :key "unused" :models '(preset-model))))
    (gptel-make-preset 'discussion-model-preset :backend "Preset" :model 'preset-model)
    (gptel-agent-discussion-test--with-chat
     (dolist (preset '(nil "discussion-model-preset"))
       (dolist (model '(nil "" :null))
         (gptel-agent-workers-test--tool
          fsm "Discussion" (append '(:title "Defaults" :prompt "Fresh")
                                   (and preset (list :preset preset))
                                   (and model (list :model model))))
         (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
         (let ((info (gptel-fsm-info (gptel-agent-discussion--chat-fsm chat))))
           (should (eq (plist-get info :backend)
                       (if preset backend (plist-get (gptel-fsm-info fsm) :backend))))
           (should (eq (plist-get info :model) (if preset 'preset-model 'test)))))))))

(ert-deftest gptel-agent-discussion-invalid-model-has-no-creation-side-effects ()
  (let ((gptel--known-backends nil))
    (gptel-make-openai "First" :key "unused" :models '(shared))
    (gptel-make-openai "Second" :key "unused" :models '(shared))
    (gptel-agent-discussion-test--with-chat
     (let ((tool (cl-find "Discussion" (plist-get (gptel-fsm-info fsm) :tools)
                          :key #'gptel-tool-name :test #'equal))
           (buffers (buffer-list))
           (counter gptel-agent-discussion--counter)
           result)
       (cl-letf (((symbol-function 'gptel-agent-discussion--make-worktree)
                  (lambda (&rest _) (ert-fail "Invalid model must not create a worktree"))))
         (dolist (model '("Missing:shared" "First:missing" "shared" " " 42 t))
           ;; Use the schema mapping and invoke from outside the owner buffer,
           ;; as happens when a tool call is approved asynchronously.
           (with-temp-buffer
             (apply (gptel-tool-function tool) (lambda (text) (setq result text))
                    (gptel--map-tool-args
                     tool (list :title "Invalid" :prompt "Fresh" :worktree t :model model))))
           (should (string-prefix-p "Error:" result))
           (should (string-match-p "backend:model" result))
           (should-not (buffer-local-value 'gptel-agent-discussion--children parent))
           (should (= counter gptel-agent-discussion--counter))
           (should (equal buffers (buffer-list)))))))))

(ert-deftest gptel-agent-discussion-extra-tools-append-after-preset-hooks ()
  (let ((gptel--known-tools (copy-tree gptel--known-tools))
        (gptel--known-presets (copy-tree gptel--known-presets))
        hook-ran)
    (gptel-make-preset 'discussion-extra-tools
      :tools '("Read")
      :post (lambda ()
              (setq hook-ran t)
              ;; A hook may customize existing tools and register additions.
              (let ((read (gptel-agent--skill-copy-tool (car gptel-tools))))
                (setf (gptel-tool-confirm read) t)
                (setq-local gptel-tools (list read)))
              (gptel-make-tool
               :name "DiscussionHookTool" :category "discussion-extras"
               :description "Registered by a preset hook" :args nil
               :confirm t :function (lambda () "hook-tool"))))
    (gptel-agent-discussion-test--with-chat
     (let ((parent-tools (copy-sequence (plist-get (gptel-fsm-info fsm) :tools)))
           (global-confirm (gptel-tool-confirm (gptel-get-tool "Read"))))
       (gptel-agent-workers-test--tool
        fsm "Discussion" '(:title "Extra tools" :prompt "Fresh"
                           :preset "discussion-extra-tools"
                           :extra_tools ["Read" "discussion-extras" "DiscussionHookTool"
                                         "MainChat" "DiscussionReport"]))
       (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
       (should hook-ran)
       (let* ((child (gptel-agent-discussion--chat-buffer chat))
              (child-fsm (gptel-agent-discussion--chat-fsm chat))
              (tools (plist-get (gptel-fsm-info child-fsm) :tools)))
         (should (equal (sort (mapcar #'gptel-tool-name tools) #'string<)
                        '("DiscussionHookTool" "DiscussionReport" "Read")))
         (should (gptel-tool-confirm
                  (cl-find "Read" tools :key #'gptel-tool-name :test #'equal)))
         (should (gptel-tool-confirm
                  (cl-find "DiscussionHookTool" tools :key #'gptel-tool-name :test #'equal)))
         (should-not (buffer-local-value 'gptel-agent--skill-tools child))
         (should (equal parent-tools (plist-get (gptel-fsm-info fsm) :tools)))
         (should (equal global-confirm (gptel-tool-confirm (gptel-get-tool "Read"))))
         (gptel-agent-workers-test--tool child-fsm "DiscussionReport" '(:message "ADDED-REPORT"))
         (should (string-match-p "ADDED-REPORT"
                                 (gptel-agent-discussion-test--control fsm "wait")))
         (gptel-agent-workers-test--answer child-fsm "Ready")
         (with-current-buffer child
           (goto-char (point-max)) (insert "Continue") (gptel-send))
         (let ((next-tools (plist-get (gptel-fsm-info (gptel-agent-discussion--chat-fsm chat)) :tools)))
           (should (equal (sort (mapcar #'gptel-tool-name next-tools) #'string<)
                          '("DiscussionHookTool" "DiscussionReport" "Read")))))))))

(ert-deftest gptel-agent-discussion-extra-tools-inherit-and-empty-defaults ()
  (gptel-agent-discussion-test--with-chat
   (dolist (extra-tools '(nil :null [] ["Read" "Read"]))
     (gptel-agent-workers-test--tool
      fsm "Discussion" (append '(:title "Inherited extras" :prompt "Fresh")
                               (and extra-tools (list :extra_tools extra-tools))))
     (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
     (let* ((child-fsm (gptel-agent-discussion--chat-fsm chat))
            (tools (plist-get (gptel-fsm-info child-fsm) :tools)))
       (should (cl-find "DiscussionMutation" tools :key #'gptel-tool-name :test #'equal))
       (should (= (cl-count "Read" tools :key #'gptel-tool-name :test #'equal)
                  (if (equal extra-tools ["Read" "Read"]) 1 0)))
       (should-not (cl-find "Read" (plist-get (gptel-fsm-info fsm) :tools)
                            :key #'gptel-tool-name :test #'equal))))))

(ert-deftest gptel-agent-discussion-extra-tools-invalid-shape-before-creation ()
  (gptel-agent-discussion-test--with-chat
   (let ((tool (cl-find "Discussion" (plist-get (gptel-fsm-info fsm) :tools)
                        :key #'gptel-tool-name :test #'equal))
         (buffers (buffer-list))
         (counter gptel-agent-discussion--counter)
         result)
     (cl-letf (((symbol-function 'gptel-agent-discussion--make-worktree)
                (lambda (&rest _) (ert-fail "Invalid tools must not create a worktree"))))
       (dolist (extra-tools '("Read" 42 t [""] [" "] ["Read" 42] [["misc" "Read"]]))
         (with-temp-buffer
           (apply (gptel-tool-function tool) (lambda (text) (setq result text))
                  (gptel--map-tool-args
                   tool (list :title "Invalid" :prompt "Fresh"
                              :worktree t :extra_tools extra-tools))))
         (should (string-prefix-p "Error:" result))
         (should (string-match-p "extra_tools" result))
         (should-not (buffer-local-value 'gptel-agent-discussion--children parent))
         (should (= counter gptel-agent-discussion--counter))
         (should (equal buffers (buffer-list))))))))

(ert-deftest gptel-agent-discussion-extra-tools-unknown-is-inspectable-startup-failure ()
  (let ((gptel--known-tools (copy-tree gptel--known-tools)))
    (gptel-agent-discussion-test--with-chat
     (let ((parent-tools (copy-sequence (plist-get (gptel-fsm-info fsm) :tools))))
       (gptel-agent-workers-test--tool
        fsm "Discussion" '(:title "Unknown extras" :prompt "Fresh"
                           :extra_tools ["Read" "MissingDiscussionExtraTool"]))
       (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
       (should (eq (gptel-agent-discussion--chat-state chat) 'failed))
       (should (string-match-p "MissingDiscussionExtraTool"
                               (gptel-agent-discussion--read chat 0)))
       (should-not (gptel-agent-discussion--chat-fsm chat))
       (should-not (cl-find (gptel-agent-discussion--chat-buffer chat) requests
                            :key (lambda (request) (plist-get (gptel-fsm-info request) :buffer))))
       (should-not (cl-find "Read"
                            (buffer-local-value 'gptel-tools (gptel-agent-discussion--chat-buffer chat))
                            :key #'gptel-tool-name :test #'equal))
       (should (equal parent-tools (plist-get (gptel-fsm-info fsm) :tools)))))))

(ert-deftest gptel-agent-discussion-extra-tools-bind-child-despite-custom-transforms ()
  (let ((gptel--known-presets (copy-tree gptel--known-presets)))
    (gptel-make-preset 'discussion-extra-custom
      :tools '("AskUserQuestion") :prompt-transform-functions '(ignore))
    (gptel-agent-discussion-test--with-chat
     (gptel-agent-workers-test--tool
      fsm "Discussion" '(:title "Child manager" :prompt "Fresh"
                         :preset "discussion-extra-custom"
                         :extra_tools ["Discussion" "DiscussionControl" "MainChat"]))
     (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
     (let* ((child (gptel-agent-discussion--chat-buffer chat))
            (child-fsm (gptel-agent-discussion--chat-fsm chat))
            nested)
       (unwind-protect
           (progn
             (should-not (cl-find "MainChat" (plist-get (gptel-fsm-info child-fsm) :tools)
                                  :key #'gptel-tool-name :test #'equal))
             (gptel-agent-workers-test--tool
              child-fsm "Discussion" '(:title "Nested child" :prompt "Independent"))
             (when-let* ((pending (car (gptel-agent-discussion--chat-pending chat))))
               (gptel--accept-tool-calls (gptel-agent-discussion--interaction-calls pending)))
             (setq nested (car (buffer-local-value 'gptel-agent-discussion--children child)))
             (should nested)
             (should (eq (gptel-agent-discussion--chat-owner nested) child))
             (should (= 1 (length (buffer-local-value 'gptel-agent-discussion--children parent))))
             (gptel-agent-workers-test--tool
              (gptel-agent-discussion--chat-fsm nested) "DiscussionReport" '(:message "NESTED-EXTRA"))
             (should (string-match-p "NESTED-EXTRA"
                                     (gptel-agent-discussion-test--control child-fsm "wait"))))
         (when nested
           (setf (gptel-agent-discussion--chat-owner nested) nil)
           (kill-buffer (gptel-agent-discussion--chat-buffer nested))))))))

(ert-deftest gptel-agent-discussion-extra-tools-preserve-disabled-tool-use ()
  (let ((gptel--known-presets (copy-tree gptel--known-presets)))
    (gptel-make-preset 'discussion-disabled-tools :tools '("Read") :use-tools nil)
    (gptel-agent-discussion-test--with-chat
     (gptel-agent-workers-test--tool
      fsm "Discussion" '(:title "Disabled tools" :prompt "Fresh"
                         :preset "discussion-disabled-tools" :extra_tools ["Write"]))
     (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
     (let* ((child (gptel-agent-discussion--chat-buffer chat))
            (child-fsm (gptel-agent-discussion--chat-fsm chat)))
       (should-not (buffer-local-value 'gptel-use-tools child))
       (should (cl-find "Write" (buffer-local-value 'gptel-tools child)
                        :key #'gptel-tool-name :test #'equal))
       (should-not (plist-get (gptel-fsm-info child-fsm) :tools))
       (gptel-agent-workers-test--answer child-fsm "Ready")
       (with-current-buffer child
         (goto-char (point-max)) (insert "Continue") (gptel-send))
       (should-not (buffer-local-value 'gptel-use-tools child))
       (should (cl-find "Write" (buffer-local-value 'gptel-tools child)
                        :key #'gptel-tool-name :test #'equal))
       (should-not (plist-get (gptel-fsm-info (gptel-agent-discussion--chat-fsm chat)) :tools))))))

(ert-deftest gptel-agent-discussion-planner-can-select-implementation-preset ()
  (gptel-agent-test--with-main-presets
    (gptel-agent-discussion-test--with-chat
     (gptel-agent-workers-test--answer fsm "Ready to plan")
     (with-current-buffer parent
       (gptel--apply-preset 'gptel-plan
                            (lambda (symbol value) (set (make-local-variable symbol) value)))
       (push (gptel-get-tool "Discussion") gptel-tools)
       (setq-local gptel-prompt-transform-functions
                   '(gptel-agent--localize-agent-tool gptel-agent-discussion--localize))
       (goto-char (point-max)) (insert "Hand this plan to an implementer") (gptel-send)
       (setq fsm gptel-agent-discussion--fsm))
     (gptel-agent-workers-test--tool
      fsm "Discussion" '(:title "Implement" :prompt "Self-contained plan" :preset "gptel-agent"))
     (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
     (let* ((child (gptel-agent-discussion--chat-buffer chat))
            (child-fsm (gptel-agent-discussion--chat-fsm chat))
            (child-tools (plist-get (gptel-fsm-info child-fsm) :tools))
            (agent (cl-find "Agent" child-tools :key #'gptel-tool-name :test #'equal)))
       (should (equal (buffer-local-value 'gptel-agent--current-agent child) "gptel-agent"))
       (should (equal (buffer-local-value 'gptel-system-prompt child)
                      (plist-get (gptel-get-preset 'gptel-agent) :system)))
       (should (cl-find "Write" child-tools :key #'gptel-tool-name :test #'equal))
       (should (equal (sort (append (plist-get (car (gptel-tool-args agent)) :enum) nil) #'string<)
                      '("researcher" "result-explorer")))
       (should (equal (buffer-local-value 'gptel-agent--current-agent parent) "gptel-plan"))
       (should-not (cl-find "Write" (plist-get (gptel-fsm-info fsm) :tools)
                            :key #'gptel-tool-name :test #'equal))))))

(ert-deftest gptel-agent-discussion-preset-isolation-and-failed-creation ()
  (gptel-agent-discussion-test--with-chat
   (let ((gptel--known-presets (copy-tree gptel--known-presets)))
     (gptel-make-preset 'discussion-test-base :system "ISOLATED" :temperature 0.2)
     (gptel-make-preset 'discussion-test-preset
       :parents 'discussion-test-base :system '(:append "-SYSTEM") :tools '("AskUserQuestion"))
     (gptel-agent-workers-test--tool
      fsm "Discussion" '(:title "Custom" :prompt "Fresh" :preset "discussion-test-preset"))
     (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
     (let ((child (gptel-agent-discussion--chat-buffer chat)))
       (should (equal (buffer-local-value 'gptel-system-prompt child) "ISOLATED-SYSTEM"))
       (should (= (buffer-local-value 'gptel-temperature child) 0.2))
       (should (eq (buffer-local-value 'gptel-model child)
                   (buffer-local-value 'gptel-model parent)))
       (should-not (equal (buffer-local-value 'gptel-system-prompt parent) "ISOLATED-SYSTEM"))
       (should-not (buffer-local-value 'gptel-context child))
       (let ((child-fsm (gptel-agent-discussion--chat-fsm chat)))
         (should child-fsm)
         (gptel-agent-workers-test--tool child-fsm "DiscussionReport" '(:message "Custom preset report"))
         (should (string-match-p "Custom preset report"
                                 (gptel-agent-discussion-test--control fsm "wait"))))))
   (let ((count (length (buffer-local-value 'gptel-agent-discussion--children parent))))
     (gptel-agent-workers-test--tool
      fsm "Discussion" '(:title "Invalid" :prompt "Test" :preset "missing-preset"))
     (should (= count (length (buffer-local-value 'gptel-agent-discussion--children parent))))
     (should (string-match-p "Cannot find gptel preset" (gptel-agent-workers-test--data fsm))))))

(ert-deftest gptel-agent-discussion-cleanup-without-gptel-helper ()
  (with-temp-buffer
    (insert "Keep this transcript\nApproval prompt\n")
    (let* ((start (save-excursion (goto-char (point-min)) (forward-line) (point)))
           (prompt (make-overlay start (point-max)))
           (ov (make-overlay start start))
           (interaction (gptel-agent-discussion--make-interaction :overlays (list ov)))
           (cleanups 0))
      (overlay-put ov 'prompt (list prompt))
      (overlay-put ov 'previews (list (list (lambda () (cl-incf cleanups)))))
      (setq buffer-read-only t)
      (cl-letf (((symbol-function 'gptel--cleanup-tool-call-overlay) nil))
        (gptel-agent-discussion--cleanup-ui interaction)
        (gptel-agent-discussion--cleanup-ui interaction))
      (should (= cleanups 1))
      (should-not (overlay-buffer ov))
      (should-not (gptel-agent-discussion--interaction-overlays interaction))
      (should (equal (buffer-string) "Keep this transcript\n")))))

(ert-deftest gptel-agent-discussion-request-error-cancels-worker-keeps-owner ()
  (gptel-agent-test--with-main-presets
    (gptel-agent-discussion-test--with-chat
     (gptel-make-preset 'discussion-test-worker
       :parents 'gptel-agent
       :agent--registry-snapshot
       '(("gptel-agent" :agents ("test-worker"))
         ("test-worker" :description "Test worker" :system "Complete the task"
          :tools ("TodoWrite")))
       :prompt-transform-functions
       '(gptel-agent--localize-agent-tool gptel-agent-discussion--localize))
     (gptel-agent-workers-test--tool
      fsm "Discussion" '(:title "Worker task" :prompt "Investigate"
                                :preset "discussion-test-worker"))
     (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
     (let* ((child (gptel-agent-discussion--chat-buffer chat))
            (child-fsm (gptel-agent-discussion--chat-fsm chat)))
       (with-current-buffer child (setq-local gptel-confirm-tool-calls nil))
       (gptel-agent-workers-test--tool
        child-fsm "Agent" '(:subagent_type "test-worker" :description "Investigate"
                                           :prompt "Find evidence" :background t))
       (let ((run (car (hash-table-values gptel-agent--runs))))
         (should (gptel-agent--run-active-p run))
         (should (eq child-fsm (gptel-agent--run-parent-fsm run)))
         ;; A retry preserves the same live worker.  Exhausting retries
         ;; stops it even though its own request has not failed.
         (let ((gptel-agent-max-request-retries 1))
           (dotimes (attempt 2)
             (setf (plist-get (gptel-fsm-info child-fsm) :status) "Transport failure"
                   (plist-get (gptel-fsm-info child-fsm) :error) "connection reset")
             (gptel--fsm-transition child-fsm 'ERRS)
             (when (zerop attempt)
               (let ((timer (plist-get (gptel-fsm-info child-fsm) :agent-retry-timer)))
                 (should (timerp timer))
                 (cancel-timer timer)
                 (apply (timer--function timer) (timer--args timer)))
               (should (eq (gptel-fsm-state child-fsm) 'WAIT))
               (should (equal (hash-table-values gptel-agent--runs) (list run)))
               (should (gptel-agent--run-active-p run)))))
         (should (eq (gptel-agent--run-state run) 'cancelled))
         (should (eq (gptel-agent--run-terminal-reason run) 'parent-stopped))
         (should (equal (gptel-agent--run-result run) "Error: Owning request stopped."))
         ;; Terminal runs release request references, but neither their
         ;; conversation nor the discussion loses its owning buffer.
         (should-not (gptel-agent--run-parent-fsm run))
         (should (eq child (gptel-agent--run-parent-buffer run)))
         (should (eq 'failed (gptel-agent-discussion--chat-state chat)))
         (should (equal "connection reset" (gptel-agent-discussion--chat-result chat)))
         (should (eq parent (gptel-agent-discussion--chat-owner chat)))
         (should (eq chat (buffer-local-value 'gptel-agent-discussion--self child)))
         (should (memq chat (buffer-local-value 'gptel-agent-discussion--children parent)))
         (with-current-buffer child
           (goto-char (point-max)) (insert "Retry after the transport failure") (gptel-send))
         (let ((retry-fsm (gptel-agent-discussion--chat-fsm chat)))
           (should-not (eq retry-fsm child-fsm))
           (should (gptel-agent-discussion--live-p chat retry-fsm))
           (gptel-agent-workers-test--tool
            retry-fsm "DiscussionReport" '(:message "RECOVERED-DISCUSSION-REPORT"))
           (should (equal "RECOVERED-DISCUSSION-REPORT"
                          (plist-get (car (buffer-local-value
                                           'gptel-agent-discussion--inbox parent)) :text)))))))))

(ert-deftest gptel-agent-discussion-custom-transforms-bind-workers-to-child ()
  (dolist (transforms '(nil (ignore)))
    (ert-info ((format "Custom prompt transforms: %S" transforms))
      (gptel-agent-discussion-test--with-chat
       (gptel-agent-workers-test--answer fsm "Ready")
       (with-current-buffer parent
         (setq-local gptel-agent--agent-snapshot
                     '(("researcher" :system "Research" :task-timeout nil
                        :max-request-rounds nil))
                     gptel-prompt-transform-functions
                     '(gptel-agent--localize-agent-tool gptel-agent-discussion--localize))
         (push (gptel-get-tool "Agent") gptel-tools)
         (goto-char (point-max)) (insert "Create a discussion") (gptel-send)
         (setq fsm gptel-agent-discussion--fsm))
       (let ((gptel--known-presets (copy-tree gptel--known-presets)))
         ;; The custom preset inherits tools, including the parent's localized
         ;; Agent dispatcher, while replacing the normal prompt transforms.
         (gptel-make-preset 'discussion-custom-transforms
           :prompt-transform-functions transforms)
         (gptel-agent-workers-test--tool
          fsm "Discussion" '(:title "Worker owner" :prompt "Delegate work"
                                    :preset "discussion-custom-transforms"))
         (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
         (let* ((child (gptel-agent-discussion--chat-buffer chat))
                (child-fsm (gptel-agent-discussion--chat-fsm chat)))
           (with-current-buffer child (setq-local gptel-confirm-tool-calls nil))
           (dotimes (turn 2)
             (when (> turn 0)
               (with-current-buffer child
                 (goto-char (point-max)) (insert "Delegate another task") (gptel-send)
                 (setq child-fsm gptel-agent-discussion--fsm)))
             (gptel-agent-workers-test--tool
              child-fsm "Agent" '(:subagent_type "researcher" :description "Research"
                                              :prompt "Find evidence" :background t))
             (let* ((run (car (hash-table-values gptel-agent--runs)))
                    (worker (gptel-agent--run-child-buffer run))
                    (tag (gptel-agent-discussion-test--family-tag parent)))
               (should (eq (gptel-agent--run-parent-buffer run) child))
               (should (eq (gptel-agent--run-parent-fsm run) child-fsm))
               (should (equal tag (gptel-agent-discussion-test--family-tag child)))
               (should (equal (buffer-name worker)
                              (format " *gptel-agent-run:%s researcher*" tag)))
               (should-not (gptel-agent--workers-active (gptel-agent--workers-for fsm)))
               (when (zerop turn) (gptel-abort parent))
               (should (gptel-agent--run-active-p run))
               (should (gptel-agent-discussion--live-p chat child-fsm))
               (gptel-agent-workers-test--answer child-fsm "Waiting for evidence")
               (should (eq (gptel-fsm-state child-fsm) 'AGWT))
               (gptel-agent-workers-test--answer
                (gptel-agent--run-fsm run) "CHILD-OWNED-EVIDENCE")
               (should (equal (buffer-name worker)
                              (format "*gptel-agent-run:%s %s:completed*"
                                      tag (gptel-agent--run-id run))))
               (gptel-agent-workers-test--wake child-fsm)
               (should (eq (gptel-fsm-state child-fsm) 'WAIT))
               (should (string-match-p "CHILD-OWNED-EVIDENCE"
                                       (gptel-agent-workers-test--data child-fsm)))
               (should-not (string-match-p "CHILD-OWNED-EVIDENCE"
                                           (gptel-agent-workers-test--data fsm)))
               (gptel-agent-workers-test--answer child-fsm "Research complete")
               (should (eq (gptel-agent-discussion--chat-state chat) 'idle))))))))))

(ert-deftest gptel-agent-discussion-worker-approval-stays-local-and-settles ()
  (dolist (background '(nil t))
    (dolist (decision '(approve cancel))
      (gptel-agent-test--with-main-presets
        (gptel-agent-discussion-test--with-chat
         (gptel-make-preset 'discussion-test-worker
           :parents 'gptel-agent
           :agent--registry-snapshot
           '(("gptel-agent" :agents ("test-worker"))
             ("test-worker" :description "Test worker" :system "Complete the task"
              :tools ("TodoWrite")))
           :prompt-transform-functions
           '(gptel-agent--localize-agent-tool gptel-agent-discussion--localize))
         (gptel-agent-workers-test--tool
          fsm "Discussion" '(:title "Worker task" :prompt "Implement" :preset "discussion-test-worker"))
         (setq chat (car (buffer-local-value 'gptel-agent-discussion--children parent)))
         (let* ((child (gptel-agent-discussion--chat-buffer chat))
                (child-fsm (gptel-agent-discussion--chat-fsm chat)))
           (with-current-buffer child (setq-local gptel-confirm-tool-calls nil))
           (gptel-agent-workers-test--tool
            child-fsm "Agent" `(:subagent_type "test-worker" :description "Implement"
                                              :prompt "Bounded task" :background ,background))
           (let* ((run (car (hash-table-values gptel-agent--runs)))
                  (worker-fsm (gptel-agent--run-fsm run))
                  (worker (gptel-agent--run-child-buffer run)))
             (when background
               (gptel-agent-workers-test--answer child-fsm "Waiting for worker")
               (should (eq (gptel-fsm-state child-fsm) 'AGWT)))
             (gptel-agent-workers-test--tool
              worker-fsm "TodoWrite"
              '(:todos [(:content "Implement" :activeForm "Implementing" :status "in_progress")]))
             ;; An asynchronous tool must complete or cancel from the child
             ;; discussion's UI without leaving its worker gate waiting.
             (push (gptel-get-tool "DiscussionDeferred")
                   (plist-get (gptel-fsm-info worker-fsm) :tools))
             (with-current-buffer worker (setq-local gptel-confirm-tool-calls t))
             (gptel-agent-workers-test--tool worker-fsm "DiscussionDeferred" nil)
             (let* ((pending (car (gptel-agent-discussion--chat-pending chat)))
                    (calls (gptel-agent-discussion--interaction-calls pending))
                    (overlays (gptel-agent-discussion--interaction-overlays pending)))
               (should (eq (gptel-agent-discussion--interaction-source-fsm pending) worker-fsm))
               (should (= (length overlays) 1))
               (should (eq (overlay-buffer (car overlays)) child))
               (with-current-buffer parent
                 (should-not (cl-some (lambda (ov) (overlay-get ov 'gptel-tool))
                                      (overlays-in (point-min) (point-max)))))
               (with-current-buffer child
                 (if (eq decision 'approve)
                     (gptel--accept-tool-calls calls (car overlays))
                   (gptel--reject-tool-calls calls (car overlays))))
               (should-not (gptel-agent-discussion--chat-pending chat))
               (if (eq decision 'approve)
                   (progn
                     (should (functionp tool-callback))
                     (funcall tool-callback "APPROVED-OPERATION-FINISHED")
                     (should (eq (gptel-fsm-state worker-fsm) 'WAIT))
                     (with-current-buffer worker (setq-local gptel-confirm-tool-calls nil))
                     (gptel-agent-workers-test--tool
                      worker-fsm "TodoWrite"
                      '(:todos [(:content "Implement" :activeForm "Implementing" :status "completed")]))
                     (gptel-agent-workers-test--answer worker-fsm "WORKER-FINISHED")
                     (should (eq (gptel-agent--run-state run) 'completed)))
                 (should-not tool-callback)
                 (should (eq (gptel-agent--run-state run) 'cancelled))))
             (gptel-agent-workers-test--wake child-fsm)
             (should (eq (gptel-fsm-state child-fsm) 'WAIT))
             (should (string-match-p (if (eq decision 'approve) "WORKER-FINISHED" "aborted")
                                     (gptel-agent-workers-test--data child-fsm)))
             (gptel-agent-workers-test--answer child-fsm "Implementation complete")
             (should (eq (gptel-agent-discussion--chat-state chat) 'idle))
             (should-not (gptel-agent--workers-active (gptel-agent--workers-for child-fsm))))))))))

(ert-deftest gptel-agent-discussion-descendant-approval-runs-in-worker-buffer ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let* ((child (gptel-agent-discussion--chat-buffer chat))
          (child-fsm (gptel-agent-discussion--chat-fsm chat))
          (worker (generate-new-buffer " *discussion-test-worker*"))
          (worker-fsm (gptel-make-fsm :state 'TOOL))
          (run (gptel-agent--make-run :state 'waiting-for-tool :fsm worker-fsm))
          (tool (gptel-make-tool :name "DescendantMutation" :description "Worker action"
                                 :args nil :function (lambda ()
                                                       (should (eq (current-buffer) worker))
                                                       (cl-incf executions) "done")))
          (info (list :buffer worker :backend (plist-get (gptel-fsm-info fsm) :backend)
                      :position (with-current-buffer child (point-max-marker)) :context run)))
     (unwind-protect
         (progn
           (setf (gptel-fsm-info worker-fsm) info)
           (gptel--display-tool-calls (list (list tool nil #'ignore)) info)
           (let ((pending (car (gptel-agent-discussion--chat-pending chat))))
             (should pending)
             (should (eq worker-fsm (gptel-agent-discussion--interaction-source-fsm pending)))
             (let ((ov (car (gptel-agent-discussion--interaction-overlays pending))))
               (should (eq (overlay-buffer ov) child))
               (with-current-buffer child
                 (gptel--accept-tool-calls (gptel-agent-discussion--interaction-calls pending) ov)))
             (should (= executions 1))
             (should (gptel-agent-discussion--live-p chat child-fsm))))
       (kill-buffer worker)))))

(ert-deftest gptel-agent-discussion-reviews-stay-local-and-readable ()
  (gptel-agent-discussion-test--with-chat
   (setq chat (gptel-agent-discussion-test--spawn fsm parent))
   (let* ((child (gptel-agent-discussion--chat-buffer chat))
          (file (list :path "/tmp/example.el" :id 1 :revision 1 :status 'pending))
          (queue (gptel-agent-review--make-queue :owner child :files (list file) :applied t)))
     (unwind-protect
         (progn
           (gptel-agent-review--refresh queue)
           (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
           (should (equal (gptel-agent-discussion--chat-review chat) '(("/tmp/example.el" 1))))
           (gptel-agent-review--refresh queue)
           (should (equal (gptel-agent-discussion--chat-review chat) '(("/tmp/example.el" 1))))
           (setf (plist-get file :revision) 2)
           (gptel-agent-review--refresh queue)
           (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent))
           (should (string-match-p "example.el.*2"
                                   (gptel-agent-discussion-test--control fsm "read" chat)))
           (gptel-agent-review--close queue)
           (should-not (gptel-agent-discussion--chat-review chat))
           (should-not (buffer-local-value 'gptel-agent-discussion--inbox parent)))
       (when (buffer-live-p (gptel-agent-review--queue-buffer queue))
         (kill-buffer (gptel-agent-review--queue-buffer queue)))))))

(ert-deftest gptel-agent-discussion-attention-visits-without-answering ()
  (save-window-excursion
    (gptel-agent-discussion-test--with-chat
      (setq chat (gptel-agent-discussion-test--spawn fsm parent))
      (let* ((child (gptel-agent-discussion--chat-buffer chat))
             (file (list :path "/tmp/example.el" :id 1 :revision 1 :status 'pending))
             (queue (gptel-agent-review--make-queue :owner child :files (list file)))
             (count (length requests))
             tree draft review opened)
        (unwind-protect
            (progn
              (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "Done")
              (with-current-buffer child
                (goto-char (point-max))
                (insert "My draft")
                (setq-local gptel-agent-review--queue queue)
                (gptel-agent-discussions)
                (setq tree (current-buffer)))
              (gptel-agent-review--refresh queue)
              (gptel-agent-discussion--send chat "Held message")
              (gptel-agent-discussion--flush child)
              (with-current-buffer tree
                (let ((row (cadar tabulated-list-entries)))
                  (should (equal "idle" (aref row 1)))
                  (should (string-match-p "1 review.*1 held (draft)" (aref row 2)))))
              (let ((items (gptel-agent-discussion-attention-items)))
                (should (= (length items) 2))
                (should (equal (mapcar (lambda (item) (plist-get item :id)) items)
                               (mapcar (lambda (item) (plist-get item :id))
                                       (gptel-agent-discussion-attention-items))))
                (dolist (item items)
                  (should (eq (plist-get item :buffer) child))
                  (should (floatp (plist-get item :time)))
                  (pcase (plist-get item :kind)
                    ('draft (setq draft (plist-get item :visit)))
                    ('review (setq review (plist-get item :visit))))))
              (funcall draft)
              (should (eq (current-buffer) child))
              (should (looking-at-p "My draft"))
              (should (equal (plist-get (car gptel-agent-discussion--inbox) :text) "Held message"))
              (cl-letf (((symbol-function 'smv/gptel-ediff-open)
                         (lambda (q f) (setq opened (and (eq q queue) (eq f file))))))
                (funcall review)
                (should opened)
                (should (eq (plist-get file :status) 'pending))
                (setf (plist-get file :revision) 2)
                (should-error (funcall review) :type 'user-error))
              (setq gptel-agent-discussion--inbox nil)
              (should-error (funcall draft) :type 'user-error)
              (setf (plist-get file :status) 'accepted)
              (gptel-agent-review--refresh queue)
              (should-not (gptel-agent-discussion-attention-items))
              (with-current-buffer tree
                (should (equal "" (aref (cadar tabulated-list-entries) 2))))
              (should (= count (length requests))))
          (gptel-agent-review--close queue)
          (when (buffer-live-p tree) (kill-buffer tree)))))))

(ert-deftest gptel-agent-discussion-attention-skips-active-turns-and-feedback ()
  (gptel-agent-discussion-test--with-chat
    (setq chat (gptel-agent-discussion-test--spawn fsm parent))
    (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
      (gptel-agent-discussion--send chat "Steering in flight")
      (setq-local gptel-agent-review--queue
                  (gptel-agent-review--make-queue
                   :owner (current-buffer) :files '((:status feedback) (:status cancelled))))
      (should-not (gptel-agent-discussion-attention-items)))))

(ert-deftest gptel-agent-discussion-monitoring-is-not-a-repetition-loop ()
  (with-temp-buffer
    (let ((gptel-agent-max-tool-repetitions 2))
      (dolist (action '("read" "wait" "list"))
        (dotimes (_ 4)
          (should-not (gptel-agent--detect-repetition
                       (list :name "DiscussionControl" :args (list :action action))))))
      (should-not gptel-agent--tool-call-history))))

(provide 'gptel-agent-discussion-test)
;;; gptel-agent-discussion-test.el ends here
