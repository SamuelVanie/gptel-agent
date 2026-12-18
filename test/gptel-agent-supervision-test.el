;;; gptel-agent-supervision-test.el --- Host API contract -*- lexical-binding: t; -*-

(require 'gptel-agent-discussion-test)

(defmacro gptel-agent-supervision-test--with-chat (&rest body)
  "Run BODY with a supervised ordinary chat and real lifecycle handlers."
  (declare (indent 0))
  `(gptel-agent-discussion-test--with-chat
     (gptel-agent-workers-test--answer fsm "Initial turn complete")
     (let* (events approvals batches
            (scope (gptel-agent-supervise
                    parent
                    :on-state-change
                    (lambda (handle request event) (push (list handle request event) events))
                    :on-tool-approval
                    (lambda (handle request calls) (push (list handle request calls) approvals) t)
                    :on-question
                    (lambda (handle request questions batch)
                      (push (list handle request questions batch) batches)))))
       (unwind-protect
           (progn
             (with-current-buffer parent
               (goto-char (point-max)) (insert "Supervised task") (gptel-send)
               (setq fsm gptel-agent-discussion--fsm))
             ,@body)
         (gptel-agent-supervision-stop scope)))))

(ert-deftest gptel-agent-supervision-silent-discussion-releases-held-answer ()
  (gptel-agent-supervision-test--with-chat
    (setq chat (gptel-agent-discussion-test--spawn fsm parent))
    (gptel-agent-workers-test--answer fsm "Final answer")
    (should (eq (gptel-fsm-state fsm) 'AGWT))
    (should (member (list scope fsm 'waiting-discussions) events))
    (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "Evidence")
    (accept-process-output nil 0.02)
    (should (eq (gptel-fsm-state fsm) 'DONE))
    (should (string-match-p "Final answer" (gptel-agent-discussion-test--buffer-text parent)))))

(ert-deftest gptel-agent-supervision-report-resumes-same-request ()
  (gptel-agent-supervision-test--with-chat
    (setq chat (gptel-agent-discussion-test--spawn fsm parent))
    (let ((child (gptel-agent-discussion--chat-fsm chat)))
      (gptel-agent-workers-test--answer fsm "Provisional answer")
      (gptel-agent-workers-test--tool child "DiscussionReport" '(:message "New evidence"))
      (accept-process-output nil 0.02)
      (should (eq (gptel-fsm-state fsm) 'WAIT))
      (should (string-match-p "New evidence" (gptel-agent-workers-test--data fsm)))
      (gptel-agent-workers-test--answer child "Finished")
      (gptel-agent-workers-test--answer fsm "Revised answer")
      (should (eq (gptel-fsm-state fsm) 'DONE)))))

(ert-deftest gptel-agent-supervision-narrowed-report-preserves-history ()
  (dolist (delivery '(flush settle))
    (dolist (stream '(nil t))
      (ert-info ((format "Delivery: %s, streaming: %s" delivery stream))
        (let ((gptel-agent-workers-test--stream stream))
          (gptel-agent-supervision-test--with-chat
           (setq chat (gptel-agent-discussion-test--spawn fsm parent))
           (gptel-agent-workers-test--answer fsm "Provisional answer" stream)
           (should (eq (gptel-fsm-state fsm) 'AGWT))
           (with-current-buffer parent
             (let ((before (buffer-string))
                   (end (point-max))
                   (count (length requests)))
               (narrow-to-region 2 12)
               (goto-char 4)
               (gptel-agent-discussion--emit chat 'report "NARROWED-ACTIVE-REPORT")
               (pcase delivery
                 ('flush (gptel-agent-discussion--flush parent))
                 ('settle (gptel-agent--supervision-settle scope)))
               (should (eq fsm gptel-agent-discussion--fsm))
               (should (eq (gptel-fsm-state fsm) 'WAIT))
               (should (= (1+ count) (length requests)))
               (should-not gptel-agent-discussion--inbox)
               (should (equal (list (point-min) (point-max) (point)) '(2 12 4)))
               (save-restriction
                 (widen)
                 (should (equal before (buffer-substring (point-min) end)))
                 (save-excursion
                   (goto-char end)
                   (search-forward "NARROWED-ACTIVE-REPORT")
                   (should-not (get-text-property (1- (point)) 'gptel))))
               (let ((data (gptel-agent-workers-test--data fsm)))
                 (should (string-match-p "Initial parent request" data))
                 (should (string-match-p "Provisional answer" data))
                 (should (= 1 (gptel-agent-workers-test--count "NARROWED-ACTIVE-REPORT" data))))
               (gptel-agent-discussion--flush parent)
               (gptel-agent--supervision-settle scope)
               (should (= (1+ count) (length requests)))))))))))

(ert-deftest gptel-agent-supervision-approval-is-owned-and-stop-is-idempotent ()
  (gptel-agent-supervision-test--with-chat
    (should-error (gptel-agent-supervise parent) :type 'user-error)
    (setq chat (gptel-agent-discussion-test--spawn fsm parent))
    (let ((child (gptel-agent-discussion--chat-fsm chat)))
      (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
        (setq-local gptel-confirm-tool-calls t))
      (gptel-agent-workers-test--tool child "DiscussionMutation" nil)
      (should (eq (caar approvals) scope))
      (should (eq (cadar approvals) child))
      (should (gptel-agent-supervision-request-live-p scope child))
      (should (= executions 0))
      (let ((calls (nth 2 (car approvals))))
        (gptel-agent-supervision-stop scope)
        (gptel-agent-supervision-stop scope)
        (should-not (gptel-agent-discussion--active-p child))
        (should-not (gptel-agent-supervision-request-live-p scope child))
        ;; The discussion guard also rejects an already retained approval.
        (with-current-buffer (plist-get (gptel-fsm-info child) :buffer)
          (gptel--accept-tool-calls calls))
        (should (= executions 0))
        (setq approvals nil)
        (gptel--display-tool-calls calls (gptel-fsm-info child))
        (should-not approvals))
      (let ((new (gptel-agent-supervise parent)))
        (should-not (eq new scope))
        (gptel-agent-supervision-stop new)))))

(ert-deftest gptel-agent-supervision-routes-child-outside-approval-before-minibuffer ()
  (gptel-agent-supervision-test--with-chat
    (setq chat (gptel-agent-discussion-test--spawn fsm parent))
    (let* ((child (gptel-agent-discussion--chat-fsm chat))
           (buffer (gptel-agent-discussion--chat-buffer chat))
           (info (gptel-fsm-info child))
           (directory (make-temp-file "supervised-child-" t))
           (workspace (expand-file-name "workspace/" directory))
           (path (expand-file-name "outside" directory))
           (gptel-agent-history-directory (expand-file-name "history/" directory)))
      (unwind-protect
          (with-current-buffer buffer
            (make-directory workspace)
            (cd workspace)
            (setq-local gptel-agent-use-project-instructions nil
                        gptel-confirm-tool-calls t
                        gptel-pre-tool-call-functions '(smv/gptel-ediff-tool-call))
            (push (gptel-get-tool "Write") (plist-get info :tools))
            (should-error (gptel-agent-supervision-set-auto-approve-tools scope t child)
                          :type 'user-error)
            (should-not (gptel-agent--supervision-auto-approve-tools-p child))
            (gptel-agent-supervision-set-auto-approve-tools scope t)
            (cl-letf (((symbol-function 'message)
                       (lambda (format-string &rest _)
                         (when (string-prefix-p "Tool approval waiting" (or format-string ""))
                           (ert-fail "Unexpected approval notice")))))
              (gptel-agent-workers-test--tool child "Write" (list :file_path path :content "ok")))
            (should (eq (cadar approvals) child))
            (should (plist-get (car (plist-get info :tool-use)) :agent-access-pending))
            (let ((calls (nth 2 (pop approvals))))
              (should-not (file-exists-p path))
              (cl-letf (((symbol-function 'read-multiple-choice)
                         (lambda (&rest _) (ert-fail "Unexpected local prompt"))))
                (dolist (minibuffer '(nil t))
                  (let ((buffer-read-only (not minibuffer)))
                    (gptel--display-tool-calls calls info minibuffer))
                  (should (equal (pop approvals) (list scope child calls)))))
              (gptel--accept-tool-calls calls))
            (should (file-exists-p path))
            (should-not gptel-agent-review--queue)
            (should-not gptel-agent-access--grant)
            (should-not (gptel-agent-discussion--chat-pending chat)))
        (delete-directory directory t)))))

(ert-deftest gptel-agent-supervision-mixed-search-keeps-approval-live ()
  (gptel-agent-supervision-test--with-chat
    (let ((info (gptel-fsm-info fsm)) search)
      (with-current-buffer parent (setq-local gptel-confirm-tool-calls 'auto))
      (push (gptel-agent--repo-tool (gptel-get-tool "Glob") fsm
                                    (gptel-agent--repo-select-backend))
            (plist-get info :tools))
      ;; Hold the search after it registers cleanup, without starting a process.
      (cl-letf (((symbol-function 'gptel-agent--repo-walk-directories)
                 (lambda (job _) (setq search job))))
        (gptel--parse-response
         (plist-get info :backend)
         '(:choices [(:message (:role "assistant" :content :null
                       :tool_calls [(:id "change" :type "function"
                                     :function (:name "DiscussionMutation" :arguments "{}"))
                                    (:id "search" :type "function"
                                     :function (:name "Glob" :arguments "{\"pattern\":\"*\"}"))]))])
         info)
        (gptel--fsm-transition fsm 'TYPE)
        (gptel--fsm-transition fsm))
      (should search)
      (should (= (length approvals) 1))
      (should (eq (cadar approvals) fsm))
      (should (memq (gptel-agent--repo-cleanup search) (plist-get info :post)))
      (gptel-agent--repo-finish search "complete")
      (should-not (plist-get info :post))
      (should (eq (gptel-fsm-state fsm) 'TOOL))
      (should (= executions 0))
      (gptel--accept-tool-calls (nth 2 (car approvals)))
      (should (= executions 1))
      (should (eq (gptel-fsm-state fsm) 'WAIT)))))

(ert-deftest gptel-agent-supervision-questions-continue-only-the-owning-request ()
  (gptel-agent-supervision-test--with-chat
    (setq chat (gptel-agent-discussion-test--spawn fsm parent))
    (let ((child (gptel-agent-discussion--chat-fsm chat)))
      (gptel-agent-workers-test--tool
       child "AskUserQuestion" '(:questions [(:question "Which finish?")]))
      (gptel-agent-workers-test--tool
       fsm "AskUserQuestion" '(:questions [(:question "Superseded") (:question "Where?")]))
      (gptel-agent-workers-test--tool
       fsm "AskUserQuestion"
       '(:action "update"
         :questions [(:question_number 1 :question "Which model?"
                      :choices [(:value "Custom" :description "Hand-built" :recommended t)])]))
      (should-not batches)
      (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
      (gptel-agent-workers-test--answer child "Provisional conclusion")
      (should (eq (gptel-fsm-state child) 'AGQA))
      (pcase-let ((`((,child-scope ,child-fsm ,_ ,child-batch)
                     (,root-scope ,root-fsm ,questions ,root-batch)) batches))
        (should (and (eq scope child-scope) (eq scope root-scope)))
        (should (and (eq child child-fsm) (eq fsm root-fsm)))
        (should (equal questions
                       '((:question "Which model?"
                          :choices ((:value "Custom" :description "Hand-built" :recommended t)))
                         (:question "Where?" :choices nil))))
        (let ((count (length requests)))
          (dolist (invalid '(("short") ["valid" " "] "invalid"))
            (should-error (gptel-agent-supervision-answer-questions scope root-batch invalid)
                          :type 'user-error))
          (should (gptel-agent-supervision-question-live-p scope root-batch))
          (should (= count (length requests)))
          (gptel-agent-supervision-answer-questions scope child-batch nil)
          (should-not (gptel-agent-discussion--chat-pending chat))
          (gptel-agent-workers-test--wake child)
          (should (eq (gptel-fsm-state child) 'WAIT))
          (should (string-match-p "User cancelled interaction" (gptel-agent-workers-test--data child)))
          (should (eq (gptel-fsm-state fsm) 'TOOL))
          (gptel-agent-supervision-answer-questions scope root-batch ["Custom" "Any town"])
          (should (= (+ 2 count) (length requests)))
          (should (eq (gptel-fsm-state fsm) 'WAIT))
          (should (string-match-p (regexp-quote "Q1: Which model?\nR1: Custom\n\nQ2: Where?\nR2: Any town")
                                  (gptel-agent-workers-test--data fsm))))
        ;; A fresh queue in the very same FSM must reject the previous token.
        (gptel-agent-workers-test--tool
         fsm "AskUserQuestion" '(:questions [(:question "Another?")]))
        (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
        (should-error (gptel-agent-supervision-answer-questions scope root-batch nil)
                      :type 'user-error)
        (let ((fresh (nth 3 (car batches))))
          (should (gptel-agent-supervision-question-live-p scope fresh))
          (gptel-agent-supervision-stop scope)
          (should-error (gptel-agent-supervision-answer-questions scope fresh '("late"))
                        :type 'user-error))))))

(ert-deftest gptel-agent-supervision-native-question-submission-expires-host-batch ()
  (gptel-agent-supervision-test--with-chat
    (gptel-agent-workers-test--tool
     fsm "AskUserQuestion" '(:questions [(:question "Color?" :choices [(:value "Red")])]))
    (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
    (let ((batch (nth 3 (car batches))) (count (length requests)))
      (with-current-buffer (gptel-agent--question-queue-buffer batch)
        (goto-char (point-min))
        (gptel-agent--ask-confirm-choice)
        (gptel-agent--ask-submit))
      (should (= (1+ count) (length requests)))
      (should-not (gptel-agent-supervision-question-live-p scope batch))
      (should-error (gptel-agent-supervision-answer-questions scope batch '("Blue"))
                    :type 'user-error))))

(ert-deftest gptel-agent-supervision-new-invocation-starts-fresh-loop-history ()
  (with-temp-buffer
    (let ((add '(:name "AskUserQuestion" :args (:action "add" :questions [(:question "Color?")])))
          (wait '(:name "AskUserQuestion" :args (:action "wait")))
          (gptel-agent-tool-cycle-length 4))
      ;; A paused host retires the request while its tool is still waiting.
      (let ((first (gptel-agent-supervise (current-buffer))))
        (should-not (gptel-agent--detect-repetition add))
        (should-not (gptel-agent--detect-repetition wait))
        (gptel-agent-supervision-stop first))
      (let ((resumed (gptel-agent-supervise (current-buffer))))
        (unwind-protect
            (progn
              (should-not (gptel-agent--detect-repetition add))
              (should-not (gptel-agent--detect-repetition wait))
              ;; The same cycle repeated within this invocation is still blocked.
              (should-not (gptel-agent--detect-repetition add))
              (should (string-match-p
                       "A-B-A-B" (plist-get (gptel-agent--detect-repetition wait) :result))))
          (gptel-agent-supervision-stop resumed))))))

(ert-deftest gptel-agent-supervision-retry-restores-report-delivery ()
  (gptel-agent-supervision-test--with-chat
    (setf (plist-get (gptel-fsm-info fsm) :error) "Unavailable"
          (plist-get (gptel-fsm-info fsm) :http-status) "503")
    (gptel--fsm-transition fsm 'ERRS)
    (should (eq (gptel-agent-supervision-retry scope fsm) fsm))
    (setf (plist-get (gptel-fsm-info fsm) :error) nil)
    (gptel--fsm-transition fsm 'WAIT)
    (setq chat (gptel-agent-discussion-test--spawn fsm parent))
    (let ((child (gptel-agent-discussion--chat-fsm chat)))
      (gptel-agent-workers-test--answer fsm "Provisional answer")
      (gptel-agent-workers-test--tool child "DiscussionReport" '(:message "Evidence after retry"))
      (accept-process-output nil 0.02)
      (should (eq (gptel-fsm-state fsm) 'WAIT))
      (should (string-match-p "Evidence after retry" (gptel-agent-workers-test--data fsm)))
      (gptel-agent-workers-test--answer child "Finished")
      (gptel-agent-workers-test--answer fsm "Recovered answer")
      (should (eq (gptel-fsm-state fsm) 'DONE)))
    (should-error (gptel-agent-supervision-retry scope fsm) :type 'user-error)))

(ert-deftest gptel-agent-supervision-retry-delivers-pending-workers-once ()
  (let ((gptel-agent-workers-test--stream t)
        (gptel-agent-workers-test--backend
         (gptel-make-openai-responses "managed-retry" :key "unused"
                                      :stream t :models '(test))))
    (gptel-agent-workers-test--with-chat
      (let ((scope (gptel-agent-supervise parent)))
        (gptel-agent-supervision-set-auto-approve-tools scope nil fsm)
        (setf (plist-get (gptel-fsm-info fsm) :runner-request-managed) t)
        (let* ((old (gptel-agent--workers-for fsm))
               (finished (gptel-agent-workers-test--launch fsm))
               (active (gptel-agent-workers-test--launch fsm "test-worker"))
               (nested (gptel-agent-workers-test--launch (gptel-agent--run-fsm active)))
               (count (length requests)))
          (gptel-agent-workers-test--answer (gptel-agent--run-fsm finished) "PENDING-EVIDENCE" t)
          (should (equal (gptel-agent--workers-events old) (list finished)))
          (dotimes (attempt 2)
            (setf (plist-get (gptel-fsm-info fsm) :error) "Curl failed with exit code 92"
                  (plist-get (gptel-fsm-info fsm) :http-status) "200")
            (gptel--fsm-transition fsm 'ERRS)
            (should (gptel-agent--workers-closed old))
            (should-not (gptel-agent--workers-wakeup old))
            (should (eq (gptel-agent--run-state active) 'cancelled))
            (should (eq (gptel-agent--run-state nested) 'cancelled))
            (should (zerop (hash-table-count gptel-agent--runs)))
            (gptel-agent--workers-wake old)
            (gptel-agent-supervision-retry scope fsm)
            (should-not (gptel-agent--workers-retry-events old))
            (should (= (length requests) (+ count attempt)))
            (when (zerop attempt)
              (should-not (gptel-agent--run-delivered finished))
              (should-not (gptel-agent--run-delivered active)))
            (gptel--fsm-transition fsm 'WAIT)
            (should (= (length requests) (+ count attempt 1)))
            (should (eq (caar requests) fsm))
            (let ((payload (prin1-to-string (cdar requests))))
              (should (= 1 (gptel-agent-workers-test--count "PENDING-EVIDENCE" payload)))
              (should (= 1 (gptel-agent-workers-test--count "status: cancelled" payload))))
            (should (gptel-agent--run-delivered finished))
            (should (gptel-agent--run-delivered active))
            (should-not (gptel-agent--run-delivered nested))
            (setq old (gptel-agent--workers-for fsm)))
          (gptel-agent-workers-test--answer fsm "Recovered" t)
          (should (eq (gptel-fsm-state fsm) 'DONE)))))))

(ert-deftest gptel-agent-supervision-terminal-errors-discard-worker-reports ()
  (dolist (mode '(stopped aborted unmanaged))
    (gptel-agent-workers-test--with-chat
      (let ((scope (gptel-agent-supervise parent))
            (gate (gptel-agent--workers-for fsm)))
        (gptel-agent-supervision-set-auto-approve-tools scope nil fsm)
        (unless (eq mode 'unmanaged)
          (setf (plist-get (gptel-fsm-info fsm) :runner-request-managed) t))
        (let ((worker (gptel-agent-workers-test--launch fsm)))
          (gptel-agent-workers-test--answer (gptel-agent--run-fsm worker) "DISCARDED-REPORT")
          (setf (plist-get (gptel-fsm-info fsm) :error) "Unavailable")
          (gptel--fsm-transition fsm (if (eq mode 'aborted) 'ABRT 'ERRS))
          (should-not (gptel-agent--workers-events gate))
          (if (eq mode 'stopped)
              (should (equal (gptel-agent--workers-retry-events gate) (list worker)))
            (should-not (gptel-agent--workers-retry-events gate)))
          (gptel-agent-supervision-stop scope)
          (should-not (gptel-agent--workers-retry-events gate))
          (should-error (gptel-agent-supervision-retry scope fsm) :type 'user-error)
          (should-not (gptel-agent--run-delivered worker)))))))

(ert-deftest gptel-agent-supervision-unrelated-chat-keeps-independent-discussions ()
  (gptel-agent-supervision-test--with-chat
    (let ((supervised-fsm fsm) (supervised-parent parent))
      (setq chat (gptel-agent-discussion-test--spawn fsm parent))
      (gptel-agent-workers-test--answer fsm "Held answer")
      (gptel-agent-discussion-test--with-chat
        (let ((independent (gptel-agent-discussion-test--spawn fsm parent)))
          (gptel-agent-workers-test--answer fsm "Independent answer")
          (should (eq (gptel-fsm-state fsm) 'DONE))
          (should (eq (gptel-fsm-state supervised-fsm) 'AGWT))
          (gptel-agent-supervision-stop scope)
          (should (gptel-agent-discussion--active-p
                   (gptel-agent-discussion--chat-fsm independent)))
          (should (buffer-live-p supervised-parent)))))))

(ert-deftest gptel-agent-supervision-killing-owner-stops-descendants ()
  (gptel-agent-supervision-test--with-chat
    (setq chat (gptel-agent-discussion-test--spawn fsm parent))
    (let ((child (gptel-agent-discussion--chat-fsm chat))
          (buffer (gptel-agent-discussion--chat-buffer chat)))
      (unwind-protect
          (progn
            (kill-buffer parent)
            (should-not (gptel-agent-discussion--active-p child))
        (should-not (gptel-agent-supervision-request-live-p scope child))
            (should-error (gptel-agent-supervision-retry scope fsm) :type 'user-error))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gptel-agent-supervision-raw-worker-reports-work-without-host ()
  (gptel-agent-workers-test--with-chat
    (with-current-buffer parent
      (setq-local gptel-agent-preset
                  '(:tools ("Discussion" "DiscussionControl"))
                  gptel-prompt-transform-functions
                  '(gptel-agent--localize-agent-tool gptel-agent-discussion--localize)))
    (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
           (child (gptel-agent--run-fsm run))
           (buffer (gptel-agent--run-child-buffer run))
           (chat (gptel-agent-discussion-test--spawn child buffer))
           (discussion (gptel-agent-discussion--chat-fsm chat)))
      (unwind-protect
          (progn
            (gptel-agent-workers-test--tool
             discussion "DiscussionReport" '(:message "Raw evidence for worker"))
            (gptel-agent-workers-test--tool child "DiscussionControl" '(:action "list"))
            (should (gptel-agent--run-active-p run))
            (should (string-match-p "Raw evidence for worker" (gptel-agent-workers-test--data child)))
            (should (string-match-p "Raw evidence for worker" (gptel-agent-discussion-test--buffer-text buffer)))
            (should-not (string-match-p "Raw evidence for worker" (gptel-agent--run-response run)))
            (gptel-agent-workers-test--answer child "Final evidence")
            (should (eq (gptel-agent--run-state run) 'completed)))
        (when (buffer-live-p (gptel-agent-discussion--chat-buffer chat))
          (kill-buffer (gptel-agent-discussion--chat-buffer chat)))))))

(ert-deftest gptel-agent-supervision-narrowed-worker-report-keeps-buffer-ownership ()
  (gptel-agent-workers-test--with-chat
    (with-current-buffer parent
      (setq-local gptel-agent-preset '(:tools ("Discussion" "DiscussionControl"))
                  gptel-prompt-transform-functions
                  '(gptel-agent--localize-agent-tool gptel-agent-discussion--localize)))
    (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
           (child (gptel-agent--run-fsm run))
           (buffer (gptel-agent--run-child-buffer run))
           (chat (gptel-agent-discussion-test--spawn child buffer)))
      (unwind-protect
          (progn
            (should (eq (marker-buffer (plist-get (gptel-fsm-info child) :position)) parent))
            (with-current-buffer parent (narrow-to-region 2 12) (goto-char 4))
            (with-current-buffer buffer
              (let ((before (buffer-string)) (end (point-max)))
                (narrow-to-region 2 12)
                (goto-char 4)
                (gptel-agent-discussion--emit chat 'report "NARROWED-WORKER-REPORT")
                ;; Deliver at the request boundary with the worker's real callback.
                (gptel-agent-discussion--before-wait child)
                (should (equal (list (point-min) (point-max) (point)) '(2 12 4)))
                (save-restriction
                  (widen)
                  (should (equal before (buffer-substring (point-min) end)))
                  (should (string-match-p "NARROWED-WORKER-REPORT"
                                          (buffer-substring end (point-max)))))))
            (with-current-buffer parent
              (should (equal (list (point-min) (point-max) (point)) '(2 12 4)))
              (save-restriction
                (widen)
                (should-not (string-match-p "NARROWED-WORKER-REPORT" (buffer-string)))))
            (should (string-match-p "NARROWED-WORKER-REPORT" (gptel-agent-workers-test--data child)))
            (should-not (string-match-p "NARROWED-WORKER-REPORT" (gptel-agent--run-response run))))
        (when (buffer-live-p (gptel-agent-discussion--chat-buffer chat))
          (kill-buffer (gptel-agent-discussion--chat-buffer chat)))))))

(provide 'gptel-agent-supervision-test)
;;; gptel-agent-supervision-test.el ends here
