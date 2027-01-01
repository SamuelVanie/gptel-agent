;;; gptel-agent-review-aside-test.el --- Review aside regressions -*- lexical-binding: t; -*-

(require 'gptel-agent-review-test)
(require 'gptel-agent-workers-test)
(require 'gptel-agent-review-aside)
(require 'gptel-context)

(defmacro gptel-aside-test--with-chat (&rest body)
  "Run BODY with real review/chat handlers, mocking only network transport."
  (declare (indent 0))
  `(gptel-review-test--with-files '(("one" . "old\n"))
     (let ((owner (current-buffer))
           (gptel-default-mode #'text-mode)
           (gptel-post-response-functions nil)
           (gptel-post-request-hook nil)
           (gptel-pre-response-hook nil)
           (gptel-log-level nil)
           requests aside)
       (cl-letf (((symbol-function 'gptel-curl-get-response)
                  (lambda (fsm)
                    (let ((info (gptel-fsm-info fsm)))
                      (setf (gptel-fsm-info fsm)
                            (plist-put info :callback
                                       (or (plist-get info :callback)
                                           (if (plist-get info :stream)
                                               #'gptel-curl--stream-insert-response
                                             #'gptel--insert-response)))))
                    (push fsm requests)))
                 ((symbol-function 'gptel--url-get-response)
                  (lambda (&rest _) (ert-fail "Unexpected URL transport")))
                 ((symbol-function 'display-buffer-in-side-window) (lambda (&rest _) nil)))
         (unwind-protect
             (progn
               (text-mode)
               (setq-local gptel-backend
                           (or gptel-agent-workers-test--backend
                               (gptel-make-openai "aside-test" :key "unused" :models '(test) :stream t))
                           gptel-model 'test gptel-use-curl t
                           gptel-system-prompt "Parent system instructions"
                           gptel-temperature 0.3 gptel-max-tokens 512
                           gptel-stream gptel-agent-workers-test--stream
                           gptel-agent-use-project-instructions nil
                           gptel-agent-preset nil gptel-use-tools t
                           gptel-tools (list (gptel-get-tool "Edit"))
                           gptel-prompt-transform-functions '(gptel-agent-discussion--localize))
               (gptel-mode 1)
               (insert "Initial parent question\n\n"
                       (propertize "Earlier parent answer" 'gptel 'response)
                       "\n\nLatest parent request")
               (gptel-review-test--submit "Edit" '(:mode "replace" :file_path "one" :old_str "old" :new_str "new"))
               ,@body)
           (when gptel-agent-review--queue
             (dolist (entry (gptel-agent-review--queue-asides gptel-agent-review--queue))
               (when (buffer-live-p (cdr entry)) (kill-buffer (cdr entry))))))))))

(defun gptel-aside-test--data (fsm)
  "Return serialized payload of FSM."
  (prin1-to-string (plist-get (gptel-fsm-info fsm) :data)))

(ert-deftest gptel-aside-unlink-question-receives-link-metadata ()
  (gptel-aside-test--with-chat
    (with-temp-file "shared" (insert "unrelated target contents"))
    (make-symbolic-link "./shared" "alias")
    (gptel-review-test--submit
     "Edit" '(:mode "batch" :root_directory "." :operations [(:operation "delete" :file_path "alias")]))
    (setq aside (gptel-agent-review-aside
                 gptel-agent-review--queue (gptel-review-test--file 2) "What will be removed?"))
    (with-current-buffer aside
      (should (string-search "Symbolic link to \"./shared\"" (buffer-string)))
      (should (string-search "Proposed file (deleted)" (buffer-string)))
      (should-not (string-search "unrelated target contents" (buffer-string))))))

(ert-deftest gptel-aside-name-shares-the-owner-family-once ()
  (dolist (existing-id '(nil "1234abcd"))
    (gptel-aside-test--with-chat
      (rename-buffer "*gptel:Patch review*")
      (when existing-id (gptel-agent--show-family-id existing-id))
      (setq aside (gptel-agent-review-aside
                   gptel-agent-review--queue (gptel-review-test--file 1) ""))
      (let ((id (buffer-local-value 'gptel-agent--family-id aside)))
        (should (and id (equal id gptel-agent--family-id)))
        (when existing-id (should (equal id existing-id)))
        (should (equal (buffer-name owner) (format "*gptel:[%s][main] Patch review*" id)))
        (should (equal (buffer-name aside)
                       (format "*Review aside: [%s] one — *gptel:Patch review**" id)))))))

(defun gptel-aside-test--check-header ()
  "Check that the current header contains exactly one aside hint."
  (should (= 1 (cl-count-if (lambda (part)
                              (and (stringp part) (string-search "Aside: C-c RET" part)))
                            (flatten-tree header-line-format)))))

(ert-deftest gptel-aside-header-keeps-view-ownership-and-native-controls ()
  (gptel-aside-test--with-chat
    ;; Reproduce an optional view saving the native header on startup.  It
    ;; restores status only if its installed list is still the active one.
    (let* ((gptel-use-header-line t)
           native controls installed
           (gptel-mode-hook
            (list (lambda ()
                    (setq native header-line-format
                          controls (nth 2 native)
                          installed (list "Compact" (nth 1 native))
                          header-line-format installed)))))
      (setq aside (gptel-agent-review-aside
                   gptel-agent-review--queue (gptel-review-test--file 1) ""))
      (with-current-buffer aside
        (dolist (view '(initial compact detailed))
          (unless (eq view 'initial)
            (setq installed (list (if (eq view 'detailed)
                                      (list "Details" (car native)) "Compact")
                                  (nth 1 native))
                  header-line-format installed)
            (run-hooks 'gptel-ui-mode-hook))
          (gptel--update-status " Waiting..." 'warning)
          (should (eq header-line-format installed))
          (gptel-aside-test--check-header)
          (setf (nth 1 native) (nth 1 installed))
          (setq header-line-format native)
          (run-hooks 'gptel-ui-mode-hook)
          (should (eq header-line-format native))
          (should (equal (nth 1 native) " Waiting..."))
          (should (eq (nth 2 native) controls))
          (gptel-aside-test--check-header)
          (gptel--update-status " Ready" 'success))))))

(ert-deftest gptel-aside-header-survives-native-mode-toggle ()
  (dolist (gptel-use-header-line '(nil t))
    (gptel-aside-test--with-chat
      (setq aside (gptel-agent-review-aside
                   gptel-agent-review--queue (gptel-review-test--file 1) ""))
      (with-current-buffer aside
        (gptel-aside-test--check-header)
        (gptel-mode -1)
        (gptel-mode 1)
        (gptel--update-status " Waiting..." 'warning)
        (should (equal (if gptel-use-header-line (nth 1 header-line-format) mode-line-process)
                       " Waiting..."))
        (gptel-aside-test--check-header)))))

(ert-deftest gptel-aside-ediff-question-keeps-review-and-parent-independent ()
  (dolist (applied '(nil t))
    (gptel-aside-test--with-chat
      ;; Exercise both applied and staged queues.
      (when applied
        (gptel-agent-edit-apply (gptel-agent-review--queue-files gptel-agent-review--queue))
        (setf (gptel-agent-review--queue-applied gptel-agent-review--queue) t))
      (gptel-send)
      ;; The author has already reached a tool boundary in a real review.
      (setq-local gptel--fsm-last (car requests))
      (insert "PRIVATE-DRAFT")
      (let* ((parent-fsm gptel--fsm-last)
             (parent-text (buffer-string))
             (parent-data (copy-tree (plist-get (gptel-fsm-info parent-fsm) :data) t)))
        (gptel-review-test--open 1)
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Why this change?")))
          (gptel-edit-test--key "A"))
        (setq aside (cdar (gptel-agent-review--queue-asides gptel-agent-review--queue)))
        (should (buffer-local-value 'gptel-agent--child-chat-p aside))
        (should-not (gptel-agent-chat--main-p aside))
        (let* ((fsm (buffer-local-value 'gptel-agent-review-aside--fsm aside))
               (data (gptel-aside-test--data fsm)))
          (dolist (text '("Initial parent question" "Earlier parent answer" "Latest parent request"
                          "Parent system instructions" "revision 1" "old" "new" "Why this change?"))
            (should (string-match-p (regexp-quote text) data)))
          (should-not (string-search "PRIVATE-DRAFT" data))
          (should (eq gptel-backend (plist-get (gptel-fsm-info fsm) :backend)))
          (should (eq 'test (plist-get (gptel-fsm-info fsm) :model)))
          (should (= 0.3 (plist-get (plist-get (gptel-fsm-info fsm) :data) :temperature)))
          (should-not (plist-get (gptel-fsm-info fsm) :tools))
          (should-not (plist-get (plist-get (gptel-fsm-info fsm) :data) :tools))
          (gptel-agent-workers-test--answer fsm "ASIDE-ANSWER")
          (should (string-match-p "ASIDE-ANSWER" (with-current-buffer aside (buffer-string)))))
        (should (eq parent-fsm gptel--fsm-last))
        (should (eq 'WAIT (gptel-fsm-state parent-fsm)))
        (should (equal parent-text (buffer-string)))
        (should (equal parent-data (plist-get (gptel-fsm-info parent-fsm) :data)))
        (should-not outcomes)
        (should-not gptel-agent-review--delivery)
        (should (eq 'pending (plist-get (gptel-review-test--file 1) :status)))
        (should (equal (gptel-edit-test--read "one") (if applied "new\n" "old\n")))
        ;; Asking must not require a revision before acceptance.
        (gptel-edit-test--key "a")
        (should (eq 'accepted (plist-get (gptel-review-test--file 1) :status)))))))

(ert-deftest gptel-aside-excludes-parent-draft-after-answer-or-recovery ()
  (dolist (restored '(nil t))
    (gptel-aside-test--with-chat
      (gptel-send)
      (gptel-agent-workers-test--answer (car requests) "Completed answer")
      (when restored
        ;; Legacy sessions have response properties but no live request.
        (setq gptel--fsm-last nil gptel-agent-discussion--fsm nil))
      (goto-char (point-max))
      (insert "PRIVATE-DRAFT")
      (setq aside (gptel-agent-review-aside
                   gptel-agent-review--queue (gptel-review-test--file 1) "Explain"))
      (dolist (text (list (with-current-buffer aside (buffer-string))
                          (gptel-aside-test--data (car requests))))
        (should (string-search "Latest parent request" text))
        (should (string-search "Completed answer" text))
        (should-not (string-search "PRIVATE-DRAFT" text))))))

(ert-deftest gptel-aside-respects-saved-send-boundary-and-draft-only-chats ()
  (dolist (submitted '(nil t))
    (gptel-aside-test--with-chat
      (erase-buffer)
      (when submitted
        (insert "Recovered request")
        (setq-local gptel-agent-session--sent-end (point-marker)))
      (insert "PRIVATE-DRAFT")
      (setq aside (gptel-agent-review-aside
                   gptel-agent-review--queue (gptel-review-test--file 1) "Explain"))
      (let ((data (gptel-aside-test--data (car requests))))
        (should (string-search "Question: Explain" data))
        (when submitted (should (string-search "Recovered request" data)))
        (should-not (string-search "PRIVATE-DRAFT" data))))))

(ert-deftest gptel-aside-copies-only-accessible-submitted-history ()
  (dolist (scope '(visible question-only recovered-question draft-only))
    (gptel-aside-test--with-chat
      (erase-buffer)
      (insert "PRIVATENOTSENT\n")
      (narrow-to-region (point-max) (point-max))
      (insert "Visible question")
      (let ((question-end (point)))
        (gptel-send)
        (should-not (string-search "PRIVATENOTSENT" (gptel-aside-test--data (car requests))))
        (gptel-agent-workers-test--answer (car requests) "Completed answer")
        (goto-char (point-max))
        (let ((draft-start (point)))
          (insert "PRIVATE-DRAFT")
          (pcase scope
            ((or 'question-only 'recovered-question)
             (narrow-to-region (point-min) question-end))
            ('draft-only (narrow-to-region draft-start (point-max)))))
        (when (eq scope 'recovered-question)
          (setq gptel--fsm-last nil gptel-agent-discussion--fsm nil))
        (let ((transient-mark-mode t) (start (point-min)) (end (point-max)))
          (goto-char end)
          (push-mark (1- end) t t)
          (setq aside (gptel-agent-review-aside
                       gptel-agent-review--queue (gptel-review-test--file 1) "Explain"))
          (should (= (point-min) start))
          (should (= (point-max) (point) end))
          (should (and (use-region-p) (= (mark) (1- end))))
          (dolist (text (list (with-current-buffer aside (buffer-string))
                              (gptel-aside-test--data (car requests))))
            (should-not (string-search "PRIVATENOTSENT" text))
            (should-not (string-search "PRIVATE-DRAFT" text))
            (if (eq scope 'draft-only)
                (should-not (string-search "Visible question" text))
              (should (string-search "Visible question" text)))
            (if (eq scope 'visible)
                (should (string-search "Completed answer" text))
              (should-not (string-search "Completed answer" text)))))))))

(ert-deftest gptel-aside-captures-selected-revision-before-minibuffer-updates ()
  ;; Modal editors such as Meow bind A in an emulation map, above minor modes.
  (let* ((modal-map (make-sparse-keymap))
         (emulation-mode-map-alists
          (cons (list (cons t modal-map)) emulation-mode-map-alists)))
    (define-key modal-map (kbd "A") #'ignore)
    (dolist (side '(original proposed))
      (gptel-aside-test--with-chat
        (gptel-review-test--submit "Write" '(:file_path "one" :content "first\nsecond\nthird\n"))
        (gptel-review-test--open 1)
        (let* ((view (gptel-agent-review--queue-view gptel-agent-review--queue))
               (buffer (if (eq side 'original) (smv/gptel-ediff--view-original view)
                         (smv/gptel-ediff--view-proposed view))))
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _)
                       (with-current-buffer owner
                         (gptel-review-test--submit "Insert" '(:file_path "one" :line_number -1 :new_str "LATER-REVISION")))
                       "Explain the selection")))
            (with-current-buffer buffer
              (let ((transient-mark-mode t))
                (goto-char (point-min))
                ;; A region ending at the next line excludes that line.
                (if (eq side 'original) (forward-char 2) (forward-line 2))
                (set-mark (point))
                (goto-char (point-min))
                (activate-mark)
                (call-interactively (key-binding (kbd "A"))))))
          (should (= 1 (length requests)))
          (let ((data (gptel-aside-test--data (car requests))))
            (should (string-match-p "revision 2" data))
            (should (string-match-p
                     (regexp-quote (if (eq side 'original)
                                       "Selected context (original file), line 1:\nol\n\nQuestion: Explain the selection"
                                     "Selected context (proposed changes), lines 1-2:\nfirst\nsecond\n\n\nQuestion: Explain the selection"))
                     data))
            (should-not (string-match-p "LATER-REVISION" data)))
          (should (= 3 (plist-get (gptel-review-test--file 1) :revision)))
          (should-not outcomes)
          (should (eq 'pending (plist-get (gptel-review-test--file 1) :status)))
          (gptel-edit-test--key "Q"))))))

(ert-deftest gptel-aside-followups-use-own-history-across-backends ()
  (dolist (backend (list (gptel-make-openai "aside-o" :host "example.invalid" :key "unused" :models '(test) :stream t)
                         (gptel-make-openai-responses "aside-r" :key "unused" :models '(test) :stream t)
                         (gptel-make-anthropic "aside-a" :key "unused" :models '(test) :stream t)
                         (gptel-make-gemini "aside-g" :key "unused" :models '(test) :stream t)))
    (dolist (stream '(nil t))
      (let ((gptel-agent-workers-test--backend backend)
            (gptel-agent-workers-test--stream stream))
        (gptel-aside-test--with-chat
          (setq aside (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "First aside question"))
          (gptel-agent-workers-test--answer (car requests) "First aside answer" stream)
          ;; Ordinary gptel follow-ups remain in the aside too.
          (with-current-buffer aside
            (goto-char (point-max)) (insert "Follow-up question") (gptel-send))
          (let ((data (gptel-aside-test--data (car requests))))
            (dolist (text '("First aside question" "First aside answer" "Follow-up question"))
              (should (string-match-p text data))))
          (gptel-agent-workers-test--answer (car requests) "Second aside answer" stream)
          (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1)
                                    "Explain again" " (original file), line 1:\nol")
          (let ((data (gptel-aside-test--data (car requests))))
            (should (= 2 (length (split-string data "Original file:"))))
            (should (string-search "Original file:\nold\n\n\nProposed file:\nnew" data))
            (should (string-search "Use the earlier original and proposed files" data))
            (should (string-search "Selected context (original file), line 1:\nol\n\nQuestion: Explain again" data))
            (should-not (plist-get (plist-get (gptel-fsm-info (car requests)) :data) :tools)))
          (gptel-agent-workers-test--answer (car requests) "Third aside answer" stream)
          (should-not (string-match-p "aside answer" (buffer-string)))
          (should-not outcomes)
          (should (eq aside (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "")))
          (should (= 3 (length requests))))))))

(ert-deftest gptel-aside-keeps-snapshot-when-earlier-copy-is-unverified ()
  (dolist (case '(edited restored limited unknown))
    (gptel-aside-test--with-chat
      (let ((file (gptel-review-test--file 1)))
        (setq aside (gptel-agent-review-aside gptel-agent-review--queue file "First"))
        ;; A quotation in the answer is never a substitute for a user turn.
        (gptel-agent-workers-test--answer
         (car requests) (with-current-buffer aside
                          (save-excursion
                            (goto-char (point-min))
                            (search-forward "Review aside about")
                            (buffer-substring-no-properties (match-beginning 0) (point-max)))))
        (with-current-buffer aside
          (pcase case
            ('edited
             (goto-char (point-min))
             (search-forward "Proposed file:\nnew")
             (replace-match "Proposed file:\nxyz"))
            ('restored (remove-list-of-text-properties (point-min) (point-max)
                                                       '(gptel-aside-snapshot)))
            ('limited (setq-local gptel--num-messages-to-send 0))
            ('unknown
             ;; Also uses :messages, but is outside the recognized providers.
             (require 'gptel-ollama)
             (setq-local gptel-backend (gptel-make-ollama "aside-local" :models '(test))))))
        (gptel-agent-review-aside gptel-agent-review--queue file "Again")
        (let ((data (gptel-aside-test--data (car requests))))
          (should (string-search "Original file:\nold\n\n\nProposed file:\nnew\n\n\nQuestion: Again" data))
          (when (eq case 'limited) (should-not (string-search "Question: First" data))))))))

(ert-deftest gptel-aside-rechecks-snapshot-on-every-outgoing-request ()
  (gptel-aside-test--with-chat
    (with-temp-file "context.txt" (insert "ATTACHED-CONTEXT"))
    (setq-local gptel-use-context 'user
                gptel-context (list (list (expand-file-name "context.txt"))))
    (let ((file (gptel-review-test--file 1)))
      (setq aside (gptel-agent-review-aside gptel-agent-review--queue file "First"))
      (gptel-agent-workers-test--answer (car requests) "Answer")
      (gptel-agent-review-aside gptel-agent-review--queue file "Second")
      (let ((data (gptel-aside-test--data (car requests))))
        (should (string-search "Use the earlier" data))
        (should (string-search "ATTACHED-CONTEXT" data)))
      (gptel-agent-workers-test--answer (car requests) "Answer")
      ;; Remove the first turn.  The previously shortened question must
      ;; now carry both snapshots even for an ordinary typed follow-up.
      (with-current-buffer aside
        (goto-char (point-min))
        (search-forward "Question: First")
        (delete-region (point-min) (point))
        (goto-char (point-max))
        (insert "Third")
        (gptel-send))
      (let ((data (gptel-aside-test--data (car requests))))
        (should (string-search "Proposed file:\nnew\n\n\nQuestion: Second" data))
        (should-not (string-search "Use the earlier" data))))))

(ert-deftest gptel-aside-keeps-new-revisions-and-changed-snapshots ()
  (gptel-aside-test--with-chat
    (let ((file (copy-sequence (gptel-review-test--file 1))))
      (setq aside (gptel-agent-review-aside gptel-agent-review--queue file "First"))
      (gptel-agent-workers-test--answer (car requests) "Answer")
      (setf (plist-get file :revision) 2)
      (gptel-agent-review-aside gptel-agent-review--queue file "New revision")
      (gptel-agent-workers-test--answer (car requests) "Answer")
      (setf (plist-get file :after) "changed")
      (gptel-agent-review-aside gptel-agent-review--queue file "Changed")
      (let ((data (gptel-aside-test--data (car requests))))
        (should (string-search "Proposed file:\nnew\n\n\nQuestion: New revision" data))
        (should (string-search "Proposed file:\nchanged\n\nQuestion: Changed" data))
        (should-not (string-search "Use the earlier" data))))))

(ert-deftest gptel-aside-empty-busy-and-killed-buffers ()
  (gptel-aside-test--with-chat
    (gptel-review-test--in-queue
      (gptel-review-test--select 1)
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
        (call-interactively (key-binding (kbd "A")))))
    (should-not requests)
    (setq aside (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "Explain"))
    (should-error (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "Again") :type 'user-error)
    (should (= 1 (length requests)))
    (let ((aborted nil))
      (cl-letf (((symbol-function 'gptel-abort) (lambda (buffer) (setq aborted buffer))))
        (kill-buffer aside))
      (should (eq aside aborted)))
    (let ((new (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "")))
      (should (buffer-live-p new))
      (should-not (eq aside new)))
    (should-not outcomes)
    (should (eq 'pending (plist-get (gptel-review-test--file 1) :status)))))

(ert-deftest gptel-aside-inherits-dynamic-system-and-strips-provider-continuation ()
  (gptel-aside-test--with-chat
    (setq-local gptel-system-prompt (lambda () (list (concat "System for " (buffer-name))))
                gptel--request-params '(:previous_response_id "parent-only" :tool_choice "required"
                                        :parallel_tool_calls t :max_tool_calls 3
                                        :functions [(:name "parent_function")]
                                        :function_call "auto" :top_p 0.8))
    (let ((params (copy-tree gptel--request-params)))
      (setq aside (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "Explain"))
      (should (string-match-p (regexp-quote (concat "System for " (buffer-name owner)))
                              (gptel-aside-test--data (car requests))))
      (let ((data (plist-get (gptel-fsm-info (car requests)) :data)))
        (dolist (key '(:previous_response_id :tool_choice :parallel_tool_calls
                      :max_tool_calls :functions :function_call))
          (should-not (plist-member data key)))
        (should (equal (plist-get data :top_p) 0.8)))
      (should (equal params gptel--request-params)))))

(ert-deftest gptel-aside-preserves-completed-request-preset-and-project-context ()
  (gptel-aside-test--with-chat
    (with-temp-file "AGENTS.md" (insert "ROOT-INSTRUCTION"))
    (setq-local gptel-agent-use-project-instructions t
                gptel-prompt-transform-functions
                (list (lambda () (setq-local gptel-system-prompt "ONE-SHOT-SYSTEM"
                                              gptel-temperature 0.6))
                      #'gptel-agent-discussion--localize))
    (gptel-send)
    (gptel-agent-workers-test--answer (car requests) "Parent finished")
    (setq aside (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "Explain"))
    (let ((data (gptel-aside-test--data (car requests))))
      (should (string-match-p "ONE-SHOT-SYSTEM" data))
      (should (string-match-p "ROOT-INSTRUCTION" data)))
    (should (= 0.6 (buffer-local-value 'gptel-temperature aside)))
    (should (equal "Parent system instructions" gptel-system-prompt))))

(ert-deftest gptel-aside-keeps-tool-history-and-attached-context ()
  (gptel-aside-test--with-chat
    (with-temp-file "context.txt" (insert "ATTACHED-CONTEXT"))
    (setq-local gptel-use-context 'user
                gptel-context (list (list (expand-file-name "context.txt"))))
    (insert "\n\n")
    (gptel--parse-list-and-insert
     '((tool :name "Read" :id "read-1" :args (:file_path "one") :result "TOOL-HISTORY")))
    (setq aside (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "Explain"))
    (let ((data (gptel-aside-test--data (car requests))))
      (should (string-match-p "ATTACHED-CONTEXT" data))
      (should (string-match-p "TOOL-HISTORY" data)))
    (should-not (eq gptel-context (buffer-local-value 'gptel-context aside)))))

(ert-deftest gptel-aside-startup-failure-allows-retry-without-changing-review ()
  (gptel-aside-test--with-chat
    (let ((parent-text (buffer-string)))
      (cl-letf (((symbol-function 'gptel-curl-get-response)
                 (lambda (_) (error "Test transport startup failure"))))
        (should-error (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "Explain")))
      (setq aside (cdar (gptel-agent-review--queue-asides gptel-agent-review--queue)))
      (with-current-buffer aside (gptel-agent-review-aside-send))
      (gptel-agent-workers-test--answer (car requests) "Retry answer")
      (should (string-match-p "Retry answer" (with-current-buffer aside (buffer-string))))
      (should (equal parent-text (buffer-string)))
      (should-not outcomes)
      (should (eq 'pending (plist-get (gptel-review-test--file 1) :status))))))

(ert-deftest gptel-aside-does-not-submit-an-existing-draft ()
  (gptel-aside-test--with-chat
    (setq aside (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "Explain"))
    (gptel-agent-workers-test--answer (car requests) "Answer")
    (with-current-buffer aside (goto-char (point-max)) (insert "UNSENT-DRAFT"))
    (should-error (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "SECOND-QUESTION") :type 'user-error)
    (should (= 1 (length requests)))
    (should-not (string-match-p "SECOND-QUESTION" (with-current-buffer aside (buffer-string))))))

(ert-deftest gptel-aside-abort-stops-only-its-own-request ()
  (gptel-aside-test--with-chat
    (gptel-send)
    (let ((parent-fsm (car requests)) parent-aborted aside-aborted)
      (setq aside (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) "Explain"))
      (let* ((fsm (car requests))
             (gptel--request-alist
              (list (cons 'parent (cons parent-fsm (lambda () (setq parent-aborted t))))
                    (cons 'aside (cons fsm (lambda () (setq aside-aborted t)))))))
        (with-current-buffer aside (call-interactively (key-binding (kbd "C-c C-k"))))
        (should (eq 'ABRT (gptel-fsm-state fsm)))
        (should (eq 'WAIT (gptel-fsm-state parent-fsm)))
        (should aside-aborted)
        (should-not parent-aborted)))))

(ert-deftest gptel-aside-return-preserves-ediff-and-survives-finished-review ()
  (gptel-aside-test--with-chat
    (gptel-review-test--open 1)
    (setq aside (gptel-agent-review-aside gptel-agent-review--queue (gptel-review-test--file 1) ""))
    (cl-letf (((symbol-function 'quit-window) #'ignore))
      (with-current-buffer aside (call-interactively (key-binding (kbd "C-c C-r")))))
    (should (eq 'pending (plist-get (gptel-review-test--file 1) :status)))
    (gptel-edit-test--key "a")
    (gptel-review-test--in-queue (gptel-agent-review-done))
    (should (buffer-live-p aside))
    (with-current-buffer aside
      (should-error (gptel-agent-review-aside-return) :type 'user-error))
    (kill-buffer aside)))

(ert-deftest gptel-aside-side-window-leaves-ediff-visible ()
  (let ((display-side (symbol-function 'display-buffer-in-side-window))
        (display (symbol-function 'display-buffer)))
    (save-window-excursion
      (gptel-aside-test--with-chat
        (cl-letf (((symbol-function 'display-buffer-in-side-window) display-side)
                  ((symbol-function 'display-buffer) display))
          (gptel-review-test--open 1)
          (let* ((queue gptel-agent-review--queue)
                 (view (gptel-agent-review--queue-view queue)))
            (should (get-buffer-window (smv/gptel-ediff--view-proposed view)))
            (setq aside (gptel-agent-review-aside queue (gptel-review-test--file 1) ""))
            (should (eq 'bottom (window-parameter (get-buffer-window aside) 'window-side)))
            (should (get-buffer-window (smv/gptel-ediff--view-original view)))
            (should (get-buffer-window (smv/gptel-ediff--view-proposed view)))
            (with-current-buffer aside (gptel-agent-review-aside-return))
            (should (buffer-live-p aside))
            (should (gptel-agent-review--queue-view queue))
            (gptel-edit-test--key "Q")))))))

(ert-deftest gptel-aside-org-file-snapshots-do-not-override-chat-settings ()
  (require 'gptel-org)
  (gptel-aside-test--with-chat
    (let ((gptel-default-mode #'org-mode)
          (gptel-org-branching-context t)
          (file (copy-sequence (gptel-review-test--file 1))))
      (setf (plist-get file :after)
            "* Sample heading\n:PROPERTIES:\n:GPTEL_SYSTEM: FILE-PROPERTY\n:END:\nExample contents")
      (setq aside (gptel-agent-review-aside gptel-agent-review--queue file "Explain"))
      (let ((data (gptel-aside-test--data (car requests))))
        (dolist (text '("Initial parent question" "Earlier parent answer"
                        "Parent system instructions" "Sample heading" "Example contents"))
          (should (string-match-p text data))))
      (should (equal "Parent system instructions" (buffer-local-value 'gptel-system-prompt aside))))))

(provide 'gptel-agent-review-aside-test)
;;; gptel-agent-review-aside-test.el ends here
