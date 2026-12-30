;;; gptel-agent-questions-test.el --- Asynchronous questions -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-agent-workers-test)

(cl-defmacro gptel-agent-questions-test--with-chat (&body body)
  "Run BODY with real request/tool dispatch, mocking only transport."
  (declare (indent 0))
  `(save-window-excursion
     (let* ((source (generate-new-buffer " *questions-test*"))
            (fsm (gptel-make-fsm :table gptel-send--transitions
                                 :handlers gptel-send--handlers))
            (gptel-post-response-functions nil)
            (gptel-post-request-hook nil)
            (gptel-pre-response-hook nil)
            (gptel-log-level nil)
            requests statuses)
       (unwind-protect
           (cl-letf (((symbol-function 'gptel--update-status)
                      (lambda (status &rest _) (push status statuses)))
                     ((symbol-function 'gptel-curl-get-response)
                      (lambda (request) (push request requests)))
                     ((symbol-function 'gptel--url-get-response)
                      (lambda (&rest _) (ert-fail "Unexpected URL transport"))))
             (with-current-buffer source
               (insert "User request\n")
               (setq-local gptel-backend
                           (or gptel-agent-workers-test--backend
                               (gptel-make-openai "questions-test" :key "unused"
                                                  :host "example.invalid" :stream t :models '(test)))
                           gptel-model 'test gptel-stream gptel-agent-workers-test--stream
                           gptel-use-curl t gptel-mode t gptel-use-tools t
                           gptel-confirm-tool-calls nil
                           gptel-pre-tool-call-functions nil gptel-post-tool-call-functions nil
                           gptel-tools (list (gptel-get-tool "AskUserQuestion")
                                             (gptel-make-tool
                                              :name "QuestionTestRead" :include t
                                              :description "Independent work" :args nil
                                              :function (lambda () "Independent work finished"))))
               (gptel-request "User request" :fsm fsm :buffer source :stream gptel-stream
                 :transforms '(gptel-agent--localize-agent-tool)))
             ,@body)
         (when (buffer-live-p source) (kill-buffer source))))))

(defun gptel-agent-questions-test--add (fsm &optional text)
  "Queue one question in FSM and return its overlay."
  (gptel-agent-workers-test--tool
   fsm "AskUserQuestion"
   (list :questions (vector (list :question (or text "Which color?")
                                  :choices [(:value "Blue") (:value "Red")]))))
  (gptel-agent--question-queue-overlay
   (plist-get (gptel-fsm-info fsm) :agent-questions)))

(ert-deftest gptel-agent-questions-display-below-owner-and-reuse ()
  (dolist (side '(right below))
    (gptel-agent-questions-test--with-chat
      (delete-other-windows)
      (let* ((gptel-agent-questions-display 'below)
             ;; Even settings favoring side-by-side popups must not split work.
             (split-height-threshold nil)
             (split-width-threshold 0)
             (display-buffer-alist '(("Questions:" display-buffer-pop-up-window)))
             (parent (selected-window))
             (other (split-window parent nil side))
             (other-buffer (window-buffer other))
             (other-edges (window-edges other))
             (window-combination-resize t))
        (set-window-buffer parent source)
        (select-window other)
        (let* ((ov (gptel-agent-questions-test--add fsm))
               (buffer (overlay-buffer ov))
               (questions (get-buffer-window buffer)))
          (should (window-live-p questions))
          (should (eq (selected-window) other))
          (should (eq (window-buffer parent) source))
          (should (= 3 (length (window-list))))
          (should (= (window-left-column parent) (window-left-column questions)))
          (should (= (window-total-width parent) (window-total-width questions)))
          (should (= (nth 3 (window-edges parent)) (nth 1 (window-edges questions))))
          (should (equal (window-edges other) other-edges))
          (gptel-agent-questions-test--add fsm "Another question")
          (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
          (should (eq questions (get-buffer-window buffer)))
          (should (= 3 (length (window-list))))
          (should (eq (selected-window) other))
          (with-current-buffer source (gptel-agent-questions))
          (should (eq (selected-window) questions))
          (with-selected-window questions
            (goto-char (overlay-start ov))
            (gptel-agent--ask-cancel))
          (should-not (buffer-live-p buffer))
          (should-not (window-live-p questions))
          (should (= 2 (length (window-list))))
          (should (eq (window-buffer parent) source))
          (should (eq (window-buffer other) other-buffer))
          (should (equal (window-edges other) other-edges)))))))

(ert-deftest gptel-agent-questions-display-same-window-and-small-owner ()
  (dolist (style '(same-window below))
    (gptel-agent-questions-test--with-chat
      (delete-other-windows)
      (let* ((gptel-agent-questions-display style)
             (parent (selected-window))
             (other (split-window-right))
             (other-buffer (window-buffer other))
             (other-edges (window-edges other))
             ;; Force the below policy to fall back without mocking display.
             (window-min-height (window-total-height parent)))
        (set-window-buffer parent source)
        (select-window other)
        (let* ((ov (gptel-agent-questions-test--add fsm))
               (buffer (overlay-buffer ov)))
          (should (eq (get-buffer-window buffer) parent))
          (should (eq (selected-window) other))
          (gptel-agent-questions-test--add fsm "Another question")
          (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
          (should (eq (get-buffer-window buffer) parent))
          (should (= 2 (length (window-list))))
          (funcall (overlay-get ov 'gptel-ask--callback) "Answers")
          (should-not (buffer-live-p buffer))
          (should (eq (window-buffer parent) source))
          (should (eq (selected-window) other))
          (should (eq (window-buffer other) other-buffer))
          (should (equal (window-edges other) other-edges)))))))

(ert-deftest gptel-agent-questions-hidden-owner-leaves-layout-alone ()
  (gptel-agent-questions-test--with-chat
    (delete-other-windows)
    (let* ((window (selected-window))
           (previous (window-buffer window))
           (ov (gptel-agent-questions-test--add fsm))
           (buffer (overlay-buffer ov)))
      (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
      (should-not (get-buffer-window buffer))
      (should (eq (window-buffer window) previous))
      (should (= 1 (length (window-list))))
      (with-current-buffer source (gptel-agent-questions))
      (should (eq (selected-window) window))
      (should (eq (window-buffer window) buffer))
      (should (= 1 (length (window-list))))
      (funcall (overlay-get ov 'gptel-ask--callback) "Answers")
      (should (eq (window-buffer window) previous)))))

(ert-deftest gptel-agent-questions-navigate-hidden-batches-without-answering ()
  (let ((gptel-agent--waiting-question-buffers (make-hash-table :test #'eq :weakness 'key)))
    (gptel-agent-questions-test--with-chat
      (delete-other-windows)
      (let* ((other (current-buffer))
             (first-ov (gptel-agent-questions-test--add fsm))
             (first (overlay-buffer first-ov)))
        (should-not (gptel-agent-waiting-question-buffers))
        (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
        (should (equal (gptel-agent-waiting-question-buffers) (list first)))
        (with-current-buffer other (gptel-agent-questions))
        (should (eq first (window-buffer)))
        (gptel-agent-questions-test--with-chat
          (let* ((second-ov (gptel-agent-questions-test--add fsm "Another request"))
                 (second (overlay-buffer second-ov)))
            (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
            (should (equal (gptel-agent-waiting-question-buffers) (list first second)))
            (with-current-buffer first
              (goto-char (overlay-start first-ov))
              (should (eq (key-binding (kbd "C-c ?")) #'gptel-agent-next-question))
              (gptel-agent-next-question))
            (should (eq second (window-buffer)))
            (with-current-buffer second (gptel-agent-next-question))
            (should (eq first (window-buffer)))
            (with-current-buffer first (gptel-agent-next-question t))
            (should (eq second (window-buffer)))
            (should (equal (overlay-get first-ov 'gptel-ask--answers) [nil]))
            (should (equal (overlay-get second-ov 'gptel-ask--answers) [nil]))
            (kill-buffer second)
            (should (equal (gptel-agent-waiting-question-buffers) (list first)))))
        (gptel-agent--ask-complete first-ov '("Blue"))
        (should (zerop (hash-table-count gptel-agent--waiting-question-buffers)))
        (should-error (gptel-agent-next-question) :type 'user-error)))))

(ert-deftest gptel-agent-questions-worker-displays-at-parent ()
  (gptel-agent-questions-test--with-chat
    (let ((owner (generate-new-buffer " *questions-owner*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (let ((parent (selected-window))
                  (other (split-window-right)))
              (set-window-buffer parent owner)
              (with-current-buffer owner
                (setq-local gptel-agent-questions-display 'same-window))
              (with-current-buffer source
                (setq-local gptel-agent--supervised-run
                            (gptel-agent--make-run :parent-buffer owner
                                                   :child-buffer source)))
              (select-window other)
              (let* ((ov (gptel-agent-questions-test--add fsm))
                     (buffer (overlay-buffer ov)))
                (should (eq (get-buffer-window buffer) parent))
                (should (eq (selected-window) other))
                (should (= 2 (length (window-list))))
                (gptel-abort source)
                (should-not (buffer-live-p buffer))
                (should (eq (window-buffer parent) owner)))))
        (kill-buffer owner)))))

(ert-deftest gptel-agent-questions-add-work-add-wait-submit ()
  (dolist (backend (list (gptel-make-openai "q-openai" :key "unused" :models '(test) :stream t)
                         (gptel-make-openai-responses "q-responses" :key "unused" :models '(test) :stream t)
                         (gptel-make-anthropic "q-anthropic" :key "unused" :models '(test) :stream t)
                         (gptel-make-gemini "q-gemini" :key "unused" :models '(test) :stream t)))
    (dolist (stream '(nil t))
      (let ((gptel-agent-workers-test--backend backend)
            (gptel-agent-workers-test--stream stream))
        (gptel-agent-questions-test--with-chat
          (let* ((window (selected-window))
                 (ov (gptel-agent-questions-test--add fsm))
                 (buffer (overlay-buffer ov)))
            (should (eq window (selected-window)))
            (should-not (eq buffer source))
            (should (eq (gptel-fsm-state fsm) 'WAIT))
            (should (= 2 (length requests)))
            (with-current-buffer buffer
              (goto-char (overlay-start ov))
              (gptel-agent--ask-select-choice 1)
              (gptel-agent--ask-confirm-choice)
              (gptel-agent--ask-submit))
            ;; Saving and attempting submission while collecting do not wake it.
            (should (= 2 (length requests)))
            (should (overlay-buffer ov))
            (gptel-agent-workers-test--tool fsm "QuestionTestRead" nil)
            (should (= 3 (length requests)))
            (should (eq ov (gptel-agent-questions-test--add fsm "Which accent?")))
            (should (= 4 (length requests)))
            (should (equal (overlay-get ov 'gptel-ask--answers) ["Red" nil]))
            (should (equal (overlay-get ov 'gptel-ask--selections) [1 0]))
            (should (= 0 (overlay-get ov 'gptel-ask--index)))
            ;; UI text never enters the streaming conversation or its payload.
            (should-not (with-current-buffer source
                          (string-match-p "AGENT ASKS" (buffer-string))))
            (should-not (string-match-p "AGENT ASKS" (gptel-agent-workers-test--data fsm)))
            (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
            (should (eq (gptel-fsm-state fsm) 'TOOL))
            (should (= 4 (length requests)))
            (let ((call (car (plist-get (gptel-fsm-info fsm) :tool-use)))
                  (late-callback (overlay-get ov 'gptel-ask--callback)))
              (with-current-buffer buffer
                (goto-char (overlay-start ov))
                (gptel-agent--ask-submit)
                (should (= 1 (overlay-get ov 'gptel-ask--index)))
                (should-not (plist-get call :result))
                (gptel-agent--ask-confirm-choice)
                (should-not (plist-get call :result))
                (gptel-agent--ask-submit))
              (should (equal (plist-get call :result)
                             "Q1: Which color?\nR1: Red\n\nQ2: Which accent?\nR2: Blue"))
              (should (eq (gptel-fsm-state fsm) 'WAIT))
              (should (= 5 (length requests)))
              (funcall late-callback "Stale answer")
              (should (= 5 (length requests)))
              (should-not (buffer-live-p buffer))
              (should-not (plist-get (gptel-fsm-info fsm) :agent-questions))
              (should-not (buffer-local-value 'gptel-agent--question-queues source)))))))))

(ert-deftest gptel-agent-questions-custom-answer-survives-add-during-minibuffer ()
  (gptel-agent-questions-test--with-chat
    (let ((ov (gptel-agent-questions-test--add fsm)))
      (with-current-buffer (overlay-buffer ov)
        (goto-char (overlay-start ov))
        (gptel-agent--ask-select-choice 2)
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _)
                     (gptel-agent-questions-test--add fsm "Another question")
                     "My custom color")))
          (gptel-agent--ask-confirm-choice)))
      (should (equal (overlay-get ov 'gptel-ask--answers) ["My custom color" nil]))
      (should (equal (overlay-get ov 'gptel-ask--custom-responses) ["My custom color" nil]))
      (should (= 1 (overlay-get ov 'gptel-ask--index))))))

(ert-deftest gptel-agent-questions-allow-revising-saved-answers ()
  (gptel-agent-questions-test--with-chat
    (gptel-agent-workers-test--tool
     fsm "AskUserQuestion"
     '(:questions [(:question "Pick a color" :choices [(:value "Red") (:value "Blue")])
                   (:question "Enable notifications?" :choices [(:value "Yes") (:value "No")])]))
    (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
    (let* ((queue (plist-get (gptel-fsm-info fsm) :agent-questions))
           (ov (gptel-agent--question-queue-overlay queue))
           (call (car (plist-get (gptel-fsm-info fsm) :tool-use))))
      (with-current-buffer (overlay-buffer ov)
        (goto-char (overlay-start ov))
        (should (eq (key-binding (kbd "M-p")) #'gptel-agent--ask-previous-question))
        (should (zerop (overlay-get ov 'gptel-ask--index)))
        (gptel-agent--ask-confirm-choice)
        (should (= (overlay-get ov 'gptel-ask--index) 1))
        (gptel-agent--ask-select-choice 1)
        (gptel-agent--ask-confirm-choice)
        (should-not (plist-get call :result))
        (should (equal (overlay-get ov 'gptel-ask--answers) ["Red" "No"]))
        (gptel-agent--ask-previous-question)
        (should (zerop (overlay-get ov 'gptel-ask--index)))
        (gptel-agent--ask-next-choice)
        (should (equal (overlay-get ov 'gptel-ask--answers) [nil "No"]))
        (gptel-agent--ask-confirm-choice)
        (should (= (overlay-get ov 'gptel-ask--index) 1))
        (should (equal (overlay-get ov 'gptel-ask--answers) ["Blue" "No"]))
        (gptel-agent--ask-submit))
      (should (equal (plist-get call :result)
                     "Q1: Pick a color\nR1: Blue\n\nQ2: Enable notifications?\nR2: No"))
      (should-not (overlay-buffer ov)))))

(ert-deftest gptel-agent-questions-render-only-true-recommendations ()
  (gptel-agent-questions-test--with-chat
    (let ((questions [(:question "Which?" :choices [(:value "Red" :recommended :false)
                                                     (:value "Blue" :recommended :json-false)
                                                     (:value "Green" :recommended t)])]))
      (gptel-agent--ask-dispatch #'ignore fsm questions "add")
      (let* ((queue (plist-get (gptel-fsm-info fsm) :agent-questions))
             (ov (gptel-agent--question-queue-overlay queue)))
        (with-current-buffer (overlay-buffer ov)
          (should (= (how-many "RECOMMENDED" (point-min) (point-max)) 1))
          (should (string-search "Green [RECOMMENDED]" (buffer-string))))))))

(ert-deftest gptel-agent-questions-empty-custom-answer-does-not-submit ()
  (gptel-agent-questions-test--with-chat
    (let ((ov (gptel-agent-questions-test--add fsm)))
      (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
      (with-current-buffer (overlay-buffer ov)
        (goto-char (overlay-start ov))
        (gptel-agent--ask-prev-choice)
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) " \t ")))
          (gptel-agent--ask-confirm-choice))
        (gptel-agent--ask-submit)
        (should (equal (overlay-get ov 'gptel-ask--answers) [nil]))
        (should (eq (gptel-fsm-state fsm) 'TOOL))
        (gptel-agent--ask-next-choice)
        (gptel-agent--ask-confirm-choice)
        (gptel-agent--ask-submit))
      (should (eq (gptel-fsm-state fsm) 'WAIT)))))

(ert-deftest gptel-agent-questions-add-assigns-numbers-despite-backend-fields ()
  ;; Responses decodes null inside serialized arguments as nil.  Anthropic
  ;; supplies a parsed input object, where the same JSON null is :null.
  (dolist (backend (list (gptel-make-openai-responses "q-number-responses"
                                                      :key "unused" :models '(test))
                         (gptel-make-anthropic "q-number-anthropic"
                                               :key "unused" :models '(test))))
    (let ((gptel-agent-workers-test--backend backend))
      (gptel-agent-questions-test--with-chat
        (gptel-agent-workers-test--tool
         fsm "AskUserQuestion"
         '(:questions [(:question_number 9 :question "First?" :choices [(:value "Blue")])]))
        (should (string-match-p "added: 1" (gptel-agent-workers-test--data fsm)))
        (let ((ov (gptel-agent--question-queue-overlay
                   (plist-get (gptel-fsm-info fsm) :agent-questions))))
          (with-current-buffer (overlay-buffer ov)
            (goto-char (overlay-start ov))
            (gptel-agent--ask-confirm-choice))
          ;; Even a number matching a saved question must append on add.
          (gptel-agent-workers-test--tool
           fsm "AskUserQuestion"
           '(:action "add"
             :questions [(:question "Second?" :question_number :null
                          :choices [(:value "Green")])
                         (:question "Third?" :question_number 1
                          :choices [(:value "Black")])]))
          (should (string-match-p "added: 2, 3" (gptel-agent-workers-test--data fsm)))
          (should (equal (overlay-get ov 'gptel-ask--answers) ["Blue" nil nil]))
          (gptel-agent-workers-test--tool
           fsm "AskUserQuestion"
           '(:action "update" :questions [(:question_number 3 :question "Last?"
                                          :choices [(:value "White")])]))
          (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
          (let ((call (car (plist-get (gptel-fsm-info fsm) :tool-use))))
            (with-current-buffer (overlay-buffer ov)
              (goto-char (overlay-start ov))
              (gptel-agent--ask-submit)
              (gptel-agent--ask-confirm-choice)
              (gptel-agent--ask-confirm-choice)
              (gptel-agent--ask-submit))
            (should (equal (plist-get call :result)
                           "Q1: First?\nR1: Blue\n\nQ2: Second?\nR2: Green\n\nQ3: Last?\nR3: White"))))))))

(ert-deftest gptel-agent-questions-update-reopens-only-changed-questions ()
  (gptel-agent-questions-test--with-chat
    (gptel-agent-workers-test--tool
     fsm "AskUserQuestion"
     '(:questions [(:question "Color?")
                   (:question "Finish?" :choices [(:value "Glossy") (:value "Matte")])]))
    (should (string-match-p "added: 1, 2" (gptel-agent-workers-test--data fsm)))
    (let* ((ov (gptel-agent-questions-test--add fsm "Accent?"))
           (buffer (overlay-buffer ov)))
      (should (string-match-p "added: 3" (gptel-agent-workers-test--data fsm)))
      (with-current-buffer buffer
        (goto-char (overlay-start ov))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Teal")))
          (gptel-agent--ask-confirm-choice))
        (gptel-agent--ask-select-choice 1)
        (gptel-agent--ask-confirm-choice)
        (gptel-agent--ask-select-choice 1)
        (gptel-agent--ask-confirm-choice)
        (gptel-agent--ask-goto-question ov 0))
      (should (equal (overlay-get ov 'gptel-ask--answers) ["Teal" "Matte" "Red"]))
      (gptel-agent-workers-test--tool
       fsm "AskUserQuestion"
       '(:action "update"
         :questions [(:question_number 3 :question "Trim?")
                     (:question_number 1 :question "Color?"
                      :choices [(:value "Gold" :description "Metallic")])]))
      (should (eq (gptel-fsm-state fsm) 'WAIT))
      (should (equal (overlay-get ov 'gptel-ask--answers) [nil "Matte" nil]))
      (should (equal (overlay-get ov 'gptel-ask--custom-responses) [nil nil nil]))
      (should (equal (overlay-get ov 'gptel-ask--selections) [0 1 0]))
      (with-current-buffer buffer
        (should (string-match-p "Answered 1/3 • Not saved" (buffer-string)))
        (should (string-match-p "Gold" (buffer-string)))
        (gptel-agent--ask-confirm-choice)
        (should (string-match-p "Answered 2/3 • Current answer saved" (buffer-string))))
      ;; Retrying an identical update after the user answered keeps the answer.
      (gptel-agent-workers-test--tool
       fsm "AskUserQuestion"
       '(:action "update" :questions [(:question_number 1 :question "Color?"
                                      :choices [(:description "Metallic" :value "Gold")])]))
      (should (equal (overlay-get ov 'gptel-ask--answers) ["Gold" "Matte" nil]))
      (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
      (let ((call (car (plist-get (gptel-fsm-info fsm) :tool-use))))
        (with-current-buffer buffer
          (gptel-agent--ask-submit)
          (should (= 2 (overlay-get ov 'gptel-ask--index)))
          (should-not (plist-get call :result))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Ivory")))
            (gptel-agent--ask-confirm-choice))
          (gptel-agent--ask-submit))
        (should (equal (plist-get call :result)
                       "Q1: Color?\nR1: Gold\n\nQ2: Finish?\nR2: Matte\n\nQ3: Trim?\nR3: Ivory"))))))

(ert-deftest gptel-agent-questions-update-during-custom-answer ()
  (dolist (target '(1 2))
    (gptel-agent-questions-test--with-chat
      (let ((ov (gptel-agent-questions-test--add fsm)))
        (gptel-agent-questions-test--add fsm "Another question")
        (with-current-buffer (overlay-buffer ov)
          (goto-char (overlay-start ov))
          (gptel-agent--ask-select-choice 2)
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _)
                       (gptel-agent-workers-test--tool
                        fsm "AskUserQuestion"
                        (list :action "update"
                              :questions (vector (list :question_number target
                                                       :question "Revised question"))))
                       "My custom color")))
            (gptel-agent--ask-confirm-choice)))
        (if (= target 1)
            (progn
              (should (equal (overlay-get ov 'gptel-ask--answers) [nil nil]))
              (should (equal (overlay-get ov 'gptel-ask--custom-responses) [nil nil]))
              (should (equal (overlay-get ov 'gptel-ask--selections) [0 0]))
              (should (= 0 (overlay-get ov 'gptel-ask--index))))
          (should (equal (overlay-get ov 'gptel-ask--answers) ["My custom color" nil]))
          (should (equal (overlay-get ov 'gptel-ask--custom-responses) ["My custom color" nil]))
          (should (= 1 (overlay-get ov 'gptel-ask--index))))))))

(ert-deftest gptel-agent-questions-cancel-before-or-after-wait ()
  (dolist (waiting '(nil t))
    (dolist (kill-ui '(nil t))
      (gptel-agent-questions-test--with-chat
        (let ((ov (gptel-agent-questions-test--add fsm)))
          (when waiting
            (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait")))
          (let ((call (and waiting (car (plist-get (gptel-fsm-info fsm) :tool-use)))))
            (with-current-buffer (overlay-buffer ov)
              (if kill-ui (kill-buffer (current-buffer))
                (goto-char (overlay-start ov))
                (gptel-agent--ask-cancel)))
            (unless waiting
              (should (= 2 (length requests)))
              (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait")))
            (when call (should (equal (plist-get call :result) "User cancelled interaction.")))
            (should (= 3 (length requests)))
            (should (string-match-p "User cancelled interaction" (gptel-agent-workers-test--data fsm)))
            (should-not (plist-get (gptel-fsm-info fsm) :agent-questions))
            ;; Subsequent questions form a fresh queue in the same turn.
            (let ((new (gptel-agent-questions-test--add fsm "Fresh question")))
              (should-not (eq new ov))
              (should (= 1 (length (overlay-get new 'gptel-ask--questions)))))))))))

(ert-deftest gptel-agent-questions-early-final-waits-and-resumes-with-answers ()
  (dolist (backend (list (gptel-make-openai "q-final-openai" :key "unused" :models '(test) :stream t)
                        (gptel-make-openai-responses "q-final-responses" :key "unused" :models '(test) :stream t)
                        (gptel-make-anthropic "q-final-anthropic" :key "unused" :models '(test) :stream t)
                        (gptel-make-gemini "q-final-gemini" :key "unused" :models '(test) :stream t)))
    (dolist (stream '(nil t))
      (let ((gptel-agent-workers-test--backend backend)
            (gptel-agent-workers-test--stream stream)
            (gptel-prompt-prefix-alist '((fundamental-mode . "USER> "))))
        (gptel-agent-questions-test--with-chat
          (let* ((ov (gptel-agent-questions-test--add fsm))
                 (ui (overlay-buffer ov))
                 (gate (gptel-agent--workers-for fsm)))
            (with-current-buffer ui
              (goto-char (overlay-start ov))
              (gptel-agent--ask-select-choice 1)
              (gptel-agent--ask-confirm-choice))
            (gptel-agent-workers-test--tool fsm "QuestionTestRead" nil)
            (gptel-agent-questions-test--add fsm "Which accent?")
            (gptel-agent-workers-test--answer fsm "PREMATURE-FINAL" stream)
            (should (eq (gptel-fsm-state fsm) 'AGQA))
            (should (buffer-live-p ui))
            (should (equal (overlay-get ov 'gptel-ask--answers) ["Red" nil]))
            (should-not (gptel-agent--workers-closed gate))
            (should-not (member " Ready" statuses))
            (should (member " Waiting for answers" statuses))
            (should-not (with-current-buffer source
                          (string-match-p "USER> " (buffer-string))))
            (should (= 4 (length requests)))
            ;; Other inbox activity must not bypass the question wait.
            (setf (gptel-agent--workers-steering gate) '("STEERING-WHILE-WAITING"))
            (gptel-agent-workers-test--wake fsm)
            (should (= 4 (length requests)))
            (let ((late (overlay-get ov 'gptel-ask--callback)))
              (with-current-buffer ui
                (goto-char (overlay-start ov))
                (gptel-agent--ask-submit)
                (should (= 1 (overlay-get ov 'gptel-ask--index)))
                (gptel-agent--ask-confirm-choice)
                (gptel-agent--ask-submit))
              (should-not (buffer-live-p ui))
              (should-not (plist-get (gptel-fsm-info fsm) :agent-questions))
              ;; Resume only after the UI callback has unwound.
              (should (= 4 (length requests)))
              (gptel-agent-workers-test--wake fsm)
              (should (eq (gptel-fsm-state fsm) 'WAIT))
              (should (= 5 (length requests)))
              (let ((data (gptel-agent-workers-test--data fsm)))
                (dolist (text '("PREMATURE-FINAL" "R1: Red" "R2: Blue"
                                "STEERING-WHILE-WAITING"))
                  (should (= 1 (gptel-agent-workers-test--count text data)))))
              (should-not (plist-get (gptel-fsm-info fsm) :agent-question-result))
              (with-current-buffer source
                (save-excursion
                  (goto-char (point-min))
                  (search-forward "R1: Red")
                  (should-not (get-text-property (1- (point)) 'gptel))))
              (funcall late "STALE-ANSWER")
              (gptel-agent-workers-test--wake fsm)
              (should (= 5 (length requests)))
              (should-not (string-match-p "STALE-ANSWER" (gptel-agent-workers-test--data fsm))))
            (gptel-agent-workers-test--answer fsm "FINAL-AFTER-ANSWERS" stream)
            (should (eq (gptel-fsm-state fsm) 'DONE))
            (should (member " Ready" statuses))
            (should (= 1 (with-current-buffer source
                           (gptel-agent-workers-test--count "USER> " (buffer-string)))))
            (with-current-buffer source
              (goto-char (point-max))
              (let ((next-prompt (prin1-to-string (gptel--create-prompt))))
                (should (= 1 (gptel-agent-workers-test--count "R1: Red" next-prompt)))
                (should (= 1 (gptel-agent-workers-test--count "R2: Blue" next-prompt)))))))))))

(ert-deftest gptel-agent-questions-early-final-collects-cancellation ()
  (dolist (before-final '(nil t))
    (dolist (kill-ui '(nil t))
      (gptel-agent-questions-test--with-chat
        (let* ((ov (gptel-agent-questions-test--add fsm))
               (ui (overlay-buffer ov)))
          (unless before-final
            (gptel-agent-workers-test--answer fsm "Premature answer"))
          (with-current-buffer ui
            (if kill-ui (kill-buffer ui)
              (goto-char (overlay-start ov))
              (gptel-agent--ask-cancel)))
          (when before-final
            (gptel-agent-workers-test--answer fsm "Premature answer"))
          (should-not (eq (gptel-fsm-state fsm) 'DONE))
          (should (= 2 (length requests)))
          (gptel-agent-workers-test--wake fsm)
          (should (= 3 (length requests)))
          (should (eq (gptel-fsm-state fsm) 'WAIT))
          (should-not (plist-get (gptel-fsm-info fsm) :agent-questions))
          (should (string-match-p "User cancelled interaction"
                                  (gptel-agent-workers-test--data fsm)))
          (gptel-agent-workers-test--answer fsm "Acknowledged cancellation")
          (should (eq (gptel-fsm-state fsm) 'DONE)))))))

(ert-deftest gptel-agent-questions-repeated-done-preserves-existing-wait ()
  (dolist (explicit '(nil t))
    (gptel-agent-questions-test--with-chat
      (let* ((ov (gptel-agent-questions-test--add fsm))
             (queue (plist-get (gptel-fsm-info fsm) :agent-questions)))
        (if explicit
            (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
          (gptel-agent-workers-test--answer fsm "Premature answer"))
        (let ((waiter (gptel-agent--question-queue-callback queue)))
          (gptel--fsm-transition fsm 'DONE)
          (should (eq (gptel-fsm-state fsm) (if explicit 'TOOL 'AGQA)))
          (should (eq waiter (gptel-agent--question-queue-callback queue)))
          (should (overlay-buffer ov))
          (funcall (overlay-get ov 'gptel-ask--callback) "ANSWER-ONCE")
          (gptel-agent-workers-test--wake fsm)
          (should (eq (gptel-fsm-state fsm) 'WAIT))
          (should (= 3 (length requests)))
          (should (= 1 (gptel-agent-workers-test--count
                        "ANSWER-ONCE" (gptel-agent-workers-test--data fsm)))))))))

(ert-deftest gptel-agent-questions-worker-early-final-keeps-parent-open ()
  (gptel-agent-workers-test--with-chat
    (with-current-buffer parent
      (setq-local gptel-agent-preset '(:tools ("AskUserQuestion"))))
    (let* ((run (gptel-agent-workers-test--launch fsm))
           (child (gptel-agent--run-fsm run))
           (ov (gptel-agent-questions-test--add child)))
      (gptel-agent-workers-test--answer child "WORKER-PREMATURE-FINAL")
      (should (eq (gptel-agent--run-state run) 'waiting-for-question))
      (gptel-agent-workers-test--answer fsm "Parent needs worker answers")
      (should (eq (gptel-fsm-state fsm) 'AGWT))
      (funcall (overlay-get ov 'gptel-ask--callback) "WORKER-USER-ANSWER")
      (gptel-agent-workers-test--wake child)
      (should (string-match-p "WORKER-USER-ANSWER"
                              (gptel-agent-workers-test--data child)))
      (gptel-agent-workers-test--wake fsm)
      (should (eq (gptel-fsm-state fsm) 'AGWT))
      (gptel-agent-workers-test--answer child "WORKER-FINAL-AFTER-ANSWERS")
      (should (eq (gptel-agent--run-state run) 'completed))
      (gptel-agent-workers-test--wake fsm)
      (should (eq (gptel-fsm-state fsm) 'WAIT))
      (let ((data (gptel-agent-workers-test--data fsm)))
        (should (string-match-p "WORKER-FINAL-AFTER-ANSWERS" data))
        (should-not (string-match-p "WORKER-PREMATURE-FINAL" data))))))

(ert-deftest gptel-agent-questions-terminal-cleanup-rejects-late-answers ()
  (dolist (outcome '(abort error kill))
    (dolist (waiting '(nil explicit automatic submitted))
      (gptel-agent-questions-test--with-chat
        (let* ((ov (gptel-agent-questions-test--add fsm))
               (buffer (overlay-buffer ov))
               (callback (overlay-get ov 'gptel-ask--callback)))
          (pcase waiting
            ('explicit
             (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait")))
            ((or 'automatic 'submitted)
             (gptel-agent-workers-test--answer fsm "Premature answer")
             (when (eq waiting 'submitted) (funcall callback "Submitted before abort"))))
          (pcase outcome
            ('abort (gptel-abort source))
            ('error
             (setf (plist-get (gptel-fsm-info fsm) :error) "test failure")
             (gptel--fsm-transition fsm 'ERRS))
            ('kill (kill-buffer source)))
          (should-not (buffer-live-p buffer))
          (should-not (plist-get (gptel-fsm-info fsm) :agent-questions))
          (let ((count (length requests)))
            (funcall callback "Late answer")
            (gptel-agent-workers-test--wake fsm)
            (should-not (plist-get (gptel-fsm-info fsm) :agent-question-result))
            (should (= count (length requests)))))))))

(ert-deftest gptel-agent-questions-conversations-and-workers-are-isolated ()
  (gptel-agent-questions-test--with-chat
    (let ((parent source)
          (parent-ov (gptel-agent-questions-test--add fsm)))
      (gptel-agent-questions-test--with-chat
        (let ((other-ov (gptel-agent-questions-test--add fsm)))
          (should-not (eq other-ov parent-ov))
          (should (= 1 (length (buffer-local-value 'gptel-agent--question-queues parent))))))
      (gptel-agent-questions-test--with-chat
        (with-current-buffer source
          (setq-local gptel-agent--supervised-run
                      (gptel-agent--make-run :parent-buffer parent :child-buffer source)))
        (let ((child-ov (gptel-agent-questions-test--add fsm)))
          (should-not (eq child-ov parent-ov))
          (should (= 2 (length (buffer-local-value 'gptel-agent--question-queues parent)))))))))

(ert-deftest gptel-agent-questions-empty-invalid-and-concurrent-operations ()
  (gptel-agent-questions-test--with-chat
    (let ((dispatch (gptel-tool-function
                     (cl-find "AskUserQuestion" (plist-get (gptel-fsm-info fsm) :tools)
                              :key #'gptel-tool-name :test #'equal))) result)
      (funcall dispatch (lambda (value) (setq result value)) nil "wait")
      (should (string-match-p "status: empty" result))
      (dolist (args '((nil "add") ([] "add") ([(:question "")] "add")
                      ([(:question "Bad choices" :choices [(:value 7)])] "add")
                      ([(:question "Blank" :choices [(:value "  ")])] "add")
                      (nil "unknown")
                      ([(:question_number 1 :question "Missing queue")] "update")))
        (apply dispatch (lambda (value) (setq result value)) args)
        (should (string-prefix-p "Error:" result))
        (should-not (plist-get (gptel-fsm-info fsm) :agent-questions)))
      (let ((ov (gptel-agent-questions-test--add fsm)))
        (funcall dispatch (lambda (value) (setq result value)) [(:question "Unqueued")] "wait")
        (should (string-prefix-p "Error:" result))
        (gptel-agent-workers-test--tool fsm "AskUserQuestion" '(:action "wait"))
        (dolist (args '((nil "wait") ([(:question "Too late")] "add")
                        ([(:question_number 1 :question "Too late")] "update")))
          (apply dispatch (lambda (value) (setq result value)) args)
          (should (string-prefix-p "Error:" result)))
        (should (eq (gptel-fsm-state fsm) 'TOOL))
        (should (= 1 (length (overlay-get ov 'gptel-ask--questions))))))))

(ert-deftest gptel-agent-questions-update-validates-whole-batch ()
  (gptel-agent-questions-test--with-chat
    (let* ((ov (gptel-agent-questions-test--add fsm))
           (dispatch (gptel-tool-function
                      (cl-find "AskUserQuestion" (plist-get (gptel-fsm-info fsm) :tools)
                               :key #'gptel-tool-name :test #'equal)))
           (replacement '(:question_number 1 :question "Replacement?"))
           result)
      (gptel-agent-questions-test--add fsm "Second?")
      (with-current-buffer (overlay-buffer ov)
        (goto-char (overlay-start ov))
        (gptel-agent--ask-confirm-choice))
      (dolist (invalid '((:question "Missing number")
                         (:question_number 1 :question "Duplicate number")
                         (:question_number 0 :question "Zero")
                         (:question_number 3 :question "Out of range")
                         (:question_number "2" :question "Not an integer")
                         (:question_number 2 :question " ")
                         (:question_number 2 :question "Bad" :choices [(:value 7)])))
        (funcall dispatch (lambda (value) (setq result value))
                 (vector replacement invalid) "update")
        (should (string-prefix-p "Error:" result))
        (should (equal (mapcar (lambda (item) (plist-get item :question))
                               (overlay-get ov 'gptel-ask--questions))
                       '("Which color?" "Second?")))
        (should (equal (overlay-get ov 'gptel-ask--answers) ["Blue" nil])))
      (with-current-buffer (overlay-buffer ov)
        (goto-char (overlay-start ov))
        (gptel-agent--ask-cancel))
      (funcall dispatch (lambda (value) (setq result value)) (vector replacement) "update")
      (should (string-match-p "cancel" result))
      (funcall dispatch (lambda (value) (setq result value)) nil "wait")
      (should (equal result "User cancelled interaction."))
      (should-not (plist-get (gptel-fsm-info fsm) :agent-questions)))))

(provide 'gptel-agent-questions-test)
;;; gptel-agent-questions-test.el ends here
