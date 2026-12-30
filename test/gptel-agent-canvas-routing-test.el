;;; gptel-agent-canvas-routing-test.el --- Pick a chat for a Canvas turn -*- lexical-binding: t; -*-

(require 'gptel-agent-canvas-test)
(require 'gptel-agent-draft)

(defun gptel-agent-canvas-routing-test--api (app method &rest fields)
  "Call METHOD with FIELDS as the connected host of APP."
  (gptel-canvas--api (gptel-canvas-id app) (gptel-canvas-secret app)
                     `((method . ,method) (version . ,(gptel-canvas-version app))
                       (client . "tab") ,@fields)))

(defun gptel-agent-canvas-routing-test--choose (app buffer)
  "Choose BUFFER in the host picker for APP and return its opaque target."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (_ choices &rest _)
               (should (test-completion (buffer-name buffer) choices))
               (buffer-name buffer))))
    (let* ((choice (gptel-agent-canvas-routing-test--api app "chooseChat"))
           (target (alist-get 'target choice)))
      (should (equal (alist-get 'label choice) (buffer-name buffer)))
      (should (and (stringp target) (not (member target (list "owner" (buffer-name buffer))))))
      target)))

(defun gptel-agent-canvas-routing-test--send (app target &optional spoof)
  "Send from APP to TARGET, with an optional SPOOF inside untrusted args."
  (gptel-agent-canvas-routing-test--api
   app "chat" '(name . "chat.send") (cons 'target target)
   `(args (message . "Review my selection") ,@(when spoof `((target . ,spoof))))))

(defun gptel-agent-canvas-routing-test--tool (fsm &rest args)
  "Run a synchronous Canvas tool call with ARGS and return its model result."
  (gptel-agent-workers-test--tool fsm "Canvas" args)
  (let* ((messages (plist-get (plist-get (gptel-fsm-info fsm) :data) :messages))
         (last (aref messages (1- (length messages)))))
    (should (equal (plist-get last :role) "tool"))
    (plist-get last :content)))

(ert-deftest gptel-agent-canvas-routing-standalone-grants-one-turn ()
  (ert-with-temp-directory gptel-canvas-directory
    (gptel-agent-canvas-test--send
      (setq-local gptel-confirm-tool-calls nil)
      (let* ((saved (gptel-canvas-create :title "Plan" :html "<p>Plan</p>"))
             (id (gptel-canvas-save saved))
             (chat (current-buffer))
             (poll '((client . "tab") (actions . [((name . "app.view") (description . "Read"))]))))
        (gptel-canvas-close saved)
        (let* ((app (gptel-canvas-restore id nil nil))
               (load (gptel-agent-canvas-routing-test--api app "load"))
               (target (gptel-agent-canvas-routing-test--choose app chat)))
          (should (eq (alist-get 'chatAvailable load) t))
          (should (equal (json-serialize (alist-get 'chat load)) "{}"))
          (should (assq 'chat load))
          (gptel-canvas--poll app poll)
          (with-temp-buffer
            (setq-local gptel-confirm-tool-calls t)
            (should (alist-get 'submitted (gptel-agent-canvas-routing-test--send app target))))
          (should (eq chat (plist-get (gptel-fsm-info fsm) :buffer)))
          (should (string-search "Review my selection" (buffer-string)))
          (should (string-search "app.view" (gptel-agent-canvas-routing-test--tool
                                             fsm :action "actions" :id id)))
          (gptel-agent-workers-test--tool fsm "Canvas" (list :action "invoke" :id id :name "app.view"))
          (let ((request (alist-get 'request (gptel-canvas--poll app poll))))
            (should (equal (alist-get 'name request) "app.view"))
            (gptel-agent-canvas-routing-test--api
             app "result" (cons 'id (alist-get 'id request)) '(result (selected . "item-42"))))
          (should (string-search "item-42" (gptel-agent-workers-test--data fsm)))
          (gptel-agent-canvas-routing-test--tool
           fsm :action "patch" :id id :revision 0 :data "{\"answer\":42}")
          (should (= (alist-get 'answer (gptel-canvas-state app)) 42))
          (gptel-agent-workers-test--answer fsm "Reviewed")
          (should-not (gptel-canvas-owner app))
          (should-not (gptel-agent-canvas--current))
          (should-not (member id gptel-agent-session--canvases))
          (goto-char (point-max))
          (insert "Unrelated follow-up")
          (gptel-send)
          (should-not (gptel-agent--find-builtin-tool "Canvas" (plist-get (gptel-fsm-info fsm) :tools)))
          (gptel-agent-workers-test--answer fsm "Done"))))))

(ert-deftest gptel-agent-canvas-routing-guest-isolated-from-both-chats ()
  (ert-with-temp-directory gptel-canvas-directory
    (gptel-agent-canvas-test--send
      (gptel-agent-canvas-enable)
      (let* ((guest (current-buffer))
             (grant (gptel-agent-canvas--current))
             (private (gptel-agent-canvas--new-whiteboard grant))
             prompts)
        (setq-local gptel-confirm-tool-calls t)
        (with-temp-buffer
          (setq-local gptel-mode t gptel-use-tools t gptel-confirm-tool-calls nil)
          (gptel-agent-canvas-enable)
          (let* ((owner (current-buffer))
                 (app (gptel-agent-canvas--new-whiteboard (gptel-agent-canvas--current)))
                 (id (gptel-canvas-id app))
                 (load (gptel-agent-canvas-routing-test--api app "load"))
                 (choice (alist-get 'chat load))
                 (target (gptel-agent-canvas-routing-test--choose app guest)))
            (should (equal "owner" (alist-get 'target choice)))
            (should (equal (buffer-name owner) (alist-get 'label choice)))
            (gptel-canvas-add-actions app '(("runner.secret" . ignore)))
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (_) (push (current-buffer) prompts) t)))
              (should (alist-get 'submitted
                                 (gptel-agent-canvas-routing-test--send app target "owner"))))
            (should (equal prompts (list guest)))
            (should (eq guest (plist-get (gptel-fsm-info fsm) :buffer)))
            (should (string-empty-p (buffer-string)))
            (with-current-buffer guest
              (setq-local gptel-confirm-tool-calls nil)
              (let ((apps (json-parse-string (gptel-agent-canvas-routing-test--tool fsm :action "list")
                                             :object-type 'alist)))
                (should (equal (mapcar (lambda (item) (alist-get 'id item)) apps) (list id))))
              (should-not (string-search "runner.secret" (gptel-agent-canvas-routing-test--tool
                                                          fsm :action "inspect" :id id)))
              (dolist (args `((:action "inspect" :id ,(gptel-canvas-id private))
                              (:action "invoke" :id ,id :name "runner.secret")
                              (:action "create" :title "Extra" :html "<p/>")
                              (:action "restore" :id ,id)
                              (:action "save" :id ,id)
                              (:action "update" :id ,id :version 1 :html "<p/>")))
                (should (string-prefix-p "Error:" (apply #'gptel-agent-canvas-routing-test--tool fsm args))))
              (gptel-agent-workers-test--answer fsm "Reviewed")
              (should (eq grant (gptel-agent-canvas--current)))
              (should (equal (gptel-agent-canvas--apps grant) (list private)))
              ;; A new request to the guest's own board uses its normal grant.
              (should (alist-get 'submitted (gptel-agent-canvas-routing-test--send private "owner")))
              (should (eq fsm (gptel-agent-canvas--grant-request grant)))
              (gptel-agent-workers-test--answer fsm "Done"))
            (should (eq owner (gptel-canvas-owner app)))
            (should (= 1 (gptel-canvas-version app)))
            (should-not (gptel-canvas-saved-file app))))))))

(ert-deftest gptel-agent-canvas-routing-standalone-to-managed-discussion ()
  (let ((gptel-agent-canvas-enabled t)
        (gptel-canvas--apps (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'gptel-canvas-available-p) #'always)
              ((symbol-function 'gptel-canvas-http-stop) #'ignore))
      (gptel-agent-discussion-test--with-chat
        (setq chat (gptel-agent-discussion-test--spawn fsm parent))
        (gptel-agent-workers-test--answer fsm "Manager done")
        (let ((child (gptel-agent-discussion--chat-buffer chat))
              (app (gptel-canvas-create :title "Plan" :html "<p>Plan</p>")))
          (with-current-buffer child
            (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "Ready")
            (setq-local gptel-confirm-tool-calls nil))
          (with-current-buffer parent
            (setq-local gptel-confirm-tool-calls t)
            (let ((target (gptel-agent-canvas-routing-test--choose app child)))
              (cl-letf (((symbol-function 'yes-or-no-p)
                         (lambda (_) (ert-fail "Unexpected manager prompt"))))
                (should (alist-get 'submitted
                                   (gptel-agent-canvas-routing-test--send app target)))))
            (should-not (string-search "Review my selection" (buffer-string))))
          (with-current-buffer child
            (let ((turn (gptel-agent-discussion--chat-fsm chat)))
              (should (eq child (plist-get (gptel-fsm-info turn) :buffer)))
              (should (string-search "Plan" (gptel-agent-canvas-routing-test--tool
                                             turn :action "inspect" :id (gptel-canvas-id app))))
              (gptel-agent-workers-test--answer turn "Reviewed")
              (should-not (gptel-agent-canvas--current))
              (should-not (gptel-canvas-owner app)))))))))

(ert-deftest gptel-agent-canvas-routing-rejects-forged-and-stale-choices ()
  (ert-with-temp-directory gptel-canvas-directory
    (gptel-agent-canvas-test--send
      (let* ((app (gptel-canvas-create :title "Plan" :html "<p/>"))
             (other (gptel-canvas-create :title "Other" :html "<p/>")))
        (gptel-canvas-save app)
        (gptel-canvas-save other)
        (let ((target (gptel-agent-canvas-routing-test--choose app (current-buffer))))
          (should-error (gptel-agent-canvas-routing-test--send app (buffer-name)) :type 'user-error)
          (should-error (gptel-agent-canvas-routing-test--send other target) :type 'user-error)
          (setq-local gptel-use-tools nil)
          (should-error (gptel-agent-canvas-routing-test--send app target) :type 'user-error)
          (setq-local gptel-use-tools t)
          (gptel-agent-canvas-disable)
          (should-error (gptel-agent-canvas-routing-test--send app target) :type 'user-error)
          (setq target (gptel-agent-canvas-routing-test--choose app (current-buffer)))
          (gptel-canvas-update app "<p>Changed</p>")
          (should-error (gptel-agent-canvas-routing-test--send app target) :type 'user-error)
          (should-not fsm)
          (should (string-empty-p (buffer-string))))))))

(ert-deftest gptel-agent-canvas-routing-standalone-draft-waits-for-send ()
  (save-window-excursion
    (gptel-agent-canvas-test--send
      (setq-local gptel-confirm-tool-calls nil)
      (let* ((chat (current-buffer))
             (app (gptel-canvas-whiteboard nil nil))
             (target (gptel-agent-canvas-routing-test--choose app chat))
             (draft (gptel-agent-draft--get chat)))
        (unwind-protect
            (progn
              (gptel-canvas-patch app '((marks . [((id . "a") (kind . "label") (text . "North"))
                                                   ((id . "b") (text . "Other"))])))
              (should (alist-get 'drafted
                                 (gptel-agent-canvas-routing-test--api
                                  app "chat" '(name . "chat.draft") (cons 'target target)
                                  '(args (ids . ["a"]) (revision . 1) (message . "Explain")))))
              (should-not fsm)
              (should (string-empty-p (buffer-string)))
              (with-current-buffer draft
                (should (string-search "North" (buffer-string)))
                (should-not (string-search "Other" (buffer-string)))
                (gptel-agent-draft-send))
              (should (eq chat (plist-get (gptel-fsm-info fsm) :buffer)))
              (should (string-search "North" (gptel-agent-canvas-routing-test--tool
                                               fsm :action "inspect" :id (gptel-canvas-id app))))
              (gptel-agent-workers-test--answer fsm "Done")
              (should-not (gptel-agent-canvas--current))
              (should-not (gptel-canvas-owner app)))
          (kill-buffer draft))))))

(ert-deftest gptel-agent-canvas-routing-keeps-preview-and-disabled-chat-isolated ()
  (gptel-agent-canvas-test--chat
    (let ((app (gptel-canvas-create :id "preview-demo" :title "Preview" :html "<p/>"))
          (plain (gptel-canvas-create :title "Standalone" :html "<p/>")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (ert-fail "Unexpected chat picker"))))
        (should-not (assq 'chat (gptel-agent-canvas-routing-test--api app "load")))
        (should-error (gptel-agent-canvas-routing-test--api app "chooseChat") :type 'user-error)
        (let ((gptel-agent-canvas-enabled nil))
          (should (eq :false (alist-get 'chatAvailable (gptel-agent-canvas-routing-test--api plain "load"))))
          (should-error (gptel-agent-canvas-routing-test--api plain "chooseChat") :type 'user-error))))))

(provide 'gptel-agent-canvas-routing-test)
;;; gptel-agent-canvas-routing-test.el ends here
