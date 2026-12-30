;;; gptel-agent-canvas-approval-test.el --- Canvas chat confirmations -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-agent-draft-test)

(ert-deftest gptel-agent-canvas-approval-send-uses-destination-setting-at-call-time ()
  (gptel-agent-canvas-test--send
    (gptel-agent-canvas-enable)
    (let* ((chat (current-buffer))
           (app (gptel-agent-canvas--new-whiteboard gptel-agent-canvas--grant))
           (args '((message . "Review my selection") (confirm . :false)))
           prompts)
      ;; The HTTP callback can run in a buffer with the opposite setting.
      (setq-local gptel-confirm-tool-calls nil)
      (with-temp-buffer
        (setq-local gptel-confirm-tool-calls t)
        (should (alist-get 'submitted (gptel-canvas--call app "chat.send" args)))
        (should-error (gptel-canvas--call app "chat.send" args) :type 'user-error))
      (should (eq chat (plist-get (gptel-fsm-info fsm) :buffer)))
      (gptel-agent-workers-test--answer fsm "Reviewed")
      (let ((previous fsm))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (_) (push (current-buffer) prompts) nil)))
          (dolist (setting '(auto t))
            (setq-local gptel-confirm-tool-calls setting)
            (with-temp-buffer
              (setq-local gptel-confirm-tool-calls nil)
              (should-error (gptel-canvas--call app "chat.send" args) :type 'user-error))))
        (should (equal prompts (list chat chat)))
        (should (eq previous fsm))))))

(ert-deftest gptel-agent-canvas-approval-draft-skips-preview-only-when-disabled ()
  (gptel-agent-draft-test--with-board
    (let (displayed)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (push buffer displayed)))
                ((symbol-function 'yes-or-no-p)
                 (lambda (_) (ert-fail "Unexpected confirmation")))
                ((symbol-function 'gptel-send)
                 (lambda () (ert-fail "Draft started a request"))))
        (setq-local gptel-confirm-tool-calls nil)
        (should (alist-get 'drafted (gptel-agent-draft-from-canvas app args)))
        (should (equal displayed (list draft)))
        (with-current-buffer draft
          (should (string-search "Review these" (buffer-string))))
        (gptel-canvas-patch app '((updated . t)))
        (should-error (gptel-agent-draft-from-canvas app args) :type 'user-error)
        (should (= (length (buffer-local-value 'gptel-agent-draft--refs draft)) 1))))))

(ert-deftest gptel-agent-canvas-approval-managed-chat-independent-of-manager ()
  (let ((gptel-agent-canvas-enabled t)
        (gptel-agent-canvas-auto-save nil)
        (gptel-canvas--apps (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'gptel-canvas-available-p) #'always)
              ((symbol-function 'gptel-canvas-http-stop) #'ignore))
      (gptel-agent-discussion-test--with-chat
        (setq chat (gptel-agent-discussion-test--spawn fsm parent))
        (gptel-agent-workers-test--answer fsm "Manager done")
        (let ((child (gptel-agent-discussion--chat-buffer chat)) board)
          (with-current-buffer child
            (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "Ready")
            (gptel-agent-canvas-enable)
            (setq-local gptel-confirm-tool-calls nil)
            (setq board (gptel-agent-canvas--new-whiteboard gptel-agent-canvas--grant)))
          (with-current-buffer parent
            (setq-local gptel-confirm-tool-calls t)
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (_) (ert-fail "Inherited the manager's confirmation"))))
              (should (alist-get 'submitted
                                 (gptel-canvas--call board "chat.send" '((message . "Review")))))))
          (let ((turn (gptel-agent-discussion--chat-fsm chat)))
            (should (eq child (plist-get (gptel-fsm-info turn) :buffer)))
            (should (= 2 (gptel-agent-discussion--chat-turn chat)))
            (gptel-agent-workers-test--answer turn "Reviewed")))))))

(provide 'gptel-agent-canvas-approval-test)
;;; gptel-agent-canvas-approval-test.el ends here
