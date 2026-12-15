;;; gptel-agent-worker-cancellation-test.el --- Cancel parked tools -*- lexical-binding: t; -*-

(require 'gptel-agent-workers-test)

(ert-deftest gptel-agent-worker-cancellation-ignores-late-tool-results ()
  (dolist (background '(nil t))
    (gptel-agent-workers-test--with-chat
      (gptel-agent-workers-test--tool
       fsm "Agent" (list :subagent_type "researcher" :description "Inspect" :prompt "Check"
                         :background (or background :json-false)))
      (let* ((run (car (hash-table-values gptel-agent--runs)))
             (child (gptel-agent--run-fsm run))
             (buffer (gptel-agent--run-child-buffer run))
             (name (buffer-name buffer))
             closing-name)
        (when background
          (gptel-agent-workers-test--tool fsm "AgentControl" '(:action "wait")))
        (gptel-agent-workers-test--tool child "WorkerTestTool" nil)
        (should (eq (gptel-fsm-state child) 'TOOL))
        (with-current-buffer buffer
          (add-hook 'kill-buffer-hook (lambda () (setq closing-name (buffer-name))) 90 t))
        (setq requests nil)
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (should (kill-buffer buffer)))
        (gptel-agent-workers-test--wake fsm)
        (should-not (buffer-live-p buffer))
        (should (equal closing-name name))
        (should (eq (gptel-agent--run-state run) 'cancelled))
        (should (eq (gptel-fsm-state child) 'ABRT))
        (should (eq (gptel-fsm-state fsm) 'WAIT))
        (should (string-match-p "user.*cancelled" (gptel-agent-workers-test--data fsm)))
        (funcall tool-callback "Late result")
        (gptel-agent-workers-test--wake fsm)
        (should-not (plist-get (gptel-fsm-info child) :tool-result))
        (should (eq (gptel-fsm-state child) 'ABRT))
        (should (equal (mapcar #'car requests) (list fsm)))
        (should-not (buffer-local-value 'gptel-agent--sessions parent))))))

(ert-deftest gptel-agent-worker-cancellation-previous-callback-cannot-finish-next-batch ()
  (gptel-agent-workers-test--with-chat
    (let* ((run (gptel-agent-workers-test--launch fsm))
           (child (gptel-agent--run-fsm run)))
      (gptel-agent-workers-test--tool child "WorkerTestTool" nil)
      (let ((first tool-callback))
        (funcall first "First")
        (gptel-agent-workers-test--tool child "WorkerTestTool" nil)
        (setq requests nil)
        (funcall first "Duplicate")
        (should-not requests)
        (should (eq (gptel-fsm-state child) 'TOOL))
        (funcall tool-callback "Second")
        (should (equal (mapcar #'car requests) (list child)))
        (should-not (string-match-p "Duplicate" (gptel-agent-workers-test--data child)))
        (should (string-match-p "Second" (gptel-agent-workers-test--data child)))))))

(provide 'gptel-agent-worker-cancellation-test)
;;; gptel-agent-worker-cancellation-test.el ends here
