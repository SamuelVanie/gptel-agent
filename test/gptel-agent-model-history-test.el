;;; gptel-agent-model-history-test.el --- Retry after parsed calls -*- lexical-binding: t; -*-

(require 'gptel-agent-model-recovery-test)

(defun gptel-agent-model-history-test--stream (fsm id exit)
  "Feed FSM a proposal with ID, then report curl EXIT through its real sentinel."
  (let* ((backend (plist-get (gptel-fsm-info fsm) :backend))
         (chunks (gptel-agent-tool-continuation-test--stream backend id id))
         (body (cond
                ((gptel-gemini-p backend) (concat "[" (string-join chunks ",") "]"))
                ((gptel-anthropic-p backend)
                 (concat (apply #'concat chunks)
                         (gptel-agent-tool-continuation-test--event
                          "message_stop" '(:type "message_stop"))))
                (t (apply #'concat chunks)))))
    (gptel-agent-model-test--deliver
     fsm body nil exit
     (lambda (info)
       ;; Verify the parser produced a real proposal before the simulated failure.
       (should (equal "WorkerTestTool" (plist-get (car (plist-get info :tool-use)) :name)))))))

(defun gptel-agent-model-history-test--retry (constructor)
  "Exercise a successful tool round then a failed proposal using CONSTRUCTOR."
  (let ((gptel-agent-workers-test--backend
         (funcall constructor (symbol-name constructor) :key "unused"
                  :host "example.invalid" :stream t :models '(test)))
        (gptel-agent-workers-test--stream t)
        (gptel--request-alist nil)
        (gptel-agent-max-request-retries 1))
    (gptel-agent-workers-test--with-chat
      (let* ((run (gptel-agent-workers-test--launch fsm "test-worker"))
             (child (gptel-agent--run-fsm run)))
        ;; Exercise the normal budget counter before dispatch, too.
        (with-current-buffer (gptel-agent--run-child-buffer run)
          (setq-local gptel-pre-tool-call-functions '(gptel-agent--detect-repetition)))
        (gptel-agent-model-history-test--stream child "call_committed" 0)
        (should tool-callback)
        (funcall tool-callback "PRIOR-TOOL-EVIDENCE")
        (setq tool-callback nil)
        (let ((sent (cdar requests))
              (count (length requests)))
          (should (eq (caar requests) child))
          (should (= 1 (gptel-agent-workers-test--count
                        "PRIOR-TOOL-EVIDENCE" (prin1-to-string sent))))
          ;; Even a terminal provider marker cannot override a transport error.
          (gptel-agent-model-history-test--stream child "call_uncommitted" 92)
          (should-not tool-callback)
          (should (eq (gptel-agent--run-state run) 'retry-wait))
          (gptel-agent-tool-continuation-test--fire-retry run)
          (should (= (length requests) (1+ count)))
          (should (eq (caar requests) child))
          (should (equal (cdar requests) sent))
          (should-not (string-match-p "call_uncommitted" (gptel-agent--run-response run)))
          (should-not (plist-get (gptel-fsm-info child) :tool-use))
          (should-not tool-callback)
          (should (= 1 (gptel-agent--run-tool-calls run)))
          (should (= 2 (gptel-agent--run-rounds run)))
          (should (= 1 (gptel-agent--run-retries run))))))))

(ert-deftest gptel-agent-model-history-retry-chat ()
  (gptel-agent-model-history-test--retry #'gptel-make-openai))

(ert-deftest gptel-agent-model-history-retry-responses ()
  (gptel-agent-model-history-test--retry #'gptel-make-openai-responses))

(ert-deftest gptel-agent-model-history-retry-anthropic ()
  (gptel-agent-model-history-test--retry #'gptel-make-anthropic))

(ert-deftest gptel-agent-model-history-retry-gemini ()
  (gptel-agent-model-history-test--retry #'gptel-make-gemini))

(provide 'gptel-agent-model-history-test)
;;; gptel-agent-model-history-test.el ends here
