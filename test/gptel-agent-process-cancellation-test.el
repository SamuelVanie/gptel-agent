;;; gptel-agent-process-cancellation-test.el --- Request-owned process actions -*- lexical-binding: t; -*-

(require 'gptel-agent-workers-test)
(require 'gptel-agent-process-send-test)

(defun gptel-agent-process-cancellation-test--check-job (job)
  "Verify that JOB has no pending actions and still accepts fresh input."
  (should-not (gptel-agent--job-send job))
  (should-not (gptel-agent--job-eof job))
  (should-not (gptel-agent--job-waiters job))
  (should-not (gptel-agent--job-input-disabled job))
  (should-not (gptel-agent--job-input-closed job))
  (let ((process (gptel-agent--job-process job)))
    (should (process-live-p process))
    (gptel-agent--manage-process "send" (gptel-agent--job-id job) "fresh\n")
    (gptel-agent-process-send-test--wait
     (lambda () (with-current-buffer (process-buffer process)
                  (string-match-p "fresh" (buffer-string)))))
    (should (equal (with-current-buffer (process-buffer process) (buffer-string))
                   "fresh\n"))
    (should (process-live-p process))))

(ert-deftest gptel-agent-process-cancellation-parent-abort-retires-worker-actions ()
  (dolist (action '("send" "eof" "wait"))
    (ert-info ((format "Action %s" action))
      (gptel-agent-workers-test--with-chat
        (let* ((process (with-current-buffer parent
                          (gptel-agent--start-background-process "cat")))
               (job (process-get process 'gptel-agent-job))
               (run (gptel-agent-workers-test--launch fsm))
               (child (gptel-agent--run-fsm run))
               (source (gptel-agent--run-child-buffer run))
               (args (list :action action :process_id (gptel-agent--job-id job)))
               (cleanup-count 0))
          (with-current-buffer source
            (setq-local gptel-tools (list (gptel-get-tool "Process"))
                        gptel-confirm-tool-calls nil)
            (gptel-agent--localize-agent-tool child)
            (setf (plist-get (gptel-fsm-info child) :tools) gptel-tools))
          (when (equal action "send") (setq args (plist-put args :input "cancelled\n")))
          (gptel-agent-workers-test--tool child "Process" args)
          (should (eq (gptel-fsm-state child) 'TOOL))
          (let ((timer (pcase action
                         ("send" (gptel-agent--process-send-timer (gptel-agent--job-send job)))
                         ("eof" (gptel-agent--process-eof-timer (gptel-agent--job-eof job)))
                         ("wait" (gptel-agent--process-waiter-timer
                                  (car (gptel-agent--job-waiters job)))))))
            (should (memq timer timer-list))
            ;; A failing sibling cleanup must not strand the Process action.
            (push (lambda (_info) (cl-incf cleanup-count) (error "Test cleanup failure"))
                  (plist-get (gptel-fsm-info child) :post))
            (gptel-abort parent)
            (should-not (memq timer timer-list)))
          (should (= cleanup-count 1))
          (should (eq (gptel-fsm-state child) 'ABRT))
          (should (buffer-live-p source))
          (should-not (plist-get (gptel-fsm-info child) :post))
          (with-current-buffer parent
            (gptel-agent-process-cancellation-test--check-job job))
          (should-not (plist-get (gptel-fsm-info child) :tool-result)))))))

(ert-deftest gptel-agent-process-cancellation-stale-pumps-and-waiters ()
  ;; Simulate an already scheduled timer winning the race with :post cleanup.
  (dolist (change '(state info batch gate))
    (ert-info ((format "Ownership change %s" change))
      (gptel-agent-process-send-test--with-job "cat"
        (let* ((fsm (gptel-make-fsm :state 'TOOL
                                    :info (list :buffer (current-buffer)
                                                :tool-use (list (list :name "Process")))))
               (gate (gptel-agent--workers-install fsm))
               (info (gptel-fsm-info fsm))
               results)
          (dolist (action '("send" "eof" "wait"))
            (gptel-agent--process-tool
             (lambda (value) (push value results)) action id
             (and (equal action "send") "cancelled\n") nil nil nil nil 5000 fsm))
          (let ((send (gptel-agent--job-send job))
                (eof (gptel-agent--job-eof job))
                (waiter (car (gptel-agent--job-waiters job))))
            (should (and send eof waiter))
            (cancel-timer (gptel-agent--process-send-timer send))
            (cancel-timer (gptel-agent--process-eof-timer eof))
            (pcase change
              ('state (setf (gptel-fsm-state fsm) 'ABRT))
              ('info (setf (gptel-fsm-info fsm) (copy-sequence info)
                           (plist-get (gptel-fsm-info fsm) :post) nil))
              ('batch (setf (plist-get info :tool-use)
                            (copy-tree (plist-get info :tool-use))))
              ('gate (setf (gptel-agent--workers-closed gate) t)))
            (gptel-agent--process-pump-send send)
            (gptel-agent--process-pump-eof eof)
            (gptel-agent--process-finish-wait waiter "timeout"))
          (should-not (plist-get info :post))
          (should (string-match-p "written_bytes_max: 0" (gptel-agent--job-last-send job)))
          (should (equal (gptel-agent--job-last-eof job) "eof_reason: cancelled\n"))
          (gptel-agent-process-cancellation-test--check-job job)
          (should-not results))))))

(ert-deftest gptel-agent-process-cancellation-failed-timer-setup-releases-action ()
  (gptel-agent-process-send-test--with-job "cat"
    (let ((fsm (gptel-make-fsm :state 'TOOL :info (list :buffer (current-buffer)))))
      (dolist (action '("send" "eof" "wait"))
        (let (results)
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (&rest _) (error "Test timer failure"))))
            (gptel-agent--process-tool
             (lambda (value) (push value results)) action id
             (and (equal action "send") "cancelled\n") nil nil nil nil 5000 fsm))
          (should (equal results '("Error: Test timer failure")))
          (should-not (plist-get (gptel-fsm-info fsm) :post))))
      (gptel-agent-process-cancellation-test--check-job job))))

(ert-deftest gptel-agent-process-cancellation-checks-every-chunk ()
  (gptel-agent-process-send-test--with-job "cat"
    (let* ((info (list :buffer (current-buffer) :tool-use (list (list :name "Process"))))
           (fsm (gptel-make-fsm :state 'TOOL :info info))
           results writes)
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (target chunk)
                   (should (eq target process))
                   (push (length chunk) writes))))
        (gptel-agent--process-tool
         (lambda (value) (push value results)) "send" id (make-string 5000 ?a)
         nil nil nil nil 5000 fsm)
        (let ((send (gptel-agent--job-send job)))
          (cancel-timer (gptel-agent--process-send-timer send))
          (gptel-agent--process-pump-send send)
          (should (equal writes '(4096)))
          ;; The first chunk was accepted.  A new tool round must not
          ;; receive the remaining bytes or a stale completion callback.
          (setf (plist-get info :tool-use) (copy-tree (plist-get info :tool-use)))
          (cancel-timer (gptel-agent--process-send-timer send))
          (gptel-agent--process-pump-send send)))
      (should (equal writes '(4096)))
      (should-not results)
      (should (string-match-p "written_bytes_max: 4096" (gptel-agent--job-last-send job)))
      (gptel-agent-process-cancellation-test--check-job job))))

(provide 'gptel-agent-process-cancellation-test)
;;; gptel-agent-process-cancellation-test.el ends here
