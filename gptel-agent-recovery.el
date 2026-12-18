;;; gptel-agent-recovery.el --- Recover Agent model attempts -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The gptel providers edit the outgoing transcript while parsing.  Keep
;; the rollback boundary between transport start and the first tool hook.
;; Never use it to unwind a tool, approval, or later orchestration error.

;;; Code:

(require 'cl-lib)
(require 'gptel)
(require 'gptel-agent-provider)
(require 'gptel-agent-transport)

(cl-defstruct (gptel-agent-recovery--attempt
               (:constructor gptel-agent-recovery--make))
  data native start chunks)

(defun gptel-agent-recovery-start (fsm native)
  "Checkpoint FSM immediately before sending.  NATIVE means a chat renderer."
  (let* ((info (gptel-fsm-info fsm))
         (data (plist-get info :data)))
    ;; Gemini may extend the last message's parts in place.  Copy vectors
    ;; and nested plists as well as the top-level request object.
    (plist-put info :agent-attempt
               (gptel-agent-recovery--make :native native :data (copy-tree data t)))
    (dolist (key '(:partial_json :partial_text :partial_reasoning :signature
                   :reasoning-block :reasoning-chunks :stop-reason :status))
      (when (plist-member info key) (plist-put info key nil)))
    (gptel-agent-provider-start info)
    (gptel-agent-transport-start fsm)))

(defun gptel-agent-recovery-render (callback response info &rest args)
  "Render RESPONSE with CALLBACK and ARGS, remembering only new chat output.
Record the actual inserted chunks, since a transformer may change the
text.  INFO's tracking marker can follow an earlier completed tool result."
  (let ((attempt (plist-get info :agent-attempt)))
    (if (not (and attempt (gptel-agent-recovery--attempt-native attempt)
                  (not (car args))
                  (or (stringp response) (eq (car-safe response) 'reasoning))))
        (apply callback response info args)
      (let ((previous (when-let* ((marker (plist-get info :tracking-marker)))
                        (copy-marker marker))))
        (prog1 (apply callback response info args)
          (when-let* ((end (plist-get info :tracking-marker))
                      (buffer (marker-buffer end))
                      ;; On the first chunk gptel moves :position past its prefix.
                      (start (or previous (plist-get info :position)))
                      ((eq (marker-buffer start) buffer))
                      ((< start end)))
            (with-current-buffer buffer
              (save-restriction
                (widen)
                (unless (gptel-agent-recovery--attempt-start attempt)
                  (setf (gptel-agent-recovery--attempt-start attempt) (copy-marker start)))
                (push (buffer-substring-no-properties start end)
                      (gptel-agent-recovery--attempt-chunks attempt))))))))))

(defun gptel-agent-recovery--discard-output (attempt info)
  "Remove only ATTEMPT's unedited partial output from INFO's chat."
  (let ((start (gptel-agent-recovery--attempt-start attempt))
        (end (plist-get info :tracking-marker)))
    (or (null start)
        (and (marker-buffer start) (markerp end)
             (eq (marker-buffer start) (marker-buffer end))
             (with-current-buffer (marker-buffer start)
               (save-restriction
                 (widen)
                 (when (equal (buffer-substring-no-properties start end)
                              (apply #'concat (nreverse (gptel-agent-recovery--attempt-chunks attempt))))
                   (let ((inhibit-read-only t)) (delete-region start end))
                   (plist-put info :reasoning-marker nil)
                   t)))))))

(defun gptel-agent-recovery-end (fsm &optional failure keep-output)
  "End FSM's current attempt before dispatch.  Roll back only on FAILURE.
With KEEP-OUTPUT retain the chat diagnostic for manual recovery."
  (let* ((info (gptel-fsm-info fsm))
         (attempt (plist-get info :agent-attempt)))
    (when attempt
      (gptel-agent-transport-stop fsm)
      (plist-put info :agent-attempt nil)
      (plist-put info :agent-provider nil)
      (when failure
        (plist-put info :data (gptel-agent-recovery--attempt-data attempt))
        (dolist (key '(:tool-use :tool-result :partial_json :partial_text :partial_reasoning
                       :signature :reasoning :reasoning-block :reasoning-chunks :stop-reason))
          (when (plist-member info key) (plist-put info key nil)))
        (unless (or keep-output (gptel-agent-recovery--discard-output attempt info))
          (plist-put info :error
                     '(:message "Partial response edited. Check the chat before sending again."
                       :retryable nil)))))))

(defun gptel-agent-recovery-close (fsm)
  "Release FSM's network and retry timers on retirement."
  (let ((info (gptel-fsm-info fsm)))
    (gptel-agent-recovery-end fsm)
    (when-let* ((timer (plist-get info :agent-retry-timer)))
      (cancel-timer timer)
      (plist-put info :agent-retry-timer nil))))

(defun gptel-agent-recovery--stream-cleanup (original process status)
  "Handle a failed Agent PROCESS before ORIGINAL can dispatch proposals.
On curl failure gptel advances twice, assuming WAIT.  After receiving
headers the FSM is already in TYPE.  Some releases even advance before
recording the error, running a tool from a failed response.  Conversely
a clean exit with no headers advances only to TYPE and strands the FSM."
  (let* ((fsm (car (alist-get process gptel--request-alist)))
         (info (and fsm (gptel-fsm-info fsm))))
    (if (not (and (plist-get info :agent-attempt)
                  (or (not (zerop (process-exit-status process)))
                      (eq (gptel-fsm-state fsm) 'WAIT))))
        (funcall original process status)
      (let ((buffer (process-buffer process)))
        (unwind-protect
            (progn
              (plist-put info :status "Connection interrupted")
              (plist-put info :error
                         (if (zerop (process-exit-status process))
                             "Connection closed before HTTP headers"
                           (format "Curl failed with exit code %d" (process-exit-status process))))
              (gptel--fsm-transition fsm 'ERRS))
          (setf (alist-get process gptel--request-alist nil 'remove) nil)
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(advice-add 'gptel-curl--stream-cleanup :around #'gptel-agent-recovery--stream-cleanup)

(provide 'gptel-agent-recovery)
;;; gptel-agent-recovery.el ends here
