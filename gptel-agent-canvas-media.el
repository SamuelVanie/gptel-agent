;;; gptel-agent-canvas-media.el --- Canvas images in tool continuations -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; gptel renders and saves tool results as text.  Keep the screenshot out
;; of that path.  Append a multipart message to the current request once
;; all tool results have been injected, just before the next model round.

;;; Code:

(require 'gptel)
(require 'gptel-context)

(defun gptel-agent-canvas-media--prompt (backend png caption)
  "Build BACKEND's media message from validated PNG bytes and CAPTION."
  ;; Use the same backend adapters as ordinary gptel attachments.  Their
  ;; input is a filename, but only the encoded message outlives this call.
  (let* ((gptel-cache nil)
         (prompt (gptel--parse-list backend (list caption)))
         (original (copy-tree prompt t))
         (file (let ((coding-system-for-write 'no-conversion))
                 (make-temp-file "gptel-canvas-" nil ".png" png))))
    (unwind-protect
        (let ((gptel-context (list (list file :mime "image/png"))))
          (gptel--inject-media backend prompt)
          (when (equal prompt original)
            (user-error "This backend cannot attach Canvas images"))
          prompt)
      (delete-file file))))

(defun gptel-agent-canvas-media--flush (fsm)
  "Consume FSM's pending screenshots on continuation or discard on exit."
  (let* ((info (gptel-fsm-info fsm))
         (pending (plist-get info :agent-canvas-media)))
    (when pending
      (plist-put info :agent-canvas-media nil)
      (when (and (eq (gptel-fsm-state fsm) 'WAIT)
                 (buffer-live-p (plist-get info :buffer)))
        (with-current-buffer (plist-get info :buffer)
          ;; Some backends choose their wire format from the dynamic model.
          (let ((gptel-backend (plist-get info :backend))
                (gptel-model (plist-get info :model)))
            (pcase-dolist (`(,backend ,model ,prompt ,live-p ,result) (nreverse pending))
              (when (and (eq model gptel-model) (eq backend gptel-backend)
                         (or (not live-p) (ignore-errors (funcall live-p)))
                         ;; Respect a post-tool hook blocking or replacing
                         ;; the corresponding result in a parallel batch.
                         (cl-some (lambda (call)
                                    (and (equal (plist-get call :name) "Canvas")
                                         (not (plist-get call :error))
                                         (equal (plist-get call :result) result)))
                                  (plist-get info :tool-use)))
                (gptel--inject-prompt backend (plist-get info :data) prompt)))))))))

(defun gptel-agent-canvas-media-attach (fsm png caption live-p result)
  "Queue validated PNG bytes and CAPTION for the tool continuation of FSM.
Pass the same text RESULT to the Canvas tool callback.  The image follows
that result only if LIVE-P is nil or still returns non-nil before sending.
Signal a user error for an incompatible model or backend."
  (let* ((info (gptel-fsm-info fsm))
         (gptel-backend (plist-get info :backend))
         (gptel-model (plist-get info :model)))
    (unless (and (eq (gptel-fsm-state fsm) 'TOOL)
                 (buffer-live-p (plist-get info :buffer)) (stringp result))
      (user-error "Canvas images require an active tool call"))
    (unless (and gptel-model (gptel--model-capable-p 'media)
                 (gptel--model-mime-capable-p "image/png"))
      (user-error "This model lacks PNG support. Use Canvas inspect instead"))
    (let ((prompt (gptel-agent-canvas-media--prompt gptel-backend png caption)))
      (unless (plist-member info :agent-canvas-media)
        ;; Never change the shared handler tables or copy handler closures.
        (let ((handlers (copy-alist (gptel-fsm-handlers fsm))))
          (dolist (state '(WAIT ERRS ABRT DONE))
            (push #'gptel-agent-canvas-media--flush (alist-get state handlers)))
          (setf (gptel-fsm-handlers fsm) handlers)))
      (push (list gptel-backend gptel-model prompt live-p result)
            (plist-get (gptel-fsm-info fsm) :agent-canvas-media))
      t)))

(provide 'gptel-agent-canvas-media)
;;; gptel-agent-canvas-media.el ends here
