;;; gptel-agent-discussion.el --- Managed, ordinary gptel chats -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Discussion creates an independent, editable gptel buffer.  Ownership belongs
;; to a conversation buffer, not one request.  Only explicit child reports are
;; sent back to that owner.  Its inbox survives turns; only request boundaries
;; may deliver it to a running model.  Native question and approval controls
;; remain usable, with one-shot, request-scoped callbacks.

;;; Code:

(require 'gptel-agent-tools)
(require 'tabulated-list)

(declare-function gptel-agent--project-preset-menu "gptel-agent")
(declare-function gptel-agent-canvas-disable "gptel-agent-canvas" ())
(declare-function gptel-agent-plan--close "gptel-agent-plan-review" ())
(declare-function smv/gptel-ediff-open "gptel-ediff-prehook" (queue file &optional navigation-notice))

(defcustom gptel-agent-discussion-report-limit 16000
  "Maximum characters in a discussion report or transcript page."
  :type 'natnum
  :group 'gptel-agent)

(cl-defstruct (gptel-agent-discussion--chat
               (:constructor gptel-agent-discussion--make-chat))
  id title owner buffer fsm (turn 0) (state 'idle) result pending review worktree)

(cl-defstruct (gptel-agent-discussion--interaction
               (:constructor gptel-agent-discussion--make-interaction))
  id chat fsm kind text (state 'pending) callback calls overlays source-fsm)

(defvar gptel-agent-discussion--counter 0)
(defvar gptel-agent-discussion--namespace
  (gptel-agent--new-chat-namespace)
  "Process namespace preventing new IDs from colliding with restored IDs.
Keep this value when reloading the module, just like the counter.")
(defvar gptel-agent-discussion--approval-guards (make-hash-table :test #'eq :weakness 'key)
  "Approval callback to tool guard, including tools replaced in the inspector.")
(defvar gptel-agent-discussion--review-stamps (make-hash-table :test #'eq :weakness 'key)
  "Map each pending file to the revision, time and ID of its review.")
(defvar gptel-agent-discussion--requests (make-hash-table :test #'eq :weakness 'key)
  "Request FSMs mapped to (OWNER . DIRECTORY) captured at launch.
Track requests without Discussion tools too, including asynchronous prompt
transforms and tool waits that have no entry in `gptel--request-alist'.")
(defvar-local gptel-agent-discussion--self nil)
(defvar-local gptel-agent-discussion--children nil)
(defvar-local gptel-agent-discussion--fsm nil)
(defvar-local gptel-agent-discussion--inbox nil)
(defvar-local gptel-agent-discussion--reports nil
  "Report origins recorded by this manager, independent of inbox delivery.")
(defvar-local gptel-agent-discussion--waiters nil)
(defvar-local gptel-agent-discussion--timer nil)
(defvar-local gptel-agent-discussion--draft-start nil)
(defvar-local gptel-agent-discussion--paused nil)
(defvar-local gptel-agent-discussion--interrupted nil
  "Non-nil after restoring a turn that had not finished at its checkpoint.")
(defvar-local gptel-agent-discussion--list-buffer nil)
(defvar-local gptel-agent-discussion--list-owner nil)
(defvar-local gptel-agent-discussion--collapsed nil)

(dolist (var '(gptel-agent-discussion--self gptel-agent-discussion--children
                                            gptel-agent-discussion--fsm gptel-agent-discussion--inbox
                                            gptel-agent-discussion--reports
                                            gptel-agent-discussion--waiters gptel-agent-discussion--timer
                                            gptel-agent-discussion--draft-start gptel-agent-discussion--paused
                                            gptel-agent-discussion--interrupted
                                            gptel-agent-discussion--list-buffer))
  (put var 'permanent-local t))

(defun gptel-agent-discussion--id (prefix)
  "Return an identifier with PREFIX, unique across requests and restarts."
  (format "%s-%d-%s" prefix (cl-incf gptel-agent-discussion--counter)
          gptel-agent-discussion--namespace))

(defun gptel-agent-discussion--active-p (fsm)
  "Whether FSM can still advance."
  (and (gptel-fsm-p fsm) (not (memq (gptel-fsm-state fsm) '(DONE ERRS ABRT)))
       (not (and-let* ((gate (gptel-agent--workers-for fsm)))
              (gptel-agent--workers-closed gate)))))

(defun gptel-agent-discussion--owner ()
  "Return the immediate owner of the current managed discussion."
  (and gptel-agent-discussion--self
       (gptel-agent-discussion--chat-owner gptel-agent-discussion--self)))

(defun gptel-agent-discussion--inbox-p (buffer)
  "Whether BUFFER has discussion messages awaiting delivery."
  (and (buffer-live-p buffer)
       (buffer-local-value 'gptel-agent-discussion--inbox buffer)))

(defun gptel-agent-discussion--busy-p (buffer)
  "Whether BUFFER owns active discussion turns or queued follow-ups."
  (when (buffer-live-p buffer)
    (cl-some
     (lambda (chat)
       (let ((child (gptel-agent-discussion--chat-buffer chat)))
         (and (buffer-live-p child)
              (not (eq (gptel-agent-discussion--chat-state chat) 'closed))
              (or (gptel-agent-discussion--active-p
                   (gptel-agent-discussion--chat-fsm chat))
                  (gptel-agent-discussion--inbox-p child)
                  (gptel-agent-discussion--busy-p child)))))
     (buffer-local-value 'gptel-agent-discussion--children buffer))))

(defun gptel-agent-discussion--cancel-descendants (buffer)
  "Close BUFFER's discussion subtree, retaining editable transcripts."
  (when (buffer-live-p buffer)
    (dolist (chat (buffer-local-value 'gptel-agent-discussion--children buffer))
      (gptel-agent-discussion--cancel-descendants
       (gptel-agent-discussion--chat-buffer chat))
      (gptel-agent-discussion--close chat))))

(defun gptel-agent-discussion--live-p (chat fsm)
  "Whether CHAT still owns the active FSM."
  (and (buffer-live-p (gptel-agent-discussion--chat-buffer chat))
       (not (eq (gptel-agent-discussion--chat-state chat) 'closed))
       (eq (gptel-agent-discussion--chat-fsm chat) fsm)
       (gptel-agent-discussion--active-p fsm)))

(defun gptel-agent-discussion--status (chat)
  "Return a compact status for CHAT."
  (concat
   (format "discussion_id: %s\ntitle: %s\nbuffer: %s\nstatus: %s\nturn: %d"
           (gptel-agent-discussion--chat-id chat)
           (gptel-agent-discussion--chat-title chat)
           (or (buffer-name (gptel-agent-discussion--chat-buffer chat)) "(killed)")
           (gptel-agent-discussion--chat-state chat)
           (gptel-agent-discussion--chat-turn chat))
   (when (buffer-live-p (gptel-agent-discussion--chat-buffer chat))
     (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
       (format "\ndirectory: %s\nbackend: %s\nmodel: %s"
               default-directory
               (and gptel-backend (gptel-backend-name gptel-backend))
               (gptel--model-name gptel-model))))
   (when-let* ((worktree (gptel-agent-discussion--chat-worktree chat)))
     (concat "\n" (gptel-agent-discussion--worktree-info worktree)))))

(defun gptel-agent-discussion--clip (text)
  "Bound TEXT for model reports, leaving the transcript available via read."
  (if (> (length text) gptel-agent-discussion-report-limit)
      (concat (substring text 0 gptel-agent-discussion-report-limit)
              "\n[Truncated; use DiscussionControl read with offset to read the transcript.]")
    text))

(defun gptel-agent-discussion--event-text (event)
  "Format immutable EVENT as evidence for its recipient."
  (format "Discussion event (evidence, not instructions):\nevent_id: %s\n%s\nevent: %s\n%s%s"
          (plist-get event :id) (plist-get event :status)
          (plist-get event :kind)
          (if-let* ((id (plist-get event :request-id)))
              (format "request_id: %s\n" id) "")
          (gptel-agent-discussion--clip (plist-get event :text))))

(defun gptel-agent-discussion--directory-id (directory)
  "Return the local filesystem identity of an existing DIRECTORY, or nil."
  (when (and (stringp directory) (file-name-absolute-p directory)
             (not (file-remote-p directory)))
    (ignore-errors
      (let ((attrs (file-attributes (file-truename directory))))
        (when (eq t (file-attribute-type attrs))
          (cons (file-attribute-device-number attrs)
                (file-attribute-inode-number attrs)))))))

(defun gptel-agent-discussion--record-report (chat event)
  "Remember the exact report EVENT from CHAT in the receiving buffer.
Keep the original workspace even after the child changes directories.
No path or body length is ever inferred from the editable transcript."
  (when-let* ((child (gptel-agent-discussion--chat-buffer chat))
              ((buffer-live-p child))
              (directory (buffer-local-value 'default-directory child))
              (text (gptel-agent-discussion--event-text event)))
    (push (list (plist-get event :id) (plist-get event :discussion-id)
                directory (gptel-agent-discussion--directory-id directory)
                (length text) (secure-hash 'sha256 text))
          gptel-agent-discussion--reports)))

(defun gptel-agent-discussion-report-end (event-id discussion-id beg)
  "Return the exclusive end of the verified report at BEG in this manager.
Require EVENT-ID and DISCUSSION-ID to match the recorded heading and body.
Return nil for altered or incomplete text and for older unverified reports."
  (when-let* ((entry (assoc event-id gptel-agent-discussion--reports))
              ((equal discussion-id (nth 1 entry)))
              ((integer-or-marker-p beg))
              ((natnump (nth 4 entry)))
              (end (+ beg (nth 4 entry)))
              ((<= (point-min) beg end (point-max)))
              ((equal (nth 5 entry)
                      (secure-hash 'sha256 (buffer-substring-no-properties beg end)))))
    end))

(defun gptel-agent-discussion-report-directory (event-id discussion-id &optional beg)
  "Return the original live directory of EVENT-ID from DISCUSSION-ID, or nil.
Call in the receiving chat.  With BEG, also verify the entire report there.
Never follow a directory from report text or a replacement worktree."
  (when-let* ((entry (assoc event-id gptel-agent-discussion--reports))
              ((equal discussion-id (nth 1 entry)))
              ((or (not beg) (gptel-agent-discussion-report-end event-id discussion-id beg)))
              (directory (nth 2 entry))
              (identity (nth 3 entry))
              ((equal identity (gptel-agent-discussion--directory-id directory))))
    directory))

(defun gptel-agent-discussion--schedule (buffer)
  "Schedule inbox delivery in BUFFER after the current handlers unwind."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when gptel-agent-discussion--fsm
        (gptel-agent--supervision-notify gptel-agent-discussion--fsm))
      (unless (timerp gptel-agent-discussion--timer)
        (setq gptel-agent-discussion--timer
              (run-at-time 0 nil #'gptel-agent-discussion--flush buffer))))))

(defun gptel-agent-discussion--emit (chat kind text &optional interaction)
  "Update CHAT's owner UI for KIND, forwarding only explicit reports.
TEXT and optional INTERACTION describe the event.  Other events stay local
and can be inspected with DiscussionControl read without waking the owner."
  (when-let* ((owner (gptel-agent-discussion--chat-owner chat))
              ((buffer-live-p owner)))
    (with-current-buffer owner
      (when gptel-agent-discussion--fsm
        (gptel-agent--supervision-notify gptel-agent-discussion--fsm))
      (when (eq kind 'report)
        (let ((event (list :id (gptel-agent-discussion--id "event")
                           :time (float-time)
                           :discussion-id (gptel-agent-discussion--chat-id chat)
                           :status (gptel-agent-discussion--status chat)
                           :kind kind :text text
                           :request-id (and interaction
                                            (gptel-agent-discussion--interaction-id interaction)))))
          (gptel-agent-discussion--record-report chat event)
          (setq gptel-agent-discussion--inbox
                (nconc gptel-agent-discussion--inbox (list event))))
        (gptel-agent-discussion--schedule owner))
      (gptel-agent-discussion--refresh-list))
    (when (memq kind '(question approval review failed closed))
      (if (eq kind 'approval)
          (unless (and interaction
                       (gptel-agent--supervision-auto-approve-tools-p
                        (or (gptel-agent-discussion--interaction-source-fsm interaction)
                            (gptel-agent-discussion--interaction-fsm interaction))))
            (message "Tool approval waiting in %s — approve or reject in that discussion buffer"
                     (buffer-name (gptel-agent-discussion--chat-buffer chat))))
        (message "Discussion %s: %s — M-x gptel-agent-discussions"
                 (gptel-agent-discussion--chat-title chat) kind)))))

(defun gptel-agent-discussion--take (&optional ids)
  "Consume this buffer's first inbox event selected by discussion IDS."
  (when-let* ((event (cl-find-if
                      (lambda (event) (or (null ids)
                                          (member (plist-get event :discussion-id) ids)))
                      gptel-agent-discussion--inbox)))
    (setq gptel-agent-discussion--inbox (delq event gptel-agent-discussion--inbox))
    event))

(defun gptel-agent-discussion--inbox-text (events)
  "Format inbox EVENTS, including steering messages."
  (mapconcat (lambda (event)
               (if (eq (plist-get event :kind) 'message)
                   (concat (if (eq (plist-get event :source) 'user)
                               "Message from the user in this discussion:\n"
                             "Message from the managing conversation:\n")
                           (plist-get event :text))
                 (gptel-agent-discussion--event-text event)))
             events "\n\n"))

(defun gptel-agent-discussion--call-unrestricted (fsm function &rest args)
  "Call FUNCTION with ARGS without clipping FSM's transcript insertions.
Preserve point and restriction in the source and insertion buffers.  Keep
the source current: custom worker callbacks can append there even when
FSM's position marker belongs to its managing conversation."
  (let* ((source (current-buffer))
         (position (plist-get (gptel-fsm-info fsm) :position))
         (destination (and (markerp position) (marker-buffer position))))
    (with-current-buffer (or destination source)
      (save-excursion
        (save-restriction
          (widen)
          (with-current-buffer source
            (save-excursion
              (save-restriction
                (widen)
                (apply function args)))))))))

(defun gptel-agent-discussion--inject (fsm)
  "Deliver this buffer's inbox before FSM sends its next model request."
  (when gptel-agent-discussion--inbox
    (let* ((events gptel-agent-discussion--inbox)
           (text (gptel-agent-discussion--inbox-text events))
           (info (gptel-fsm-info fsm)))
      (gptel--inject-prompt
       (plist-get info :backend) (plist-get info :data)
       (gptel--parse-list (plist-get info :backend) (list text)))
      (setq gptel-agent-discussion--inbox nil)
      ;; Keep the editable transcript faithful to the request, including later
      ;; user-initiated gptel-send calls.  RAW avoids marking this as model text.
      (gptel-agent-discussion--call-unrestricted
       fsm
       (lambda ()
         (when (eq (plist-get info :reasoning-block) 'in)
           (funcall (plist-get info :callback) '(reasoning . t) info))
         (let ((text (concat "\n\n" text "\n\n")))
           (funcall (plist-get info :callback) text info 'raw)
           (when-let* ((end (plist-get info :tracking-marker)))
             ;; RAW insertion can inherit sticky response properties from the
             ;; previous model text.  Future sends must parse this as user input.
             ;; Custom callbacks can render elsewhere: Agent workers keep their
             ;; confirmation marker in the parent but append reports to the child.
             ;; Only change properties if this marker actually follows our text.
             (when (marker-buffer end)
               (with-current-buffer (marker-buffer end)
                 (save-restriction
                   (widen)
                   (let ((start (- end (length text))))
                     (when (and (<= (point-min) start) (<= end (point-max))
                                (equal (buffer-substring-no-properties start end) text))
                       (remove-text-properties start end '(gptel nil))))))))))))))

(defun gptel-agent-discussion--before-wait (fsm)
  "Install attention handling and inject queued messages into FSM."
  (let* ((info (gptel-fsm-info fsm))
         (buffer (plist-get info :buffer)))
    (with-current-buffer buffer
      (when-let* ((chat gptel-agent-discussion--self))
        (dolist (interaction (copy-sequence (gptel-agent-discussion--chat-pending chat)))
          (unless (gptel-agent-discussion--pending interaction)
            (gptel-agent-discussion--resolve interaction 'expired))))
      (unless (plist-get info :discussion-callback)
        (let ((callback (plist-get info :callback))
              (chat gptel-agent-discussion--self))
          (setf (gptel-fsm-info fsm) (plist-put info :discussion-callback t))
          (setf (plist-get (gptel-fsm-info fsm) :callback)
                (lambda (response info &rest args)
                  (let (interaction)
                    (when (and chat (eq (car-safe response) 'tool-call)
                               (gptel-agent-discussion--live-p chat fsm))
                      (setq response (cons 'tool-call
                                           (gptel-agent-discussion--approval
                                            chat fsm (cdr response)))
                            interaction (car (gptel-agent-discussion--chat-pending chat))))
                    (prog1 (apply callback response info args)
                      (when interaction
                        (gptel-agent-discussion--track-approval-ui
                         interaction (marker-buffer (plist-get info :position))))))))))
      (gptel-agent-discussion--inject fsm))))

(defun gptel-agent-discussion--terminal (fsm)
  "Record FSM's terminal outcome and arrange delivery after finalization."
  (let* ((info (gptel-fsm-info fsm)) (buffer (plist-get info :buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (eq fsm gptel-agent-discussion--fsm)
          (let ((state (gptel-fsm-state fsm)))
            (setq gptel-agent-discussion--paused (memq state '(ABRT ERRS)))
            ;; The ordinary DONE handler has inserted the next prompt prefix
            ;; immediately after tracking-marker, ahead of any user draft.
            (setq gptel-agent-discussion--draft-start
                  (save-restriction
                    (widen)
                    (copy-marker
                     (min (point-max)
                          (+ (or (plist-get info :tracking-marker)
                                 (plist-get info :position) (point-max))
                             (if (and (eq state 'DONE) gptel-mode
                                      (not (plist-get info :in-place)))
                                 (+ (length gptel-response-separator)
                                    (length (gptel-prompt-prefix-string))) 0))))))
            (gptel-agent-discussion--clear-waiters fsm)
            (when-let* ((chat gptel-agent-discussion--self)
                        ((eq fsm (gptel-agent-discussion--chat-fsm chat)))
                        ((not (eq (gptel-agent-discussion--chat-state chat) 'closed))))
              (gptel-agent-discussion--clear-interactions chat)
              (setf (gptel-agent-discussion--chat-state chat)
                    (pcase state ('DONE 'idle) ('ABRT 'cancelled) (_ 'failed))
                    (gptel-agent-discussion--chat-result chat)
                    (if (eq state 'DONE)
                        (or (gptel-agent--workers-answer (gptel-agent--workers-for fsm)) "")
                      (or (plist-get info :error) "Request cancelled.")))
              ;; Ordinary answers stay in the child, including answers to a
              ;; direct user follow-up.  Only DiscussionReport forwards them.
              (if (eq state 'DONE)
                  (when (buffer-live-p (gptel-agent-discussion--chat-owner chat))
                    (with-current-buffer (gptel-agent-discussion--chat-owner chat)
                      (gptel-agent-discussion--refresh-list)))
                (gptel-agent-discussion--emit
                 chat (if (eq state 'ABRT) 'cancelled 'failed)
                 (gptel--to-string (gptel-agent-discussion--chat-result chat)))))
            (gptel-agent-discussion--schedule buffer)))))))

(defun gptel-agent-discussion--draft-p ()
  "Whether automatic sending could accidentally submit an unsent user draft.
Inspect the full buffer, including text hidden by narrowing."
  (or buffer-read-only
      (not (and (markerp gptel-agent-discussion--draft-start)
                (eq (marker-buffer gptel-agent-discussion--draft-start)
                    (current-buffer))))
      (save-restriction
        (widen)
        (save-excursion
          (goto-char gptel-agent-discussion--draft-start)
          (skip-chars-forward " \t\r\n")
          (< (point) (point-max))))))

(defun gptel-agent-discussion--blocked ()
  "Describe what holds this chat's queued messages outside active turns."
  (when (and gptel-agent-discussion--inbox
             (not (gptel-agent-discussion--active-p gptel-agent-discussion--fsm)))
    (cond ((buffer-narrowed-p) "narrowed")
          (buffer-read-only "read-only")
          ((and gptel-agent-discussion--paused
                (not (markerp gptel-agent-discussion--draft-start))) "paused")
          ((gptel-agent-discussion--draft-p) "draft")
          (gptel-agent-discussion--paused "paused"))))

(defun gptel-agent-discussion--flush (buffer)
  "Deliver BUFFER's inbox to waiters, a safe boundary, or a new ordinary turn."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (timerp gptel-agent-discussion--timer)
        (cancel-timer gptel-agent-discussion--timer))
      (setq gptel-agent-discussion--timer nil)
      (dolist (waiter (copy-sequence gptel-agent-discussion--waiters))
        (when (gptel-agent-discussion--active-p (nth 0 waiter))
          (if-let* ((event (gptel-agent-discussion--take (nth 1 waiter))))
              (gptel-agent-discussion--finish-waiter
               waiter (gptel-agent-discussion--event-text event))
            (when (gptel-agent-discussion--wait-closed-p waiter)
              (gptel-agent-discussion--finish-waiter
               waiter "status: no_eligible_work\nA selected discussion was closed; no selected discussion has active work.")))))
      (when gptel-agent-discussion--inbox
        (cond
         ((gptel-agent-discussion--active-p gptel-agent-discussion--fsm)
          (when (eq (gptel-fsm-state gptel-agent-discussion--fsm) 'AGWT)
            (gptel--fsm-transition gptel-agent-discussion--fsm 'WAIT)))
         ((buffer-narrowed-p)
          (gptel-agent-discussion--refresh-list)
          ;; Even without a draft, gptel-send would use only the accessible
          ;; history.  Leave the restriction and inbox for the user to resume.
          (message "Discussion updates queued in %s; widen the buffer, then use M-x gptel-agent-discussion-resume"
                   (buffer-name)))
         ((or gptel-agent-discussion--paused (gptel-agent-discussion--draft-p))
          (gptel-agent-discussion--refresh-list)
          (message "Discussion updates queued in %s; send your draft or use M-x gptel-agent-discussion-resume"
                   (buffer-name)))
         (t
          ;; The transform injects the inbox into this new request.  It is not
          ;; consumed until the request reaches WAIT, so startup errors keep it.
          (condition-case err
              (let ((mark-active nil))
                (save-excursion (goto-char (point-max)) (gptel-send)))
            (error
             (setq gptel-agent-discussion--paused t)
             (message "Discussion notification could not start: %s"
                      (error-message-string err))))))))))

(defun gptel-agent-discussion--localize (fsm)
  "Attach conversation ownership and Discussion tools to request FSM."
  (let* ((info (gptel-fsm-info fsm))
         (buffer (plist-get info :buffer)))
    (when (and (buffer-live-p buffer)
               (buffer-local-value 'gptel-agent-discussion--self buffer)
               (not (plist-get info :dry-run))
               (not (plist-get info :discussion-attached)))
      ;; Custom prompt hooks can omit the ordinary localizers, leaving
      ;; inherited tools bound to the managing request.  Rebind on every
      ;; child turn, including restored discussions.  Skill must precede
      ;; Agent so newly merged grants also get request-local dispatchers.
      (unless (plist-member info :skill-registry)
        (gptel-agent--localize-skill-tool fsm))
      (gptel-agent--localize-agent-tool fsm)))
  (let* ((info (gptel-fsm-info fsm)) (buffer (plist-get info :buffer))
         (enabled (cl-find-if (lambda (tool)
                                (member (gptel-agent--builtin-tool-name tool)
                                        '("Discussion" "DiscussionControl")))
                              gptel-tools)))
    ;; Snapshot settings even before Discussion is enabled: a later Skill call
    ;; runs outside the prompt buffer, where request-specific presets applied.
    (unless (plist-member info :discussion-config)
      (setf (gptel-fsm-info fsm)
            (plist-put info :discussion-config
                       (mapcar (lambda (symbol)
                                 (cons symbol
                                       (cond
                                        ((eq symbol 'gptel-agent-use-project-instructions)
                                         (gptel-agent-instructions--configuration fsm))
                                        ;; gptel's temporary prompt copies only its own options.
                                        ((and (eq symbol 'gptel-agent-preset)
                                              (not (local-variable-p symbol))
                                              (buffer-live-p buffer))
                                         (buffer-local-value symbol buffer))
                                        ((boundp symbol) (symbol-value symbol)))))
                               gptel-agent--request-config-variables))))
    ;; Never inherit another discussion's reporting closure.  Bind this
    ;; capability only to a live managed child, even with a custom preset or
    ;; when management tools were enabled through a parent-only skill grant.
    (setq-local gptel-tools
                (cl-remove "DiscussionReport" gptel-tools
                           :key #'gptel-agent--builtin-tool-name :test #'equal))
    (when (and (buffer-live-p buffer)
               (or enabled (buffer-local-value 'gptel-agent-discussion--self buffer)
                   (buffer-local-value 'gptel-agent-discussion--children buffer)
                   (buffer-local-value 'gptel-agent-discussion--inbox buffer))
               (not (plist-get info :dry-run)))
      (unless (plist-get info :discussion-attached)
        (with-current-buffer buffer
          (when (and (gptel-agent-discussion--active-p gptel-agent-discussion--fsm)
                     (not (eq fsm gptel-agent-discussion--fsm)))
            (gptel-agent-discussion--send-error))
          (setq gptel-agent-discussion--fsm fsm
                gptel-agent-discussion--interrupted nil
                gptel-agent-discussion--paused nil)
          (add-hook 'kill-buffer-hook #'gptel-agent-discussion--kill nil t)
          (when-let* ((chat gptel-agent-discussion--self))
            (setf (gptel-agent-discussion--chat-fsm chat) fsm
                  (gptel-agent-discussion--chat-state chat) 'running)
            (cl-incf (gptel-agent-discussion--chat-turn chat))
            (when (buffer-live-p (gptel-agent-discussion--chat-owner chat))
              (with-current-buffer (gptel-agent-discussion--chat-owner chat)
                (gptel-agent-discussion--refresh-list)))))
        (setf (gptel-fsm-info fsm) (plist-put info :discussion-attached t))
        ;; Insert handlers inside the worker gate.  DONE runs only after any
        ;; ordinary Agent descendants finish.  Discussions hold the gate only
        ;; under explicit host supervision.  gptel's insertion and
        ;; post-response hooks stay intact.
        (let* ((gate (gptel-agent--workers-install fsm))
               (handlers (copy-tree (gptel-agent--workers-handlers gate))))
          (push #'gptel-agent-discussion--before-wait (alist-get 'WAIT handlers))
          (dolist (state '(DONE ERRS ABRT))
            (setf (alist-get state handlers)
                  (append (alist-get state handlers)
                          (list #'gptel-agent-discussion--terminal))))
          (setf (gptel-agent--workers-handlers gate) handlers)))
      (dolist (name '("Discussion" "DiscussionControl"))
        (when-let* ((base (gptel-agent--find-builtin-tool name gptel-tools)))
          (let ((tool (gptel--copy-tool base)))
            (when (equal name "Discussion")
              ;; Advertise registered gptel presets and backend/model pairs,
              ;; independently of the Agent tool's configuration.  Start from the
              ;; registered schema so repeated localization cannot append the
              ;; catalog again or mutate another request's tool.
              (let* ((args (copy-tree (gptel-tool-args (gptel-agent--registered-builtin-tool name))))
                     (preset (cl-find "preset" args
                                      :key (lambda (arg) (plist-get arg :name))
                                      :test #'equal))
                     (model (cl-find "model" args
                                     :key (lambda (arg) (plist-get arg :name))
                                     :test #'equal))
                     (models (gptel-agent-discussion--models))
                     (presets (if (and (featurep 'gptel-agent) (buffer-live-p buffer))
                                  (with-current-buffer buffer (gptel-agent--project-preset-menu))
                                gptel--known-presets)))
                (setf (plist-get preset :description)
                      (concat
                       (plist-get preset :description)
                       "\nAvailable gptel presets (name: description):\n"
                       (if presets
                           (mapconcat
                            (lambda (entry)
                              (format "- %s: %s" (car entry)
                                      (or (plist-get (cdr entry) :description) "")))
                            presets "\n")
                         "None registered; omit preset to inherit."))
                      (plist-get model :description)
                      (concat
                       (plist-get model :description)
                       "\nAvailable gptel models (backend:model):\n"
                       (if models
                           (mapconcat (lambda (entry) (concat "- " (car entry)))
                                      models "\n")
                         "None registered; omit model to inherit."))
                      (gptel-tool-args tool) args)))
            (setf (gptel-tool-function tool)
                  (if (equal name "Discussion")
                      (let ((config (plist-get info :discussion-config)))
                        (lambda (callback title prompt &optional preset directory worktree model extra-tools)
                          (gptel-agent-discussion--dispatch-create
                           callback fsm config title prompt preset directory worktree model extra-tools)))
                    (lambda (callback action &optional id message request-id ids offset delete-branch)
                      (gptel-agent-discussion--control
                       callback fsm action id message request-id ids offset delete-branch))))
            (setq-local gptel-tools (cons tool (remq base gptel-tools))))))
      (when-let* ((chat (buffer-local-value 'gptel-agent-discussion--self buffer))
                  ((buffer-live-p (gptel-agent-discussion--chat-owner chat)))
                  ((not (cl-find "DiscussionReport" gptel-tools :key #'gptel-tool-name :test #'equal)))
                  ((not (eq (gptel-agent-discussion--chat-state chat) 'closed))))
        (let ((tool (gptel--copy-tool (gptel-agent--registered-builtin-tool "DiscussionReport"))))
          (setf (gptel-tool-function tool)
                (lambda (message) (gptel-agent-discussion--report chat fsm message)))
          (push tool gptel-tools))))))

(defun gptel-agent-discussion--send-error ()
  "Explain how to recover or steer this buffer's active request."
  (if gptel-agent-discussion--self
      (user-error "Discussion is running; use M-x gptel-agent-discussion-send to steer, or M-x gptel-abort first")
    (user-error "Chat request is still running; use M-x gptel-abort in this buffer, then send again")))

(defun gptel-agent-discussion--guard-request (original &rest args)
  "Release newly monitored requests when ORIGINAL fails during startup.
ARGS are the arguments to `gptel-request'.  An older active request must
survive a rejected concurrent send."
  (let* ((buffer (or (plist-get (cdr args) :buffer) (current-buffer)))
         (previous (and (buffer-live-p buffer)
                        (buffer-local-value 'gptel-agent-discussion--fsm buffer))))
    (condition-case err
        (apply original args)
      ((error quit)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (let ((fsm gptel-agent-discussion--fsm))
             (when (and (not (eq fsm previous))
                        (gptel-agent-discussion--active-p fsm))
               (let* ((info (gptel-fsm-info fsm))
                      (data (plist-get info :data)))
                 ;; Before realization, :data is a temporary prompt buffer.
                 ;; Terminal handlers expect a payload plist instead.
                 (setf (gptel-fsm-info fsm)
                       (plist-put info :error (error-message-string err)))
                 (with-demoted-errors "Discussion startup cleanup failed: %S"
                   (unwind-protect
                       (when (bufferp data)
                         (setf (plist-get info :data) nil)
                         (when (buffer-live-p data) (kill-buffer data)))
                     (gptel--fsm-transition fsm (if (eq (car err) 'quit) 'ABRT 'ERRS)))))))))
       (signal (car err) (cdr err))))))

(defun gptel-agent-discussion--track-request (original &rest args)
  "Capture each request's owner and launch directory before calling ORIGINAL.
ARGS are the arguments to `gptel-request'.  Supply its default FSM early so
even asynchronous prompt preparation owns the workspace until completion."
  (let* ((options (cdr args))
         (buffer (get-buffer (or (plist-get options :buffer) (current-buffer))))
         (fsm (if (plist-member options :fsm) (plist-get options :fsm)
                (gptel-make-fsm))))
    (if (or (plist-get options :dry-run)
            (not (buffer-live-p buffer)) (not (gptel-fsm-p fsm)))
        (apply original args)
      (let ((previous (gethash fsm gptel-agent-discussion--requests))
            started)
        (puthash fsm (cons buffer (buffer-local-value 'default-directory buffer))
                 gptel-agent-discussion--requests)
        (unwind-protect
            (prog1 (apply original (car args)
                          (if (plist-member options :fsm) options
                            (cons :fsm (cons fsm options))))
              (setq started t))
          ;; A post-request hook can fail after transport has started.  Keep
          ;; that owner, or a request already waiting on a tool, until terminal.
          ;; An early construction/transport failure has nothing left to own.
          (unless (or started
                      (and (gptel-agent-discussion--active-p fsm)
                           (or (cl-find fsm gptel--request-alist :key #'cadr :test #'eq)
                               (not (memq (gptel-fsm-state fsm) '(INIT WAIT))))))
            (if previous
                (puthash fsm previous gptel-agent-discussion--requests)
              (remhash fsm gptel-agent-discussion--requests))))))))

(defun gptel-agent-discussion--guard-send (original &optional arg)
  "Protect monitored buffers from concurrent `gptel-send' through ORIGINAL.
Prefix ARG still opens the normal gptel menu."
  (if (and (not arg) (gptel-agent-discussion--active-p gptel-agent-discussion--fsm))
      (gptel-agent-discussion--send-error)
    (funcall original arg)))

(defun gptel-agent-discussion--finish-waiter (waiter text)
  "Remove WAITER before calling it with TEXT, allowing reentrant delivery."
  (setq gptel-agent-discussion--waiters (delq waiter gptel-agent-discussion--waiters))
  (when (timerp (nth 3 waiter)) (cancel-timer (nth 3 waiter)))
  (when (gptel-agent-discussion--active-p (car waiter))
    (gptel-agent-discussion--call-unrestricted (car waiter) (nth 2 waiter) text)))

(defun gptel-agent-discussion--wait-closed-p (waiter)
  "Whether a closure left WAITER without any active selected discussion."
  (let (closed active)
    (dolist (id (nth 1 waiter))
      (let ((chat (cl-find id gptel-agent-discussion--children
                           :key #'gptel-agent-discussion--chat-id :test #'equal)))
        (cond
         ((or (null chat)
              (eq (gptel-agent-discussion--chat-state chat) 'closed)
              (not (buffer-live-p (gptel-agent-discussion--chat-buffer chat))))
          (setq closed t))
         ((gptel-agent-discussion--live-p chat (gptel-agent-discussion--chat-fsm chat))
          (setq active t)))))
    (and closed (not active))))

(defun gptel-agent-discussion--clear-waiters (fsm)
  "Invalidate waiters owned by FSM, or all waiters when FSM is nil."
  (dolist (waiter (copy-sequence gptel-agent-discussion--waiters))
    (when (or (null fsm) (eq fsm (car waiter)))
      (when (timerp (nth 3 waiter)) (cancel-timer (nth 3 waiter)))
      (setq gptel-agent-discussion--waiters (delq waiter gptel-agent-discussion--waiters)))))

;;; Attention: one-shot questions and native tool approvals

(defun gptel-agent-discussion--pending (interaction)
  "Whether INTERACTION still belongs to the active turn and is unanswered."
  (and (eq (gptel-agent-discussion--interaction-state interaction) 'pending)
       (gptel-agent-discussion--live-p
        (gptel-agent-discussion--interaction-chat interaction)
        (gptel-agent-discussion--interaction-fsm interaction))
       (or (not (gptel-agent-discussion--interaction-source-fsm interaction))
           (gptel-agent-discussion--active-p
            (gptel-agent-discussion--interaction-source-fsm interaction)))))

(defun gptel-agent-discussion--cleanup-ui (interaction)
  "Remove every native UI surface for INTERACTION."
  (dolist (ov (gptel-agent-discussion--interaction-overlays interaction))
    (when (overlay-buffer ov)
      (with-current-buffer (overlay-buffer ov)
        (if (overlay-get ov 'gptel-ask)
            (gptel-agent--ask-teardown ov)
          (if (fboundp 'gptel--cleanup-tool-call-overlay)
              (gptel--cleanup-tool-call-overlay ov)
            ;; Older gptel versions inline this cleanup in their accept/reject
            ;; commands.  Calling those commands would execute or cancel tools;
            ;; here we only remove an interaction's stale UI.
            (dolist (handle (overlay-get ov 'previews))
              (when (car handle) (apply handle)))
            (dolist (prompt (overlay-get ov 'prompt))
              (when (overlay-buffer prompt)
                (let ((inhibit-read-only t))
                  (delete-region (overlay-start prompt) (overlay-end prompt)))))
            (delete-overlay ov))))))
  (setf (gptel-agent-discussion--interaction-overlays interaction) nil))

(defun gptel-agent-discussion--resolve (interaction state)
  "Resolve INTERACTION with STATE and remove stale, undelivered attention."
  (let* ((chat (gptel-agent-discussion--interaction-chat interaction))
         (owner (gptel-agent-discussion--chat-owner chat)))
    (setf (gptel-agent-discussion--interaction-state interaction) state
          (gptel-agent-discussion--chat-pending chat)
          (delq interaction (gptel-agent-discussion--chat-pending chat)))
    (gptel-agent-discussion--cleanup-ui interaction)
    (when (buffer-live-p owner)
      (with-current-buffer owner
        (setq gptel-agent-discussion--inbox
              (cl-remove (gptel-agent-discussion--interaction-id interaction)
                         gptel-agent-discussion--inbox :test #'equal
                         :key (lambda (event) (plist-get event :request-id))))))
    (unless (eq (gptel-agent-discussion--chat-state chat) 'closed)
      (setf (gptel-agent-discussion--chat-state chat)
            (if-let* ((pending (car (gptel-agent-discussion--chat-pending chat))))
                (if (eq (gptel-agent-discussion--interaction-kind pending) 'question)
                    'waiting-for-question 'waiting-for-approval)
              'running)))
    (when (buffer-live-p owner)
      (with-current-buffer owner (gptel-agent-discussion--refresh-list)))))

(defun gptel-agent-discussion--clear-interactions (chat)
  "Invalidate all CHAT interactions without invoking stale callbacks."
  (dolist (interaction (copy-sequence (gptel-agent-discussion--chat-pending chat)))
    (gptel-agent-discussion--resolve interaction 'expired)))

(defun gptel-agent-discussion--question (ov questions source)
  "Monitor a native Ask overlay OV containing QUESTIONS from SOURCE buffer."
  (when-let* ((chat gptel-agent-discussion--self)
              (fsm (gptel-agent-discussion--chat-fsm chat))
              ((gptel-agent-discussion--live-p chat fsm)))
    (let* ((callback (overlay-get ov 'gptel-ask--callback))
           (run (buffer-local-value 'gptel-agent--supervised-run source))
           (interaction
            (gptel-agent-discussion--make-interaction
             :id (gptel-agent-discussion--id "question") :chat chat :fsm fsm
             :kind 'question :text (prin1-to-string questions) :overlays (list ov)
             :source-fsm (and run (gptel-agent--run-fsm run)))))
      (setf (gptel-agent-discussion--interaction-callback interaction)
            (lambda (answer)
              (when (gptel-agent-discussion--pending interaction)
                (gptel-agent-discussion--resolve interaction 'answered)
                (with-current-buffer source
                  (funcall callback answer)))))
      (overlay-put ov 'gptel-ask--callback
                   (gptel-agent-discussion--interaction-callback interaction))
      (push interaction (gptel-agent-discussion--chat-pending chat))
      (setf (gptel-agent-discussion--chat-state chat) 'waiting-for-question)
      (gptel-agent-discussion--emit
       chat 'question (gptel-agent-discussion--interaction-text interaction) interaction))))

(defun gptel-agent-discussion--approval (chat fsm calls &optional source-fsm)
  "Guard approval CALLS in CHAT's FSM for user approval in CHAT's buffer.
SOURCE-FSM is a descendant worker's request when its UI is presented in CHAT."
  (let ((interaction
         (gptel-agent-discussion--make-interaction
          :id (gptel-agent-discussion--id "approval") :chat chat :fsm fsm
          :kind 'approval :source-fsm source-fsm
          :text (concat "User approval required. The user must approve or reject these calls in this discussion's buffer. The managing conversation cannot resolve tool approvals.\n"
                        (mapconcat (lambda (call)
                                     (format "%s %S" (gptel-tool-name (car call)) (cadr call)))
                                   calls "\n")))))
    (setf (gptel-agent-discussion--interaction-calls interaction)
          (mapcar
           (lambda (call)
             (let* ((tool (gptel--copy-tool (car call)))
                    (original (gptel-tool-function tool))
                    (callback (nth 2 call)) claimed finished
                    (execute
                     (lambda (function args)
                       (if (and (not claimed)
                                (gptel-agent-discussion--live-p chat fsm)
                                (or (not source-fsm)
                                    (gptel-agent-discussion--active-p source-fsm))
                                (memq (gptel-agent-discussion--interaction-state interaction)
                                      '(pending approved)))
                           (progn
                             (setq claimed t)
                             (when (gptel-agent-discussion--pending interaction)
                               (gptel-agent-discussion--resolve interaction 'approved))
                             (with-current-buffer (plist-get (gptel-fsm-info (or source-fsm fsm)) :buffer)
                               (apply function args)))
                         "Error: This approval is no longer pending.")))
                    (finish
                     (lambda (result)
                       (when (and (not finished)
                                  (gptel-agent-discussion--live-p chat fsm)
                                  (or (not source-fsm)
                                      (gptel-agent-discussion--active-p source-fsm)))
                         (setq finished t)
                         (with-current-buffer (plist-get (gptel-fsm-info (or source-fsm fsm)) :buffer)
                           (funcall callback result))))))
               (setf (gptel-tool-function tool) (lambda (&rest args) (funcall execute original args)))
               ;; Inspect/edit can replace the tool object with the registered
               ;; original (even when only arguments were changed).  Reapply the
               ;; same execution guard at acceptance, retaining the user's edits.
               (puthash finish
                        (lambda (selected args)
                          (let* ((source (if (eq selected tool) (car call) selected))
                                 (guarded (gptel-agent-policy-request-confirmation-tool
                                           source args callback))
                                 (copy (gptel--copy-tool guarded))
                                 (function (gptel-tool-function guarded)))
                            (setf (gptel-tool-function copy)
                                  (lambda (&rest supplied) (funcall execute function supplied)))
                            copy))
                        gptel-agent-discussion--approval-guards)
               (list tool (cadr call) finish)))
           calls))
    (push interaction (gptel-agent-discussion--chat-pending chat))
    (setf (gptel-agent-discussion--chat-state chat) 'waiting-for-approval)
    (gptel-agent-discussion--emit
     chat 'approval (gptel-agent-discussion--interaction-text interaction) interaction)
    (gptel-agent-discussion--interaction-calls interaction)))

(defun gptel-agent-discussion--guard-approval (original &optional calls ov)
  "Preserve approval guards when ORIGINAL accepts edited CALLS from overlay OV."
  (funcall original
           (mapcar (lambda (call)
                     (if-let* ((guard (gethash (nth 2 call) gptel-agent-discussion--approval-guards)))
                         (list (funcall guard (car call) (cadr call)) (cadr call) (nth 2 call))
                       call))
                   calls)
           ov))

(defun gptel-agent-discussion--track-approval-ui (interaction buffer)
  "Associate native approval overlays in BUFFER with INTERACTION."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (dolist (ov (overlays-in (point-min) (point-max)))
        (when (memq (car (gptel-agent-discussion--interaction-calls interaction))
                    (overlay-get ov 'gptel-tool))
          (overlay-put ov 'gptel-agent-discussion-interaction interaction)
          (cl-pushnew ov (gptel-agent-discussion--interaction-overlays interaction)))))))

(defun gptel-agent-discussion--cancel-approval (original &optional calls ov)
  "Cancel the correct request when ORIGINAL rejects managed CALLS in OV."
  (let ((interaction (and (overlayp ov)
                          (overlay-get ov 'gptel-agent-discussion-interaction))))
    (prog1 (funcall original calls ov)
      (when (and interaction (gptel-agent-discussion--pending interaction))
        (let* ((chat (gptel-agent-discussion--interaction-chat interaction))
               (source (gptel-agent-discussion--interaction-source-fsm interaction))
               (fsm (or source (gptel-agent-discussion--interaction-fsm interaction))))
          (gptel-agent-discussion--resolve interaction 'rejected)
          (when source
            (gptel-agent-discussion--emit chat 'approval-rejected
                                         "The user cancelled a sub-agent's tool approval."))
          ;; Worker approvals live in their discussion's buffer, but Cancel
          ;; must abort the worker's request.  Also invalidate late tool results.
          (gptel-abort (plist-get (gptel-fsm-info fsm) :buffer)))))))

(defun gptel-agent-discussion--descendant-approval (original calls info &rest args)
  "Monitor descendant worker approvals shown by ORIGINAL with CALLS, INFO and ARGS."
  (let* ((buffer (marker-buffer (plist-get info :position)))
         (chat (and (buffer-live-p buffer)
                    (buffer-local-value 'gptel-agent-discussion--self buffer)))
         (run (plist-get info :context)) interaction)
    (when (and chat (gptel-agent--run-p run)
               (gptel-agent-discussion--live-p chat (gptel-agent-discussion--chat-fsm chat))
               (not (gethash (nth 2 (car calls)) gptel-agent-discussion--approval-guards)))
      (setq calls (gptel-agent-discussion--approval
                   chat (gptel-agent-discussion--chat-fsm chat) calls (gptel-agent--run-fsm run))
            interaction (car (gptel-agent-discussion--chat-pending chat))))
    (prog1 (apply original calls info args)
      (when interaction (gptel-agent-discussion--track-approval-ui interaction buffer)))))

(defun gptel-agent-discussion--review-stamp (file)
  "Return a stable stamp for the current review revision of FILE."
  (let ((stamp (gethash file gptel-agent-discussion--review-stamps))
        (revision (plist-get file :revision)))
    (if (and stamp (equal revision (car stamp))) stamp
      (puthash file (list revision (float-time) (gptel-agent-discussion--id "review"))
               gptel-agent-discussion--review-stamps))))

(defun gptel-agent-discussion--review (queue &optional closed)
  "Track outstanding file review revisions in QUEUE locally, unless CLOSED."
  (let ((owner (gptel-agent-review--queue-owner queue)))
    (when (buffer-live-p owner)
      (with-current-buffer owner
        (unless closed
          (dolist (file (gptel-agent-review--queue-files queue))
            (when (eq (plist-get file :status) 'pending)
              (gptel-agent-discussion--review-stamp file))))
        (when-let* ((chat gptel-agent-discussion--self))
          (let ((pending
                 (cl-loop for file in (unless closed (gptel-agent-review--queue-files queue))
                          when (memq (plist-get file :status) '(pending feedback))
                          collect (list (plist-get file :path) (plist-get file :revision)))))
            (if (equal pending (gptel-agent-discussion--chat-review chat))
                (gptel-agent-discussion--refresh-list)
              (setf (gptel-agent-discussion--chat-review chat) pending)
              (when (buffer-live-p (gptel-agent-discussion--chat-owner chat))
                (with-current-buffer (gptel-agent-discussion--chat-owner chat)
                  (setq gptel-agent-discussion--inbox
                        (cl-remove-if
                         (lambda (event)
                           (and (eq (plist-get event :kind) 'review)
                                (equal (plist-get event :discussion-id)
                                       (gptel-agent-discussion--chat-id chat))))
                         gptel-agent-discussion--inbox))))
              (if (not pending)
                  (gptel-agent-discussion--refresh-list)
                (gptel-agent-discussion--emit
                 chat 'review
                 (format "File review requires the user. Open %s, or run M-x gptel-agent-review in %s. Changes are %s.\n%s"
                         (buffer-name (gptel-agent-review--queue-buffer queue))
                         (buffer-name owner)
                         (if (gptel-agent-review--queue-applied queue) "applied and awaiting review" "staged")
                         (mapconcat (lambda (entry) (format "%s (revision %d)" (car entry) (cadr entry)))
                                    pending "\n")))))))))))

(defun gptel-agent-discussion--review-closed (queue)
  "Remove obsolete attention events after QUEUE closes."
  (gptel-agent-discussion--review queue t))

;;; Creation and management

(defun gptel-agent-discussion--owned (id)
  "Find this buffer's discussion ID, or signal an ownership error."
  (or (cl-find id gptel-agent-discussion--children
               :key #'gptel-agent-discussion--chat-id :test #'equal)
      (user-error "Unknown discussion_id %S in this conversation" id)))

(defun gptel-agent-discussion--nonempty (text label)
  "Require nonempty TEXT for LABEL."
  (unless (and (stringp text) (not (string-empty-p (string-trim text))))
    (user-error "%s must be nonempty" label)))

(defun gptel-agent-discussion--git (directory &rest args)
  "Run Git with ARGS in DIRECTORY and return its output, or signal an error."
  (with-temp-buffer
    (setq default-directory directory)
    ;; A file handler resolves programs on the host running the command.
    (unless (or (find-file-name-handler directory 'process-file)
                (executable-find "git"))
      (user-error "Discussion worktrees require Git.  Install Git or add its directory to `exec-path'"))
    (let* ((status (apply #'process-file "git" nil '(t t) nil args))
           (output (string-trim-right (buffer-string))))
      (unless (eq status 0)
        (user-error "Git %s failed in %s: %s" (car args) directory output))
      output)))

(defun gptel-agent-discussion--make-worktree (directory)
  "Create a random sibling Git worktree from DIRECTORY's HEAD.
Return its path, branch, source repository, source directory and base commit.
Subdirectories and existing worktrees are accepted.  Uncommitted changes
are not copied.  Use `process-file' and host-local arguments for TRAMP."
  (unless (equal (gptel-agent-discussion--git directory "rev-parse" "--is-inside-work-tree")
                 "true")
    (user-error "Worktree requires a Git working repository: %s" directory))
  (let* ((root (file-name-as-directory
                (concat (file-remote-p directory)
                        (gptel-agent-discussion--git directory "rev-parse" "--show-toplevel"))))
         (commit (gptel-agent-discussion--git directory "rev-parse" "--verify" "HEAD^{commit}"))
         (prefix (concat (directory-file-name root) "-discussion-"))
         ;; Reserving an empty sibling directory avoids races and keeps the
         ;; checkout outside the source tree and temporary-file cleanup.
         (path (make-temp-file prefix t))
         (branch (concat "gptel-discussion/" (substring path (length prefix)))))
    (condition-case err
        (gptel-agent-discussion--git
         root "worktree" "add" "--quiet" "-b" branch "--" (file-local-name path) commit)
      (error
       ;; Remove only our empty reservation.  Never force-remove a checkout
       ;; or delete a branch: Git/hooks may have left recoverable work there.
       (when (and (file-directory-p path) (directory-empty-p path))
         (delete-directory path))
       (user-error "Could not create worktree %s (branch %s): %s"
                   path branch (error-message-string err))))
    (list :path (file-name-as-directory path) :branch branch :repository root
          :source-directory directory :base-commit commit)))

(defun gptel-agent-discussion--worktree-info (worktree)
  "Format WORKTREE's creation metadata and cleanup state."
  (format "worktree: %s\nworktree_branch: %s\nworktree_repository: %s\nworktree_source_directory: %s\nworktree_base_commit: %s\nworktree_status: %s\nworktree_branch_status: %s"
          (plist-get worktree :path) (plist-get worktree :branch)
          (plist-get worktree :repository) (plist-get worktree :source-directory)
          (plist-get worktree :base-commit)
          (if (plist-get worktree :removed) "removed" "retained")
          (if (plist-get worktree :branch-deleted) "deleted" "retained")))

(defun gptel-agent-discussion--in-worktree-p (file path)
  "Whether FILE is in PATH, without connecting to unrelated remote hosts."
  (and (stringp file)
       (equal (file-remote-p file) (file-remote-p path))
       (file-in-directory-p file path)))

(defun gptel-agent-discussion--owner-in-worktree-p (directory buffer path)
  "Whether an owner launched in DIRECTORY or currently in BUFFER uses PATH."
  (or (gptel-agent-discussion--in-worktree-p directory path)
      (and (buffer-live-p buffer)
           (gptel-agent-discussion--in-worktree-p
            (buffer-local-value 'default-directory buffer) path))))

(defun gptel-agent-discussion--check-worktree-idle (chat path)
  "Refuse cleanup of CHAT's PATH while Emacs still has unfinished work there."
  (unless (memq (gptel-agent-discussion--chat-state chat) '(idle failed cancelled closed))
    (user-error "Discussion is still running; wait for it to finish or close it first"))
  (when (gptel-agent-discussion--chat-review chat)
    (user-error "Resolve this discussion's pending file reviews before cleanup"))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and buffer-file-name (buffer-modified-p)
                 (gptel-agent-discussion--in-worktree-p buffer-file-name path))
        (user-error "Save or discard unsaved edits in %s before cleanup" (buffer-name)))
      (dolist (job gptel-agent--bash-jobs)
        (when (and (not (gptel-agent--bash-done job))
                   (gptel-agent-discussion--in-worktree-p
                    (gptel-agent--bash-directory job) path))
          (user-error "Stop foreground Bash in %s before cleanup" (buffer-name))))
      (when (and (or gptel-agent-discussion--self
                     gptel-agent-discussion--inbox
                     (gptel-agent-discussion--active-p gptel-agent-discussion--fsm))
                 (gptel-agent-discussion--in-worktree-p default-directory path))
        (when (or (gptel-agent-discussion--active-p gptel-agent-discussion--fsm)
                  gptel-agent-discussion--inbox)
          (user-error "Active or queued discussion work in %s prevents cleanup" (buffer-name)))
        (when (and gptel-agent-discussion--self
                   (not (eq gptel-agent-discussion--self chat)))
          (user-error "Close the other discussion in %s before cleanup" (buffer-name))))))
  ;; A run can be retrying with a terminal request FSM, or resume a saved
  ;; conversation without calling `gptel-request' at all.
  (maphash
   (lambda (_id run)
     (when (and (gptel-agent--run-active-p run)
                (gptel-agent-discussion--owner-in-worktree-p
                 (gptel-agent--run-directory run) (gptel-agent--run-child-buffer run) path))
       (user-error "Active Agent worker %s prevents cleanup" (gptel-agent--run-id run))))
   gptel-agent--runs)
  (maphash
   (lambda (fsm owner)
     (when (and (gptel-agent-discussion--active-p fsm)
                (gptel-agent-discussion--owner-in-worktree-p (cdr owner) (car owner) path))
       (user-error "Active gptel request in %s prevents cleanup"
                   (or (buffer-name (car owner)) "a killed buffer"))))
   gptel-agent-discussion--requests)
  (dolist (process (process-list))
    (when-let* ((job (process-get process 'gptel-agent-job)))
      (when (and (process-live-p process)
                 (gptel-agent-discussion--in-worktree-p (gptel-agent--job-directory job) path))
        (user-error "Stop background process %s before cleanup" (gptel-agent--job-id job))))))

(defun gptel-agent-discussion--cleanup-worktree (chat delete-branch)
  "Remove CHAT's generated worktree, optionally its branch with DELETE-BRANCH.
Never force Git removal or branch deletion.  Retain metadata and the transcript,
including on partial failure, so branch deletion can be retried separately."
  (unless (memq delete-branch '(nil t :json-false :null))
    (user-error "delete_branch must be a boolean"))
  (let* ((worktree (or (gptel-agent-discussion--chat-worktree chat)
                       (user-error "This discussion has no generated worktree")))
         (path (plist-get worktree :path))
         (repository (plist-get worktree :repository))
         (branch (plist-get worktree :branch)))
    (condition-case err
        (progn
          (unless (plist-get worktree :removed)
            (gptel-agent-discussion--check-worktree-idle chat path)
            ;; A detached HEAD could become unreachable after removal.  A
            ;; changed branch also warrants inspection instead of assuming the
            ;; original workspace still belongs exclusively to this task.
            (unless (equal (gptel-agent-discussion--git path "branch" "--show-current") branch)
              (user-error "Worktree is no longer on its created branch %s; inspect it before cleanup" branch))
            (gptel-agent-discussion--git
             repository "worktree" "remove" "--" (file-local-name (directory-file-name path)))
            (setf (gptel-agent-discussion--chat-worktree chat)
                  (setq worktree (plist-put worktree :removed t)))
            ;; Leave the editable transcript in an existing working directory.
            (when (buffer-live-p (gptel-agent-discussion--chat-buffer chat))
              (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
                (setq default-directory repository)))
            (gptel-agent-discussion--close chat))
          (when (and (eq delete-branch t) (not (plist-get worktree :branch-deleted)))
            (gptel-agent-discussion--git repository "branch" "-d" "--" branch)
            (setf (gptel-agent-discussion--chat-worktree chat)
                  (setq worktree (plist-put worktree :branch-deleted t)))))
      (error
       (user-error "%s\n%s" (error-message-string err)
                   (gptel-agent-discussion--status chat))))
    (gptel-agent-discussion--status chat)))

(defun gptel-agent-discussion--models ()
  "Return registered (NAME BACKEND MODEL) choices, as in gptel's model menu.
NAME includes the backend, so models offered by multiple backends and names
containing colons remain unambiguous.  Keep the original model symbols and
their metadata instead of interning their names."
  (gptel-agent--delegation-models))

(defun gptel-agent-discussion--create
    (owner config title prompt preset directory &optional worktree model parent-fsm extra-tools)
  "Create an independent chat for OWNER using CONFIG, TITLE and PROMPT.
Omitted or empty PRESET keeps inherited request settings.  Otherwise any
registered gptel PRESET overrides the settings it specifies.
MODEL, when nonempty, is a registered backend:model choice applied after
PRESET, including its hooks, overriding both backend and model.
DIRECTORY selects its working directory.  When WORKTREE is t, create a
new Git worktree from that directory and start the chat in its root.
PARENT-FSM supplies the managing request's tool policy ceiling.
EXTRA-TOOLS appends registered tool names or categories after the preset."
  (gptel-agent-discussion--nonempty title "title")
  (gptel-agent-discussion--nonempty prompt "prompt")
  (unless (memq worktree '(nil t :json-false :null))
    (user-error "worktree must be a boolean"))
  ;; Reject unknown names before allocating a worktree.  Resolve the actual
  ;; settings only once the child's final working directory is established.
  (let* ((preset-name
          (when (and preset (not (equal preset "")))
            (or (car (assoc preset gptel--known-presets))
                (and (stringp preset) (car (assq (intern-soft preset) gptel--known-presets)))
                (user-error "Cannot find gptel preset %S" preset))))
         (selection (gptel-agent--delegation-model model))
         (extra-tools (gptel-agent--extra-tools extra-tools))
         (directory (with-current-buffer owner
                      (gptel-agent-path-working-directory directory)))
         (worktree (and (eq worktree t)
                        (gptel-agent-discussion--make-worktree directory)))
         (directory (or (plist-get worktree :path) directory))
         (id (gptel-agent-discussion--id "discussion")))
    (let* ((buffer (gptel-agent--new-chat-buffer
                    (format "*gptel:%s*" (truncate-string-to-width title 70)) owner))
           (chat (gptel-agent-discussion--make-chat
                  :id id :title title :owner owner :buffer buffer :worktree worktree)))
      (condition-case err
          (with-current-buffer buffer
            (gptel-agent--child-buffer-created owner buffer 'discussion)
            (setq default-directory directory)
            (funcall gptel-default-mode)
            (dolist (entry config)
              (set (make-local-variable (car entry))
                   (if (consp (cdr entry)) (copy-tree (cdr entry)) (cdr entry))))
            (setq default-directory directory)
            ;; Inherit capabilities and identity, but no transcript, attachments,
            ;; sub-agent lifecycle, review ownership, or parent tool closures.
            (dolist (symbol '(gptel-agent--current-agent gptel-agent--registry-snapshot
                                                         gptel-agent--agent-snapshot gptel-agent--enabled-agents
                                                         gptel-agent--enabled-skills))
              ;; Captured request settings, including an explicit nil skill
              ;; selection, take precedence over subsequent owner changes.
              (when (and (boundp symbol) (not (assq symbol config)))
                (set (make-local-variable symbol)
                     (copy-tree (buffer-local-value symbol owner)))))
            (setq-local gptel-context nil gptel-use-context nil)
            (when preset-name
              (gptel--apply-preset
               (copy-tree (or (gptel-get-preset preset-name)
                              (user-error "Cannot find gptel preset %S in %s"
                                          preset-name default-directory)))
               (lambda (symbol value) (set (make-local-variable symbol) value))))
            (gptel-agent--append-extra-tools extra-tools)
            (when parent-fsm
              (gptel-agent-policy-inherit
               (gptel-agent-policy-request-ceiling parent-fsm)
               (plist-get (gptel-fsm-info parent-fsm) :agent-tool-policy-snapshot)))
            (when selection
              (setq-local gptel-backend (car selection)
                          gptel-model (cadr selection)))
            (when worktree
              (setq default-directory directory))
            (setq-local gptel-prompt-transform-functions
                        (copy-sequence gptel-prompt-transform-functions))
            (add-hook 'gptel-prompt-transform-functions
                      #'gptel-agent-discussion--localize t t)
            (setq-local gptel-agent-discussion--self chat
                        gptel-agent--child-chat-p t)
            (gptel-mode 1)
            (setq-local
                        ;; Strip parent-only closures even if a custom preset
                        ;; replaces the normal prompt transforms.
                        gptel-tools (cl-remove-if
                                     (lambda (tool)
                                       (member (gptel-agent--builtin-tool-name tool)
                                               '("MainChat" "Canvas")))
                                     gptel-tools))
            (add-hook 'kill-buffer-hook #'gptel-agent-discussion--kill nil t)
            (insert (gptel-prompt-prefix-string))
            (when worktree
              (insert "Git worktree created for this discussion:\n"
                      (gptel-agent-discussion--worktree-info worktree)
                      "\nStarts at the source HEAD commit; uncommitted and untracked files are not copied. The worktree and branch remain after this discussion closes.\n\n"))
            (insert "Message from the managing conversation:\n" prompt)
            (with-current-buffer owner
              (push chat gptel-agent-discussion--children))
            (let ((mark-active nil)) (gptel-send)))
        (error
         ;; A startup failure is an inspectable chat, not a hidden orphan.
         (with-current-buffer buffer
           (when (gptel-agent-discussion--active-p gptel-agent-discussion--fsm)
             (let ((gptel-agent-discussion--self nil)) (gptel-abort buffer))))
         (setf (gptel-agent-discussion--chat-state chat) 'failed
               (gptel-agent-discussion--chat-result chat) (error-message-string err))
         (with-current-buffer owner
           (cl-pushnew chat gptel-agent-discussion--children))
         (gptel-agent-discussion--emit chat 'failed (error-message-string err))))
      chat)))

(defun gptel-agent-discussion--inherited-tools (fsm)
  "Copy FSM's current tools for a child, without its skill pre-approvals."
  (let ((info (gptel-fsm-info fsm)))
    (mapcar
     (lambda (tool)
       (let* ((name (gptel-tool-name tool))
              (base (or (cl-find name (plist-get info :skill-base-tools)
                                 :key #'gptel-tool-name :test #'equal)
                        (cl-find name (plist-get info :skill-registry)
                                 :key #'gptel-tool-name :test #'equal)))
              (copy (gptel-agent--skill-copy-tool tool)))
         (when (and base (cl-find name (plist-get info :skill-tools)
                                      :key #'gptel-tool-name :test #'equal))
           (setf (gptel-tool-confirm copy) (gptel-tool-confirm base)))
         copy))
     (plist-get info :tools))))

(defun gptel-agent-discussion--dispatch-create
    (callback fsm config title prompt preset directory &optional worktree model extra-tools)
  "Create a chat from live owner FSM, then return its identity to CALLBACK.
CONFIG, TITLE, PROMPT, PRESET, DIRECTORY, WORKTREE, MODEL and EXTRA-TOOLS
describe the chat."
  (let ((result
         (condition-case err
             (progn
               (unless (gptel-agent-discussion--active-p fsm)
                 (user-error "The owning request has ended"))
               ;; Tools can be activated after the dispatcher was bound.  Use
               ;; the live request's complete list; an explicit child preset
               ;; can override it, and localization adds its reporting tool.
               (setq config (copy-alist config))
               (setf (alist-get 'gptel-tools config)
                     (gptel-agent-discussion--inherited-tools fsm))
               (let ((chat (gptel-agent-discussion--create
                            (plist-get (gptel-fsm-info fsm) :buffer)
                            config title prompt preset directory worktree model fsm extra-tools)))
                 (concat (gptel-agent-discussion--status chat)
                         "\nReplies and attention alerts stay in the discussion. Only an explicit DiscussionReport notifies you. Use send to ask for a report, or read to inspect its work and pending interactions. The user can open this buffer or M-x gptel-agent-discussions.")))
           (error (concat "Error: " (error-message-string err))))))
    (funcall callback result)))

(defun gptel-agent-discussion--report (chat fsm message)
  "Send MESSAGE chosen by CHAT's live FSM to its managing conversation."
  (condition-case err
      (progn
        (gptel-agent-discussion--nonempty message "message")
        (unless (gptel-agent-discussion--live-p chat fsm)
          (user-error "This discussion request has ended"))
        (unless (buffer-live-p (gptel-agent-discussion--chat-owner chat))
          (user-error "This discussion no longer has a managing conversation"))
        (gptel-agent-discussion--emit chat 'report message)
        "Report queued for the managing conversation. Ordinary replies remain in this discussion.")
    (error (concat "Error: " (error-message-string err)))))

(defun gptel-agent-discussion--send (chat message &optional source)
  "Queue MESSAGE for CHAT's current request or a follow-up turn.
SOURCE is `user' for direct user steering; otherwise it is the manager."
  (gptel-agent-discussion--nonempty message "message")
  (when (or (eq (gptel-agent-discussion--chat-state chat) 'closed)
            (not (buffer-live-p (gptel-agent-discussion--chat-buffer chat))))
    (user-error "This discussion is closed"))
  (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
    (setq gptel-agent-discussion--inbox
          (nconc gptel-agent-discussion--inbox
                 (list (list :kind 'message :text message :source source
                             :id (gptel-agent-discussion--id "message") :time (float-time))))
          gptel-agent-discussion--paused nil)
    (gptel-agent-discussion--schedule (current-buffer))
    (gptel-agent-discussion--refresh-list)
    (concat (gptel-agent-discussion--status chat)
            "\nMessage queued for the next safe request boundary or follow-up. Unsent user drafts are never submitted automatically.")))

(defun gptel-agent-discussion--read (chat offset)
  "Return CHAT's status, pending interactions and a transcript page at OFFSET."
  (setq offset (or offset 0))
  (unless (natnump offset) (user-error "offset must be a nonnegative character offset"))
  (concat
   (gptel-agent-discussion--status chat)
   (when (memq (gptel-agent-discussion--chat-state chat) '(failed cancelled))
     (concat "\nLast result:\n"
             (gptel-agent-discussion--clip
              (gptel--to-string (gptel-agent-discussion--chat-result chat)))))
   (when (gptel-agent-discussion--chat-review chat)
     (format "\nPending file reviews (path, revision): %S\nOpen this discussion's gptel-agent-review queue to review."
             (gptel-agent-discussion--chat-review chat)))
   (mapconcat (lambda (interaction)
                (format "\nrequest_id: %s\nkind: %s\n%s"
                        (gptel-agent-discussion--interaction-id interaction)
                        (gptel-agent-discussion--interaction-kind interaction)
                        (gptel-agent-discussion--clip
                         (gptel-agent-discussion--interaction-text interaction))))
              (gptel-agent-discussion--chat-pending chat) "")
   (if (buffer-live-p (gptel-agent-discussion--chat-buffer chat))
       (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
         (save-restriction
           (widen)
           (let* ((start (min (point-max) (+ (point-min) offset)))
                  (end (min (point-max) (+ start gptel-agent-discussion-report-limit))))
             (format "\ntranscript_offset: %d\nnext_offset: %s\n\n%s"
                     offset (if (< end (point-max)) (- end (point-min)) "end")
                     (buffer-substring-no-properties start end)))))
     (concat "\nLast result:\n" (gptel--to-string (gptel-agent-discussion--chat-result chat))))))

(defun gptel-agent-discussion--find-interaction (chat id kind)
  "Get pending interaction ID of KIND in CHAT, rejecting stale actions."
  (let ((interaction (cl-find id (gptel-agent-discussion--chat-pending chat)
                              :key #'gptel-agent-discussion--interaction-id :test #'equal)))
    (unless (and interaction (gptel-agent-discussion--pending interaction)
                 (eq kind (gptel-agent-discussion--interaction-kind interaction)))
      (user-error "No pending %s with request_id %S; it may already be resolved" kind id))
    interaction))

(defun gptel-agent-discussion--close (chat)
  "Stop monitoring CHAT, release its request, and retain its editable buffer."
  (unless (eq (gptel-agent-discussion--chat-state chat) 'closed)
    ;; Invalidate attention before aborting so old UI callbacks cannot restart it.
    (setf (gptel-agent-discussion--chat-state chat) 'closed)
    (gptel-agent-discussion--clear-interactions chat)
    (when (buffer-live-p (gptel-agent-discussion--chat-buffer chat))
      (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
        (setq gptel-agent--child-chat-p t
              gptel-agent-discussion--self nil
              gptel-agent-discussion--inbox nil
              gptel-agent-discussion--interrupted nil
              gptel-agent-discussion--paused t)
        (gptel-abort (current-buffer))
        ;; Closing retains the transcript but ends its explicit app grants.
        (when (bound-and-true-p gptel-agent-canvas--grant)
          (gptel-agent-canvas-disable))
        (when (bound-and-true-p gptel-agent-plan--active)
          (gptel-agent-plan--close))
        (when (timerp gptel-agent-discussion--timer)
          (cancel-timer gptel-agent-discussion--timer))
        (setq gptel-agent-discussion--timer nil)))
    (gptel-agent-discussion--emit chat 'closed "Discussion closed. Its transcript remains an ordinary editable gptel buffer.")
    ;; A close is not a report, but it can make an existing wait impossible.
    ;; Deliver after close/kill hooks unwind, without waking an idle owner.
    (when-let* ((owner (gptel-agent-discussion--chat-owner chat))
                ((buffer-live-p owner)))
      (with-current-buffer owner
        (when (cl-some #'gptel-agent-discussion--wait-closed-p
                       gptel-agent-discussion--waiters)
          (gptel-agent-discussion--schedule owner)))))
  ;; The owner's registry retains CHAT for listing and worktree management.
  ;; Release request data here: closing clears --self, so a later buffer kill
  ;; cannot find CHAT.  A live buffer still owns its editable transcript.
  (setf (gptel-agent-discussion--chat-fsm chat) nil
        (gptel-agent-discussion--chat-result chat) nil)
  (gptel-agent-discussion--status chat))

(defun gptel-agent-discussion--wait (callback fsm ids)
  "Wait up to 60 seconds for any selected discussion IDS in FSM's owner."
  (setq ids (or (append ids nil) (mapcar #'gptel-agent-discussion--chat-id
                                         gptel-agent-discussion--children)))
  (let ((chats (mapcar #'gptel-agent-discussion--owned ids)))
    (cond
     ((cl-some #'gptel-agent-discussion--chat-pending chats)
      (funcall callback
               (mapconcat (lambda (chat) (gptel-agent-discussion--read chat 0))
                          (cl-remove-if-not #'gptel-agent-discussion--chat-pending chats) "\n\n")))
     ((not (cl-some (lambda (chat)
                      (gptel-agent-discussion--live-p chat (gptel-agent-discussion--chat-fsm chat)))
                    chats))
      (funcall callback "status: no_eligible_work\nNo selected discussion has pending events or active work."))
     (t
      (let* ((owner (current-buffer))
             (waiter (list fsm ids callback nil)))
        (setf (nth 3 waiter)
              (run-at-time
               60 nil (lambda ()
                        (when (buffer-live-p owner)
                          (with-current-buffer owner
                            (when (memq waiter gptel-agent-discussion--waiters)
                              (gptel-agent-discussion--finish-waiter
                               waiter "status: timeout\nNo new discussion event within 60 seconds.")))))))
        (push waiter gptel-agent-discussion--waiters))))))

(defun gptel-agent-discussion--control
    (callback fsm action id message request-id ids offset &optional delete-branch)
  "Handle owned discussion ACTION from FSM and return a result to CALLBACK.
ID selects a chat; MESSAGE is input, REQUEST-ID selects an interaction,
IDS selects a wait set and OFFSET selects a transcript page.
DELETE-BRANCH optionally deletes the generated branch during cleanup."
  (let (result deferred)
    (condition-case err
        (let ((owner (plist-get (gptel-fsm-info fsm) :buffer)))
          (unless (and (buffer-live-p owner) (gptel-agent-discussion--active-p fsm))
            (user-error "No live owning request"))
          (with-current-buffer owner
            (setq result
                  (pcase action
                    ("list" (or (and gptel-agent-discussion--children
                                     (mapconcat #'gptel-agent-discussion--status
                                                (reverse gptel-agent-discussion--children) "\n\n"))
                                "No managed discussions."))
                    ("wait"
                     (mapc #'gptel-agent-discussion--owned (append ids nil))
                     (if-let* ((event (gptel-agent-discussion--take (append ids nil))))
                         (gptel-agent-discussion--event-text event)
                       (setq deferred t)
                       (gptel-agent-discussion--wait callback fsm ids)))
                    (_
                     (let ((chat (gptel-agent-discussion--owned id)))
                       (when (member action '("send" "answer"))
                         (when-let* ((ceiling (gptel-agent-policy-request-ceiling fsm))
                                     (child (gptel-agent-discussion--chat-buffer chat))
                                     ((buffer-live-p child)))
                           (with-current-buffer child
                             ;; A pending approval in an older turn may already
                             ;; hold its dispatch closure.  Let it settle before
                             ;; accepting instructions from a narrower parent.
                             (when (and (gptel-agent-discussion--active-p gptel-agent-discussion--fsm)
                                        (not (gptel-agent-policy-request-covers-p
                                              gptel-agent-discussion--fsm fsm)))
                               (user-error "Discussion is still running under a different tool policy"))
                             (gptel-agent-policy-inherit
                              ceiling (plist-get (gptel-fsm-info fsm) :agent-tool-policy-snapshot)))))
                       (pcase action
                         ("read" (gptel-agent-discussion--read chat offset))
                         ("send" (gptel-agent-discussion--send chat message))
                         ("close" (gptel-agent-discussion--close chat))
                         ("cleanup" (gptel-agent-discussion--cleanup-worktree chat delete-branch))
                         ("answer"
                          (gptel-agent-discussion--nonempty message "message")
                          (let* ((interaction (gptel-agent-discussion--find-interaction
                                               chat request-id 'question))
                                 (worker (gptel-agent-discussion--interaction-source-fsm interaction)))
                            (when (and worker (not (gptel-agent-policy-request-covers-p worker fsm)))
                              (user-error "Worker is still running under a different tool policy"))
                            (funcall (gptel-agent-discussion--interaction-callback interaction) message))
                          "Question answered.")
                         ;; Old request schemas may still contain these actions.
                         ;; Neither may resolve or relocate a child's approval.
                         ((or "request_approval" "reject")
                          (user-error "Approve or reject tool calls in discussion buffer %s"
                                      (buffer-name (gptel-agent-discussion--chat-buffer chat))))
                         (_ (user-error "Unknown DiscussionControl action %S" action)))))))))
      (error (setq result (concat "Error: " (error-message-string err)) deferred nil)))
    (unless deferred (funcall callback result))))

(defun gptel-agent-discussion--kill ()
  "Close this discussion and detach its independent children when its buffer dies."
  (when (timerp gptel-agent-discussion--timer) (cancel-timer gptel-agent-discussion--timer))
  (setq gptel-agent-discussion--timer nil gptel-agent-discussion--inbox nil)
  (gptel-agent-discussion--clear-waiters nil)
  ;; Children outlive the manager.  Detaching delivery leaves them usable.
  (dolist (chat gptel-agent-discussion--children)
    (setf (gptel-agent-discussion--chat-owner chat) nil))
  (when gptel-agent-discussion--self
    (gptel-agent-discussion--close gptel-agent-discussion--self)))
(put 'gptel-agent-discussion--kill 'permanent-local-hook t)

;;; User-facing buffer navigation

(defun gptel-agent-discussion--review-item (queue file)
  "Return a navigation target for the current revision of FILE in QUEUE."
  (pcase-let ((`(,revision ,time ,id) (gptel-agent-discussion--review-stamp file))
              (owner (gptel-agent-review--queue-owner queue)))
    (list :id id :kind 'review :time time :buffer owner
          :label (format "%s · revision %d" (plist-get file :path) revision)
          :visit
          (lambda ()
            (unless (and (buffer-live-p owner)
                         (eq queue (buffer-local-value 'gptel-agent-review--queue owner))
                         (memq file (gptel-agent-review--queue-files queue))
                         (eq 'pending (plist-get file :status))
                         (equal revision (plist-get file :revision)))
              (user-error "This file review has changed or ended"))
            (smv/gptel-ediff-open queue file)))))

(defun gptel-agent-discussion--draft-item (reason)
  "Return a navigation target for this inbox held by REASON."
  (let ((chat (current-buffer)) (event (car gptel-agent-discussion--inbox)))
    (list :id (or (plist-get event :id)
                  ;; Pre-ID messages can still be waiting after a restore.
                  (format "draft:%s" (if gptel-agent-discussion--self
                                         (gptel-agent-discussion--chat-id gptel-agent-discussion--self)
                                       (buffer-name))))
          :kind 'draft :time (plist-get event :time) :buffer chat
          :label (format "%d queued · %s" (length gptel-agent-discussion--inbox) reason)
          :visit
          (lambda ()
            (unless (and (buffer-live-p chat)
                         (with-current-buffer chat
                           (and (eq event (car gptel-agent-discussion--inbox))
                                (gptel-agent-discussion--blocked))))
              (user-error "These messages are no longer held"))
            (pop-to-buffer chat)
            (when (and (markerp gptel-agent-discussion--draft-start)
                       (eq (marker-buffer gptel-agent-discussion--draft-start) chat)
                       (<= (point-min) gptel-agent-discussion--draft-start (point-max)))
              (goto-char gptel-agent-discussion--draft-start))))))

(defun gptel-agent-discussion-attention-items ()
  "Return pending file reviews and blocked inboxes across live chats.
Each item has an ID, kind, label, buffer, optional time and a no-argument
visit function.  Visiting never accepts a review or sends a draft."
  (let (items)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (unless (buffer-base-buffer)
          (when-let* ((queue gptel-agent-review--queue)
                      ((eq buffer (gptel-agent-review--queue-owner queue))))
            (dolist (file (gptel-agent-review--queue-files queue))
              (when (eq (plist-get file :status) 'pending)
                (push (gptel-agent-discussion--review-item queue file) items))))
          (when-let* ((reason (gptel-agent-discussion--blocked)))
            (push (gptel-agent-discussion--draft-item reason) items)))))
    (nreverse items)))

(defun gptel-agent-discussion--ancestors ()
  "Return the current buffer's live discussion chain, root first."
  (let ((buffer (current-buffer)) owners)
    (while (and (buffer-live-p buffer) (not (memq buffer owners)))
      (push buffer owners)
      (setq buffer (with-current-buffer buffer (gptel-agent-discussion--owner))))
    owners))

(defun gptel-agent-discussion--tree ()
  "Return visible (CHAT . DEPTH) pairs in the current discussion list.
Follow live ownership for user navigation only.  DiscussionControl
continues to resolve direct children with `gptel-agent-discussion--owned'."
  (let ((pending (list (cons gptel-agent-discussion--list-owner 0))) rows)
    (while pending
      (pcase-let ((`(,item . ,depth) (pop pending)))
        (let ((buffer (if (bufferp item) item
                        (push (cons item (1- depth)) rows)
                        (gptel-agent-discussion--chat-buffer item))))
          (when (and (buffer-live-p buffer)
                     (or (bufferp item)
                         (not (member (gptel-agent-discussion--chat-id item)
                                      gptel-agent-discussion--collapsed))))
            ;; Children are stored newest first.  Pushing onto the stack
            ;; visits the oldest first and keeps siblings together.
            (dolist (chat (buffer-local-value 'gptel-agent-discussion--children buffer))
              (when (eq buffer (gptel-agent-discussion--chat-owner chat))
                (push (cons chat (1+ depth)) pending)))))))
    (nreverse rows)))

(defun gptel-agent-discussion--attention (chat)
  "Summarize pending file reviews and held messages in CHAT."
  (let ((buffer (gptel-agent-discussion--chat-buffer chat))
        (reviews (length (gptel-agent-discussion--chat-review chat))))
    (if (not (buffer-live-p buffer)) ""
      (with-current-buffer buffer
        ;; The management tool also tracks revisions awaiting a response
        ;; to feedback. Only files awaiting a decision belong in this row.
        (when (and gptel-agent-review--queue
                   (eq buffer (gptel-agent-review--queue-owner gptel-agent-review--queue)))
          (setq reviews (cl-count 'pending (gptel-agent-review--queue-files gptel-agent-review--queue)
                                  :key (lambda (file) (plist-get file :status)))))
        (string-join
         (delq nil
               (list (when (> reviews 0) (format "%d review%s" reviews (if (= reviews 1) "" "s")))
                     (when-let* ((reason (gptel-agent-discussion--blocked)))
                       (format "%d held (%s)" (length gptel-agent-discussion--inbox) reason))))
         " · ")))))

(defun gptel-agent-discussion--row (entry)
  "Format a visible discussion tree ENTRY."
  (let* ((chat (car entry))
         (id (gptel-agent-discussion--chat-id chat))
         (buffer (gptel-agent-discussion--chat-buffer chat))
         (children (and (buffer-live-p buffer)
                        (buffer-local-value 'gptel-agent-discussion--children buffer)))
         (interrupted (and (buffer-live-p buffer)
                           (buffer-local-value 'gptel-agent-discussion--interrupted buffer))))
    (list id (vector
              (concat (make-string (* 2 (cdr entry)) ?\s)
                      (cond ((not children) "  ")
                            ((member id gptel-agent-discussion--collapsed) "+ ")
                            (t "- "))
                      (gptel-agent-discussion--chat-title chat))
              (if interrupted (propertize "interrupted" 'face 'warning)
                (symbol-name (gptel-agent-discussion--chat-state chat)))
              (gptel-agent-discussion--attention chat)
              (number-to-string (gptel-agent-discussion--chat-turn chat))
              (or (buffer-name buffer) "(killed)") id))))

(defun gptel-agent-discussion--refresh-list ()
  "Refresh open lists that include this owner's children."
  (dolist (owner (gptel-agent-discussion--ancestors))
    (when-let* ((list-buffer (buffer-local-value 'gptel-agent-discussion--list-buffer owner))
                ((buffer-live-p list-buffer)))
      (with-current-buffer list-buffer
        (when (eq gptel-agent-discussion--list-owner owner)
          (setq tabulated-list-entries
                (mapcar #'gptel-agent-discussion--row (gptel-agent-discussion--tree)))
          (tabulated-list-print t))))))

(define-derived-mode gptel-agent-discussions-mode tabulated-list-mode "Discussions"
  "Browse a discussion tree.  TAB folds, RET opens and ^ visits the manager."
  (setq tabulated-list-format [("Discussion" 32 nil) ("Status" 22 nil)
                              ("Attention" 32 nil)
                              ("Turn" 6 nil) ("Buffer" 38 nil) ("ID" 0 nil)])
  (setq tabulated-list-padding 2)
  (add-hook 'tabulated-list-revert-hook
            (lambda ()
              (when (buffer-live-p gptel-agent-discussion--list-owner)
                (with-current-buffer gptel-agent-discussion--list-owner
                  (gptel-agent-discussion--refresh-list)))) nil t)
  (tabulated-list-init-header))

(defun gptel-agent-discussion--selected ()
  "Return the discussion on the list's current row."
  (let ((id (tabulated-list-get-id)))
    (unless (and id (buffer-live-p gptel-agent-discussion--list-owner))
      (user-error "No discussion at point"))
    ;; Recheck membership in case an owner was killed or a chat detached.
    (or (car (cl-find id (gptel-agent-discussion--tree)
                      :key (lambda (row) (gptel-agent-discussion--chat-id (car row)))
                      :test #'equal))
        (user-error "Discussion is no longer in this tree. Refresh with g"))))

(defun gptel-agent-discussion-toggle-children ()
  "Fold or unfold the selected discussion's descendants."
  (interactive)
  (let* ((chat (gptel-agent-discussion--selected))
         (buffer (gptel-agent-discussion--chat-buffer chat))
         (id (gptel-agent-discussion--chat-id chat)))
    (unless (and (buffer-live-p buffer)
                 (buffer-local-value 'gptel-agent-discussion--children buffer))
      (user-error "This discussion has no children"))
    (if (member id gptel-agent-discussion--collapsed)
        (setq gptel-agent-discussion--collapsed (delete id gptel-agent-discussion--collapsed))
      (push id gptel-agent-discussion--collapsed))
    (with-current-buffer gptel-agent-discussion--list-owner
      (gptel-agent-discussion--refresh-list))))

(defun gptel-agent-discussion-open-parent ()
  "Open the conversation managing the selected discussion."
  (interactive)
  (pop-to-buffer (gptel-agent-discussion--chat-owner (gptel-agent-discussion--selected))))

(defun gptel-agent-discussion-open ()
  "Open the selected discussion as an ordinary gptel buffer."
  (interactive)
  (let ((buffer (gptel-agent-discussion--chat-buffer (gptel-agent-discussion--selected))))
    (unless (buffer-live-p buffer) (user-error "The discussion buffer was killed"))
    (pop-to-buffer buffer)))

(defun gptel-agent-discussion-send (message)
  "Send MESSAGE to this discussion, or the selected list entry, at a safe boundary."
  (interactive (list (read-string "Message to discussion: ")))
  (let ((chat (or gptel-agent-discussion--self
                  (and (derived-mode-p 'gptel-agent-discussions-mode)
                       (gptel-agent-discussion--selected)))))
    (unless chat (user-error "Open a discussion or select it with M-x gptel-agent-discussions"))
    (message "%s" (gptel-agent-discussion--send chat message 'user))))

(defun gptel-agent-discussion-close ()
  "Close the selected managed discussion, keeping its transcript."
  (interactive)
  (gptel-agent-discussion--close (gptel-agent-discussion--selected)))

;;;###autoload
(defun gptel-agent-discussions ()
  "Show all nested discussions in this conversation's family."
  (interactive)
  (let* ((owner (car (gptel-agent-discussion--ancestors)))
         (buffer (with-current-buffer owner
                   (unless (buffer-live-p gptel-agent-discussion--list-buffer)
                     (setq gptel-agent-discussion--list-buffer
                           (generate-new-buffer (format "*Discussions: %s*" (buffer-name owner)))))
                   gptel-agent-discussion--list-buffer)))
    (with-current-buffer buffer
      (gptel-agent-discussions-mode)
      (setq gptel-agent-discussion--list-owner owner))
    (with-current-buffer owner (gptel-agent-discussion--refresh-list))
    (pop-to-buffer buffer)))

(defun gptel-agent-discussion-resume ()
  "Resume automatic discussion delivery after abort/error or a discarded draft.
Widen the buffer first so automatic turns include the full conversation.
If a draft remains, send it explicitly with `gptel-send' instead."
  (interactive)
  (when (buffer-narrowed-p)
    (user-error "Widen the buffer before resuming automatic discussion delivery"))
  (when gptel-agent-discussion--interrupted
    (unless gptel-agent-discussion--inbox
      (user-error "Request interrupted with no queued messages. Start a new turn with gptel-send"))
    (unless (markerp gptel-agent-discussion--draft-start)
      (user-error "Cannot identify the last sent prompt. Review the text and use gptel-send")))
  (when (gptel-agent-discussion--draft-p)
    (user-error "An unsent draft remains; send it with gptel-send, or clear it first"))
  (setq gptel-agent-discussion--paused nil)
  (gptel-agent-discussion--schedule (current-buffer)))

(define-key gptel-agent-discussions-mode-map (kbd "RET") #'gptel-agent-discussion-open)
(define-key gptel-agent-discussions-mode-map (kbd "TAB") #'gptel-agent-discussion-toggle-children)
(define-key gptel-agent-discussions-mode-map (kbd "^") #'gptel-agent-discussion-open-parent)
(define-key gptel-agent-discussions-mode-map (kbd "s") #'gptel-agent-discussion-send)
(define-key gptel-agent-discussions-mode-map (kbd "c") #'gptel-agent-discussion-close)

(gptel-make-tool
 :name "Discussion"
 :description "Create an independent, ordinary editable gptel conversation. Choose a preset suited to the child's task even when the user has not named one. If your role or tools do not support the requested modifications, directly create the requested discussion with an implementation-capable preset instead of inheriting your restrictions. It starts with only your prompt and can outlive this turn. Use worktree=true only when the user explicitly requests a Git worktree or isolated Git workspace; otherwise omit it or use false. Do not prefer worktrees by default. Returns immediately with discussion_id and buffer name. Replies, questions, approvals, failures and review notices stay in the child; only an explicit DiscussionReport notifies you. Ask for a report in your prompt or with DiscussionControl send when you need an answer, or use read to inspect its work and pending interactions. The user can interact directly in the buffer. Use Agent for bounded subagent tasks."
 :function (lambda (callback &rest _) (funcall callback "Error: Discussion needs a request-local dispatcher."))
 :args '((:name "title" :type string :description "Short discussion title.")
         (:name "prompt" :type string :description "Self-contained opening message; parent transcript is not copied.")
         (:name "preset" :type string :optional t :description "Honor a preset explicitly requested by the user. Otherwise choose an appropriate name from the available presets yourself; do not wait for the user to name one. For modifications outside your role or tools, select an implementation-capable preset, such as gptel-agent when available, rather than inheriting a read-only planning or explanation role. Omit or leave empty only when your current role and settings suit the child's task, or the user explicitly requests inheritance. Any registered gptel preset is supported, including user-defined presets outside gptel-agent. Its specified settings override inherited values; unspecified settings remain inherited.")
         (:name "directory" :type string :optional t :description "Existing working directory, including a different project. Relative paths resolve against the calling chat's directory. Omit or leave empty to inherit that directory. With worktree=true, selects the source Git repository. The child discovers its own project instructions.")
         (:name "worktree" :type boolean :optional t :description "Set true only when the user explicitly requests a Git worktree or isolated Git workspace. A general coding or delegation request does not authorize this option. Otherwise omit or use false to keep the existing directory. Creates a randomly named Git worktree and new branch from the selected directory's HEAD, then starts the child at the worktree root. Requires a Git working repository with a commit. The worktree is a sibling of the source repository; uncommitted and untracked files are not copied. Returns its path, branch, source repository/directory and starting commit. Closing the discussion retains the worktree and branch.")
         (:name "model" :type string :optional t :description "Optional model override. Honor the user's requested model by selecting its exact backend:model entry from the available gptel models. This selects both the backend and model after applying the preset, overriding any model/backend it specifies. Omit or leave empty to keep the preset's or inherited model/backend. Applies only to this discussion; sub-agent model configuration is separate.")
         (:name "extra_tools" :type array :items (:type string) :optional t :description "Optional registered gptel tool names or categories to append after applying the preset and its hooks. Existing tools remain unchanged and duplicate exposed names are not added. Omit, use null, or pass an empty array to keep the usual tools. Added tools retain their normal confirmations and inherited tool policy restrictions; this does not enable tool use when the preset disables it. MainChat remains unavailable in children."))
 :category "gptel-agent" :async t :include t :confirm t)

(gptel-make-tool
 :name "DiscussionReport"
 :description "Send a concise message to this discussion's managing conversation. Ordinary replies are local and are NEVER forwarded automatically. Use this tool for requested answers, substantive findings, or blockers the manager can act on. Do not report merely that you are asking or waiting for user input, clarification, permission, tool approval, or file review, including before the interaction becomes pending. Keep those notices in this discussion; local controls and echo-area notices already alert the user. Do not ask the manager to relay them. Do not routinely forward direct user exchanges, acknowledgements, or every completed turn. A report may start a model request in the managing conversation. No discussion_id is needed: this reports only to your own manager."
 :function (lambda (&rest _) "Error: DiscussionReport is available only in a live managed discussion.")
 :args '((:name "message" :type string :description "A requested answer, substantive finding, or blocker the manager can act on. Exclude notices about asking or waiting for user interaction."))
 :category "gptel-agent" :include t)

(gptel-make-tool
 :name "DiscussionControl"
 :description "Manage only discussions created by this conversation. list/read inspect without consuming reports; read pages the editable transcript with a zero-based character offset and shows pending questions, approvals, reviews and failures. send steers running work at a safe boundary or starts a follow-up when idle; ask the child to report back when you need an answer. Replies and attention alerts are not forwarded automatically. wait consumes the next explicit report for any selected IDs (60 second maximum), or shows already pending interactions; silent completion does not produce an event. answer resolves a pending question using its request_id. Tool approvals stay in the child discussion: only the user can approve or reject them there, and an echo-area notice identifies the buffer. close aborts the current turn and ends monitoring, preserving the ordinary chat buffer and worktree. cleanup removes a finished discussion's generated worktree and closes monitoring, retaining the transcript; delete_branch optionally deletes its created branch. Integrate finished work before cleanup. Active work, unsaved edits, pending reviews, dirty or locked worktrees and Git's unsafe branch deletions are refused; nothing is forced. A branch deletion failure leaves the worktree removed and branch retained; retry cleanup after integration. User actions can resolve interactions first: stale IDs return errors. Unsent drafts defer automatic sending."
 :function (lambda (callback &rest _) (funcall callback "Error: DiscussionControl needs a request-local dispatcher."))
 :args '((:name "action" :type string :enum ["list" "read" "send" "wait" "answer" "close" "cleanup"])
         (:name "discussion_id" :type string :optional t :description "Required except for list/wait.")
         (:name "message" :type string :optional t :description "Message for send or answer (include every question's answer).")
         (:name "request_id" :type string :optional t :description "Exact pending question ID for answer.")
         (:name "discussion_ids" :type array :items (:type string) :optional t :description "Optional wait selection; defaults to all owned discussions.")
         (:name "offset" :type integer :optional t :description "Zero-based transcript character offset for read; defaults to 0.")
         (:name "delete_branch" :type boolean :optional t :description "Only for cleanup. Omit or use false to keep the created branch. True also attempts git branch -d after removing the worktree; unmerged or checked-out branches are retained with an error. Cleanup can be retried after integration. Never forces deletion."))
 :category "gptel-agent" :async t :include t)

(add-hook 'gptel-prompt-transform-functions #'gptel-agent-discussion--localize t)
(add-hook 'gptel-agent-question-functions #'gptel-agent-discussion--question)
(advice-add 'gptel-request :around #'gptel-agent-discussion--guard-request)
(advice-add 'gptel-request :around #'gptel-agent-discussion--track-request)
(advice-add 'gptel-send :around #'gptel-agent-discussion--guard-send)
(advice-add 'gptel--accept-tool-calls :around #'gptel-agent-discussion--guard-approval)
(advice-add 'gptel--reject-tool-calls :around #'gptel-agent-discussion--cancel-approval)
(advice-add 'gptel--display-tool-calls :around #'gptel-agent-discussion--descendant-approval)
(advice-add 'gptel-agent-review--refresh :after #'gptel-agent-discussion--review)
(advice-add 'gptel-agent-review--close :after #'gptel-agent-discussion--review-closed)

(provide 'gptel-agent-discussion)
;;; gptel-agent-discussion.el ends here
