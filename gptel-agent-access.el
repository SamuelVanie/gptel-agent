;;; gptel-agent-access.el --- Approval for outside paths -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Outside file operations use the ordinary tool approval callback.  Hold their
;; pre-tool hooks too: review hooks can read, stage and apply files themselves.
;; Approval belongs to one call unless the user explicitly grants outside
;; access to its owning conversation, until revoked or its directory changes.

;;; Code:

(require 'gptel-agent-instructions)
(require 'gptel-agent-policy-request)

(declare-function gptel-agent--supervision-allow-outside-reads "gptel-agent-tools")
(declare-function gptel-agent-supervision-request-live-p "gptel-agent-tools")

(defvar gptel-agent-access--approved nil
  "Exact canonical paths authorized while executing one outside operation.")

(defvar gptel-agent-access--remember nil
  "Outside access to remember while accepting calls: t or a canonical folder.")

(defvar-local gptel-agent-access--grant nil
  "Working directory and its canonical path when outside access was granted.
This conversation-only grant is neither inherited nor saved to disk.")

(defvar-local gptel-agent-access--folders nil
  "Canonical directories restricting a live grant, or nil for all paths.")

(defun gptel-agent-access--granted-p (&rest _)
  "Whether this conversation still has a valid outside-access grant.
Also refresh the grant after instruction boundary initialization."
  (when gptel-agent-access--grant
    (unless (and (equal (car gptel-agent-access--grant) default-directory)
                 (equal (cdr gptel-agent-access--grant)
                        (file-truename default-directory)))
      (setq gptel-agent-access--grant nil gptel-agent-access--folders nil)))
  (and gptel-agent-access--grant t))

(defun gptel-agent-access--allowed-p (path)
  "Whether canonical PATH is covered by this chat's current file access.
Call `gptel-agent-instructions--initialize' first to refresh the grant."
  (or (gptel-agent-instructions--inside-p path gptel-agent-instructions--boundary)
      (and gptel-agent-access--grant
           (or (null gptel-agent-access--folders)
               (cl-some (lambda (folder) (gptel-agent-instructions--inside-p path folder))
                        gptel-agent-access--folders)))))

(defun gptel-agent-access--request-folders (name paths)
  "Return the outside folders a user may remember for NAME's resolved PATHS.
Use the directory itself for directory tools, the parent for a file.
Never offer a filesystem root as a limited grant."
  (delete-dups
   (cl-loop for path in paths
            for folder = (if (or (member name '("Glob" "Mkdir" "Rmdir"))
                                 (and (member name '("Read" "PathInfo" "Grep"))
                                      (file-directory-p path)))
                             (file-name-as-directory path)
                           (file-name-directory path))
            unless (or (gptel-agent-access--allowed-p path)
                       (equal folder (file-name-directory (directory-file-name folder))))
            collect folder)))

(defun gptel-agent-outside-folders (calls info)
  "Return the canonical folders offered by pending CALLS from request INFO."
  (delete-dups
   (cl-loop for item in (plist-get info :tool-use)
            when (and (plist-get item :agent-access-pending)
                      (not (plist-get item :result))
                      (cl-some (lambda (call)
                                 (and (eq (cadr call) (plist-get item :args))
                                      (equal (gptel-tool-name (car call)) (plist-get item :name))))
                               calls))
            append (plist-get item :agent-access-folders))))

(defun gptel-agent-allow-outside-folder (folder calls &optional ov)
  "Accept pending CALLS, remembering only the requested FOLDER and its subtree.
OV is the native approval overlay.  Only a validated outside operation
whose preview offered this folder can grant access in its owning chat.
The same lifetime and review rules as `gptel-agent-allow-outside-access'
apply."
  (unless (and calls (stringp folder)) (user-error "Select a pending outside folder"))
  (let ((gptel-agent-access--remember folder))
    (gptel--accept-tool-calls calls ov)))

;;;###autoload
(defun gptel-agent-allow-outside-access (&optional calls ov)
  "Accept pending CALLS and allow future outside paths in their owning chats.
OV is the native tool approval overlay.  Only a valid outside file-call
approval can grant access.  Each grant lasts until its chat buffer closes,
its working directory changes, or `gptel-agent-revoke-outside-access' runs.
Ordinary tool confirmations and file reviews still apply."
  (interactive (pcase-let ((`(,calls . ,ov)
                           (get-char-property-and-overlay (point) 'gptel-tool)))
                 (list calls ov)))
  (unless calls (user-error "No pending tool calls at point"))
  (let ((gptel-agent-access--remember t))
    (gptel--accept-tool-calls calls ov)))

;;;###autoload
(defun gptel-agent-revoke-outside-access ()
  "Require outside file-call approvals again in the current conversation."
  (interactive)
  (setq gptel-agent-access--grant nil gptel-agent-access--folders nil)
  (message "Outside file operations in %s require approval again" (buffer-name)))

(defun gptel-agent-access--check-paths (paths)
  "Require approval for resolved edit entry PATHS before preparation or apply."
  (unless (bound-and-true-p gptel-agent--result-file-scope)
    (gptel-agent-instructions--initialize)
    (dolist (path paths)
      (setq path (gptel-agent-edit--entry-path path))
      (unless (or (gptel-agent-access--allowed-p path)
                  (member path gptel-agent-access--approved))
        (error "Outside file operation requires approval; submit a fresh tool call: %s" path)))))

(defun gptel-agent-access--paths (name args &optional guarded)
  "Return canonical local paths for file tool NAME and ARGS.
GUARDED requests also resolve the final symlink of shared instruction files."
  (dolist (key '(:path :file_path :root_directory :directory_path))
    (when-let* ((path (plist-get args key)))
      (when (and (stringp path) (file-remote-p path))
        (error "File tools do not support remote targets: %s" path))))
  (if (member name '("Edit" "Insert" "Write")) (gptel-agent-edit-targets name args)
    (let* ((path (pcase name
                   ("Read" (plist-get args :file_path))
                   ("Glob" (or (plist-get args :root_directory) "."))
                   ((or "Mkdir" "Rmdir") (plist-get args :directory_path))
                   (_ (plist-get args :path))))
           (read (equal name "Read")))
      (unless (and (stringp path) (not (string-empty-p path)))
        (error "File tool requires a nonempty target path"))
      (if-let* ((staged (and read (gptel-agent-edit--staged-read path))))
          (list (plist-get staged :path))
        (when (and read (not guarded) gptel-agent-use-project-instructions
                   (equal (file-name-nondirectory path) "AGENTS.md"))
          (setq path (file-name-directory (expand-file-name path))))
        (let ((target (let (file-name-handler-alist) (file-truename (expand-file-name path)))))
          (when (file-remote-p target) (error "File tools do not support remote targets: %s" target))
          (list target))))))

(defun gptel-agent-access--outside-p (name args &optional fsm)
  "Whether NAME/ARGS requires outside access approval for request FSM."
  (when (and (member name gptel-agent-instructions--file-tools)
             (or (null fsm) (gptel-agent--find-builtin-tool name (plist-get (gptel-fsm-info fsm) :tools)))
             (not (bound-and-true-p gptel-agent--result-file-scope)))
    (gptel-agent-instructions--initialize)
    ;; Validate targets even when outside access has already been granted.
    (let* ((guarded (and fsm (gptel-agent-policy-request-ceiling fsm)))
           (paths (gptel-agent-access--paths name args guarded))
           (read-field (pcase name
                         ("Read" :file_path) ("Glob" :root_directory)
                         ((or "Grep" "PathInfo") :path)))
           (scope (and fsm (plist-get (gptel-fsm-info fsm) :agent-supervision))))
      (or
       ;; User hooks can open the on-disk operand independently of review.
       ;; Retain its own authorization when the staged and disk paths differ.
       (and gptel-agent-edit--preflight-disk-hooks
            (member name '("Read" "Edit" "Write" "Insert"))
            (let (gptel-agent-edit--preflight-changes gptel-agent-edit--preflight-disk-hooks)
              (gptel-agent-access--outside-p name args fsm)))
       (and (not (and guarded read-field
                     (gptel-agent-policy-request-allows-p fsm name args read-field)
                     (let ((target (car paths)))
                       (or (equal (expand-file-name (plist-get args read-field)) target)
                           (gptel-agent-policy-request-allows-p
                            fsm name (plist-put (copy-sequence args) read-field target)
                            read-field)))))
           (not (and scope read-field
                     (gptel-agent--supervision-allow-outside-reads scope)
                     (gptel-agent-supervision-request-live-p scope fsm)))
           (not (cl-every #'gptel-agent-access--allowed-p paths)))))))

(defun gptel-agent-access--scan (fsm)
  "Mark outside calls in FSM before instruction discovery and review hooks."
  (let ((info (gptel-fsm-info fsm)))
    (with-current-buffer (plist-get info :buffer)
      (dolist (call (plist-get info :tool-use))
        (unless (plist-get call :result)
          (condition-case err
              (when (gptel-agent-access--outside-p
                     (plist-get call :name) (plist-get call :args) fsm)
                (dolist (key '(:confirm :agent-access-pending :agent-access-used))
                  (unless (plist-member call key) (nconc call (list key nil))))
                (setf (plist-get call :confirm) t
                      (plist-get call :agent-access-pending) t)
                ;; Absolute arguments keep the normal preview unambiguous,
                ;; including when a worker's approval appears in its parent.
                (let ((args (copy-tree (plist-get call :args) t)))
                  (dolist (key '(:path :file_path :root_directory :directory_path))
                    (when-let* ((path (plist-get args key))
                                ((and (stringp path) (not (string-empty-p path)))))
                      (setf (plist-get args key) (expand-file-name path))))
                  ;; Keep a permitted literal relative argument when converting
                  ;; it for display would change the policy's admission.
                  (when (or (not (gptel-agent-policy-request-ceiling fsm))
                            (gptel-agent-policy-request-allows-p fsm (plist-get call :name) args))
                    (gptel--inject-tool-call (plist-get info :backend) (plist-get info :data)
                                             call (list :args args))
                    (setf (plist-get call :args) args))))
            (error
             (unless (plist-member call :error) (nconc call (list :error nil)))
             (setf (plist-get call :error) t)
             (gptel--process-tool-call
              fsm (cl-find (plist-get call :name) (plist-get info :tools)
                           :key #'gptel-tool-name :test #'equal)
              call (concat "Error: " (error-message-string err))))))))))

(defun gptel-agent-access--pre-tool (original fsm)
  "Hold outside calls' hooks while ORIGINAL prepares FSM."
  (gptel-agent-access--scan fsm)
  (with-current-buffer (plist-get (gptel-fsm-info fsm) :buffer)
    (let* ((hooks (cl-mapcan (lambda (hook)
                               (if (eq hook t) (copy-sequence (default-value 'gptel-pre-tool-call-functions))
                                 (list hook)))
                             gptel-pre-tool-call-functions))
           (gptel-pre-tool-call-functions
            (mapcar (lambda (hook)
                      (lambda (call)
                        (unless (gptel-agent-access--outside-p
                                 (plist-get call :name) (plist-get call :args) fsm)
                          (funcall hook call))))
                    hooks)))
      (funcall original fsm))))

(defun gptel-agent-access--run-hooks (fsm name args)
  "Run deferred hooks for approved NAME/ARGS in FSM; return an early result."
  (let* ((info (gptel-fsm-info fsm))
         (input (list :name name :args args :buffer (buffer-name)
                      :backend (plist-get info :backend) :model (plist-get info :model)))
         result)
    (run-hook-wrapped
     'gptel-pre-tool-call-functions
     (lambda (hook)
       (let ((reply (funcall hook (copy-tree input t))))
         (when (or (plist-get reply :stop) (plist-get reply :block))
           (error "%s" (or (plist-get reply :stop-reason)
                           (plist-get reply :block) "Operation stopped by a tool hook")))
         (when (or (and (plist-get reply :name) (not (equal name (plist-get reply :name))))
                   (and (plist-get reply :args) (not (equal args (plist-get reply :args)))))
           (error "Approved operation changed in a tool hook; submit a fresh call"))
         (setq result (plist-get reply :result)))))
    result))

(defun gptel-agent-access--pending-p (fsm call)
  "Whether CALL is still awaiting a result in FSM's current tool batch."
  (and (eq (gptel-fsm-state fsm) 'TOOL)
       (memq call (plist-get (gptel-fsm-info fsm) :tool-use))
       (not (plist-get call :result))
       (not (plist-get call :agent-access-used))))

(defun gptel-agent-access--check-directory (name directory)
  "Require NAME's saved DIRECTORY and canonical target in the current chat."
  (unless (and (equal default-directory (car directory))
               (equal (file-truename default-directory) (cdr directory)))
    (error "%s working directory changed since approval was requested. Submit a fresh call" name)))

(defun gptel-agent-access--check-confirmation (fsm name args)
  "Recheck NAME and ARGS in FSM's owner after a delayed confirmation."
  (when-let* ((directory (plist-get (gptel-fsm-info fsm) :agent-file-approval-directory)))
    (gptel-agent-access--check-directory name directory)
    ;; Protected confirmations already check the exact named arguments.
    ;; An unprotected local path can also change in Inspect or via a symlink.
    (when (and (not gptel-agent-access--approved)
               (not (gptel-agent-policy-request-ceiling fsm))
               (gptel-agent-access--outside-p name args fsm))
      (error "%s target now requires outside approval. Submit a fresh call" name))))

(defun gptel-agent-access--async-approval (fsm call execute)
  "Deliver errors from EXECUTE to FSM's pending asynchronous CALL once.
Native gptel catches synchronous tool errors only.  Do not convert an
error from the result callback itself into another tool result."
  (lambda (callback &rest supplied)
    (when (gptel-agent-access--pending-p fsm call)
      (let* (finished
             (done (lambda (result)
                     (unless finished
                       (setq finished t)
                       (funcall callback result)))))
        (condition-case err
            (apply execute done supplied)
          (error
           (if finished (signal (car err) (cdr err))
             (funcall done (concat "Error: " (error-message-string err))))))))))

(defun gptel-agent-access--approval (fsm pending call)
  "Wrap PENDING's tool with a single-use approval for FSM's CALL."
  (let* ((tool (car pending)) (copy (gptel--copy-tool tool))
         (name (gptel-tool-name tool))
         (args (copy-tree (cadr pending) t))
         (values (gptel--map-tool-args tool args))
         (owner (plist-get (gptel-fsm-info fsm) :buffer))
         (directory (plist-get (gptel-fsm-info fsm) :agent-file-approval-directory))
         (guarded (gptel-agent-policy-request-ceiling fsm))
         (paths (with-current-buffer owner (gptel-agent-access--paths name args guarded)))
         (folders (with-current-buffer owner (gptel-agent-access--request-folders name paths)))
         (links (and (equal name "Edit") (mapcar #'file-symlink-p paths)))
         used)
    ;; Publish only the directories frozen into this single-use approval.
    (unless (plist-member call :agent-access-folders) (nconc call (list :agent-access-folders nil)))
    (setf (plist-get call :agent-access-folders) folders)
    (setf (gptel-tool-function copy)
          (lambda (&rest supplied)
            (let* (gptel-agent-edit--preflight-changes gptel-agent-edit--preflight-disk-hooks
                   (callback (and (gptel-tool-async tool) (pop supplied)))
                   (result
                    (progn
                      (unless (and (not used) (gptel-agent-access--pending-p fsm call)
                                   (gptel-agent-instructions--live-p fsm))
                        (error "This file-operation approval is no longer pending"))
                      (setq used t)
                      (setf (plist-get call :agent-access-used) t)
                      (with-current-buffer owner
                        (gptel-agent-access--check-directory name directory)
                        (unless (and (equal supplied values)
                                     (equal (gptel-agent-access--paths name args guarded) paths)
                                     (or (not links) (equal links (mapcar #'file-symlink-p paths))))
                          (error "Approved operation or target changed; submit a fresh call"))
                        ;; Remember only after validating the live approval,
                        ;; but before instruction discovery can defer the call.
                        (cond
                         ((eq gptel-agent-access--remember t)
                          (setq gptel-agent-access--grant (copy-tree directory)
                                gptel-agent-access--folders nil))
                         ((and (member gptel-agent-access--remember folders)
                               (or (not (gptel-agent-access--granted-p))
                                   gptel-agent-access--folders))
                          (cl-pushnew gptel-agent-access--remember
                                      gptel-agent-access--folders :test #'equal)
                          (unless gptel-agent-access--grant
                            (setq gptel-agent-access--grant (copy-tree directory)))))
                        (let ((gptel-agent-access--remember nil)
                              (gptel-agent-access--approved paths)
                              (gptel-agent-instructions--request fsm))
                          (when (gptel-agent-instructions--enabled-p fsm)
                            (let ((dirs (gptel-agent-instructions--tool-targets name args)))
                              (gptel-agent-instructions--extend fsm dirs)
                              (gptel-agent-instructions--records dirs)
                              (when (member name gptel-agent-instructions--mutating-tools)
                                (gptel-agent-instructions--guard-directories fsm dirs))))
                          (or (gptel-agent-access--run-hooks fsm name args)
                              (if callback
                                  (progn (apply (gptel-tool-function tool) callback supplied)
                                         :agent-access-async)
                                (apply (gptel-tool-function tool) supplied))))))))
              (if callback
                  (unless (eq result :agent-access-async) (funcall callback result))
                result))))
    (when (gptel-tool-async tool)
      (setf (gptel-tool-function copy)
            (gptel-agent-access--async-approval fsm call (gptel-tool-function copy))))
    (gptel-agent-policy-request-keep-approval fsm call pending copy)
    (cons copy (cdr pending))))

(defun gptel-agent-access--tool-use (original fsm)
  "Require per-call outside approval when ORIGINAL dispatches FSM."
  (gptel-agent-access--scan fsm)
  (let* ((info (gptel-agent-instructions--info fsm)) (callback (plist-get info :callback)))
    (unwind-protect
        (progn
          (setf (plist-get info :callback)
                (lambda (response state &rest extra)
                  (when (eq (car-safe response) 'tool-call)
                    ;; Inspect can replace the pending tool with the request's
                    ;; original.  Keep the directory on the batch in either case.
                    (when (and (not (plist-get info :agent-file-approval-directory))
                               (cl-some (lambda (tool)
                                          (member (gptel-agent--builtin-tool-name tool)
                                                  gptel-agent-instructions--file-tools))
                                        (plist-get info :tools)))
                      (with-current-buffer (plist-get info :buffer)
                        (unless (file-remote-p default-directory)
                          (setf (plist-get info :agent-file-approval-directory)
                                (cons default-directory (file-truename default-directory))))))
                    (setq response
                          (cons 'tool-call
                                (mapcar
                                 (lambda (pending)
                                   (let ((call (cl-find-if
                                                (lambda (item)
                                                  (and (plist-get item :agent-access-pending)
                                                       (equal (plist-get item :name) (gptel-tool-name (car pending)))
                                                       (eq (plist-get item :args) (cadr pending))))
                                                (plist-get info :tool-use))))
                                     (if call (gptel-agent-access--approval fsm pending call) pending)))
                                 (cdr response)))))
                  (apply callback response state extra)))
          (funcall original fsm))
      (setf (plist-get info :callback) callback))))

(defun gptel-agent-access--display (original calls info &optional minibuffer)
  "Add a conversation grant action when ORIGINAL displays outside CALLS.
INFO belongs to the requesting chat, even for workers shown in a parent.
MINIBUFFER requests the native minibuffer approval interface."
  (if (not (cl-some (lambda (call) (plist-get call :agent-access-pending))
                   (plist-get info :tool-use)))
      (funcall original calls info minibuffer)
    (let* ((position (plist-get info :position))
           (tracking (plist-get info :tracking-marker))
           (owner (plist-get info :buffer))
           (folders (gptel-agent-outside-folders calls info))
           (label (format "Run tools + allow all outside paths for %s"
                          (buffer-name owner))))
      (with-current-buffer (marker-buffer position)
        (if (or minibuffer buffer-read-only
                (get-char-property (max (point-min) (1- (or tracking position))) 'read-only))
            (pcase (car (read-multiple-choice
                        (format "%s wants to run %s. "
                                (gptel-backend-name (plist-get info :backend))
                                (mapconcat (lambda (call) (gptel-tool-name (car call))) calls ", "))
                        `((?y "Run tools once")
                          ,@(when folders
                              `((?f ,(if (cdr folders) "Run tools + choose a folder to remember"
                                       (format "Run tools + remember %s" (car folders))))))
                          (?a ,label)
                          (?n "Cancel (resumable)") (?i "Inspect or edit"))))
              (?y (gptel--accept-tool-calls calls))
              (?f (gptel-agent-allow-outside-folder
                   (if (cdr folders) (completing-read "Remember folder: " folders nil t)
                     (car folders))
                   calls))
              (?a (gptel-agent-allow-outside-access calls))
              (?n (gptel--reject-tool-calls))
              (?i (gptel--inspect-tool-calls calls info)))
          (let* ((prompt (funcall original calls info minibuffer))
                 (ov (cl-find-if (lambda (ov) (memq prompt (overlay-get ov 'prompt)))
                                 (overlays-in (point-min) (point-max)))))
            (when (and (overlayp prompt) ov)
              (overlay-put
               prompt 'before-string
               (concat (overlay-get prompt 'before-string)
                       (mapconcat
                        (lambda (folder)
                          (concat
                           (buttonize (format "Run tools + remember %s for %s" folder (buffer-name owner))
                                      (lambda (_)
                                        (gptel-agent-allow-outside-folder
                                         folder (overlay-get ov 'gptel-tool) ov)))
                           "\n"))
                        folders "")
                       (buttonize label
                                  (lambda (_)
                                    (gptel-agent-allow-outside-access
                                     (overlay-get ov 'gptel-tool) ov)))
                       " " (propertize "C-c C-a" 'face 'help-key-binding) "\n\n")))
            prompt))))))

(define-key gptel-tool-call-actions-map (kbd "C-c C-a") #'gptel-agent-allow-outside-access)
(advice-add 'gptel-agent-instructions--initialize :after #'gptel-agent-access--granted-p)
;; Let supervision handle the request before the outside-access UI can
;; prompt in the minibuffer, including when a child's output is read-only.
(advice-add 'gptel--display-tool-calls :around #'gptel-agent-access--display '((depth . 150)))
(advice-add 'gptel--handle-pre-tool :around #'gptel-agent-access--pre-tool '((depth . -10)))
(advice-add 'gptel--handle-tool-use :around #'gptel-agent-access--tool-use '((depth . -10)))

(provide 'gptel-agent-access)
;;; gptel-agent-access.el ends here
