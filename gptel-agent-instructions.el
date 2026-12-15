;;; gptel-agent-instructions.el --- Scoped project instructions -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Conversation-owned AGENTS.md discovery.  Prompt transforms capture request
;; configuration, never instruction text.  The WAIT adapter replaces only the
;; generated system payload before *each* transport invocation.  The TPRE adapter
;; runs before review hooks, which can themselves stage/apply edits; TOOL covers
;; API requests without TPRE.  Execution
;; wrappers recheck after delayed approval.  No tool arguments are replayed.
;; These two adapters are needed because gptel has no per-send transform hook
;; and its pre-tool hooks neither receive the FSM nor short-circuit later hooks.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'project)
(require 'gptel)
(require 'gptel-agent-tool-identity)
(require 'gptel-agent-edit)

(defvar gptel-agent--result-file-scope)
(defvar gptel-context-string-function)
(declare-function gptel-agent-access--check-paths "gptel-agent-access")
(declare-function gptel-agent-access--check-confirmation "gptel-agent-access")

(defcustom gptel-agent-use-project-instructions t
  "Whether local gptel conversations discover scoped AGENTS.md instructions.
This applies regardless of the selected preset or available tools.  The
global value supplies the default for all conversations; a buffer-local
value overrides it for that conversation.  Changes take effect at the next
outgoing call; already submitted calls retain their snapshot."
  :type 'boolean :group 'gptel-agent)

(defcustom gptel-agent-project-instructions-max-bytes (* 128 1024)
  "Maximum size of one AGENTS.md file.  Larger files are reported, not truncated."
  :type 'natnum :group 'gptel-agent)

(defvar-local gptel-agent-instructions-context-paths nil
  "Additional file and directory names for project instruction discovery.
Hosts can set this list in the conversation buffer before a request.
Paths are resolved against its `default-directory' alongside explicit
gptel context when selecting the first call's scopes.  The referenced
files themselves are not attached to the prompt.")

(defvar-local gptel-agent-instructions--registry nil
  "Private alist of discovered paths and immutable content records.
Records contain :path, :scope, :text, :version, and optionally :error.")
(defvar-local gptel-agent-instructions--boundary nil
  "Canonical discovery boundary owned by this conversation.")
(defvar-local gptel-agent-instructions--working-directory nil
  "Canonical local working directory, or remote source excluded from discovery.")
(defvar-local gptel-agent-instructions--targets nil
  "Directories most recently targeted by this conversation.")
(defvar-local gptel-agent-instructions--sent nil
  "Owned snapshot of instruction records supplied by the latest call.")
(defvar gptel-agent-instructions--request nil
  "Dynamically bound FSM while preparing or executing its file tools.")
(defvar-local gptel-agent-instructions--collected-context nil
  "Effective gptel attachments in the temporary prompt buffer, when collected.")

(defun gptel-agent-instructions--info (fsm)
  "Return FSM's info with stable places for instruction metadata.
`plist-put' may prepend a new property, so always save the resulting head."
  (let ((info (gptel-fsm-info fsm)))
    (dolist (key '(:agent-instructions-context
                  :agent-instructions-directory :agent-instructions-sent-directory
                  :agent-instructions-started :agent-instructions-targets
                  :agent-instructions-sent :agent-instructions-rendering
                  :agent-instructions-wrapped :agent-instructions-tool-batch
                  :agent-instructions-batch-targets :agent-file-approval-directory))
      (unless (plist-member info key) (setq info (plist-put info key nil))))
    (setf (gptel-fsm-info fsm) info)))

(defun gptel-agent-instructions--configuration (&optional fsm)
  "Return the effective instruction preference for FSM or the current buffer."
  (let ((owner (and fsm (plist-get (gptel-fsm-info fsm) :buffer))))
    (with-current-buffer (or owner (current-buffer))
      (and gptel-agent-use-project-instructions t))))

(defun gptel-agent-instructions--enabled-p (fsm)
  "Whether FSM should manage instructions in its owning conversation."
  (and (not (plist-get (gptel-fsm-info fsm) :agent-instructions-skip))
       (not (bound-and-true-p gptel-agent--result-file-scope))
       (gptel-agent-instructions--configuration fsm)))

(defun gptel-agent-instructions--wrap-context (original callback prompt)
  "Capture the filtered context sources that ORIGINAL formats in PROMPT.
Keep the formatter's synchronous or asynchronous calling convention."
  (with-current-buffer prompt
    (make-local-variable 'gptel-context-string-function)
    (let* ((formatter gptel-context-string-function)
           (gptel-context-string-function
            (if (= (car (func-arity formatter)) 2)
                (lambda (done sources)
                  (setq-local gptel-agent-instructions--collected-context sources)
                  (funcall formatter done sources))
              (lambda (sources)
                (setq-local gptel-agent-instructions--collected-context sources)
                (funcall formatter sources)))))
      (funcall original callback prompt))))

(defun gptel-agent-instructions--remote-source (&optional owner)
  "Return the remote working directory or visited file of OWNER, if any."
  (with-current-buffer (or owner (current-buffer))
    (or (and (file-remote-p default-directory) default-directory)
        (when-let* ((file (buffer-file-name (or (buffer-base-buffer) (current-buffer)))))
          (and (file-remote-p file) file)))))

(defun gptel-agent-instructions--transform (fsm)
  "Capture explicit file context for FSM.
Use gptel's collected sources, including files selected under directories.
Custom requests that omit context formatting can still nominate a readable
file or directory for its own instruction scope without attaching its text."
  (let* ((info (gptel-agent-instructions--info fsm))
         (owner (plist-get info :buffer)))
    (with-current-buffer (if (bufferp (plist-get info :data))
                             (plist-get info :data) (current-buffer))
      (setf (plist-get info :agent-instructions-context)
            (when (and gptel-use-context (buffer-live-p owner)
                       (not (gptel-agent-instructions--remote-source owner)))
              (let ((collected (local-variable-p 'gptel-agent-instructions--collected-context)))
                (cl-loop for entry in (if collected gptel-agent-instructions--collected-context
                                        gptel-context)
                         for source = (if (consp entry) (car entry) entry)
                         for path = (cond ((and (stringp source)
                                                (or collected (file-remote-p source)
                                                    (file-readable-p source)))
                                           source)
                                          ((buffer-live-p source)
                                           (buffer-file-name
                                            (or (buffer-base-buffer source) source))))
                         when path collect (expand-file-name path))))))))

(defun gptel-agent-instructions--skip (fsm)
  "Exclude the compaction request FSM from managed instruction delivery."
  (setf (plist-get (gptel-fsm-info fsm) :agent-instructions-skip) t))

(defun gptel-agent-instructions--inside-p (path directory)
  "Whether canonical PATH is DIRECTORY or lies within it."
  (or (equal (directory-file-name path) (directory-file-name directory))
      (string-prefix-p (file-name-as-directory directory) path)))

(defun gptel-agent-instructions--initialize (&optional fsm remote-source)
  "Refresh and return this conversation's discovery boundary.
For passive discovery from REMOTE-SOURCE, clear the local boundary.
Also reset FSM's discovery targets when supplied.  Keep its last sent
snapshot and rendering until the next send, so pending edits still require
fresh instructions and the old managed prompt block can be removed."
  (when (and (not remote-source) (file-remote-p default-directory))
    (error "Project instructions do not support remote working directories"))
  (let ((directory (or remote-source (file-name-as-directory (file-truename default-directory)))))
    (unless (equal directory gptel-agent-instructions--working-directory)
      (setq gptel-agent-instructions--boundary
            (unless remote-source
              (file-name-as-directory
               (file-truename (if-let* ((project (project-current nil default-directory)))
                                  (project-root project) default-directory))))
            gptel-agent-instructions--working-directory directory
            gptel-agent-instructions--registry nil
            gptel-agent-instructions--targets nil
            gptel-agent-instructions--sent nil))
    (when fsm
      (let ((info (gptel-agent-instructions--info fsm)))
        (unless (equal directory (plist-get info :agent-instructions-directory))
          (setf (plist-get info :agent-instructions-directory) directory
                (plist-get info :agent-instructions-started) nil
                (plist-get info :agent-instructions-targets) nil
                (plist-get info :agent-instructions-batch-targets) nil))))
    gptel-agent-instructions--boundary))

(defun gptel-agent-instructions--directory (path &optional directory)
  "Resolve PATH to a canonical scope, treating it as a DIRECTORY if non-nil.
Outside scopes are permitted after file-call approval; remote paths fail."
  (unless (stringp path) (error "Instruction target must be a file path"))
  (when (file-remote-p path) (error "Project instructions do not support remote targets: %s" path))
  (gptel-agent-instructions--initialize)
  (let* ((path (file-truename (expand-file-name path)))
         (dir (file-name-as-directory (if directory path (file-name-directory path)))))
    dir))

(defun gptel-agent-instructions--reference-directory (path)
  "Return the scope of a Read or context reference to PATH.
An AGENTS.md reference uses its containing directory, even when the file
is a symlink to shared instructions outside the discovery boundary."
  (when (file-remote-p path)
    (error "Project instructions do not support remote targets: %s" path))
  (if (equal (file-name-nondirectory path) "AGENTS.md")
      (gptel-agent-instructions--directory
       (file-name-directory (expand-file-name path)) t)
    (gptel-agent-instructions--directory path (file-directory-p path))))

(defun gptel-agent-instructions--load (path)
  "Refresh instruction PATH from disk, replacing its private registry record.
Symlinks may refer to local files outside the discovery boundary; their
contents remain scoped to PATH's containing directory.
Missing files remove old records.  Read failures replace stale text with an
explicit error; no partial contents are ever treated as instructions."
  (let ((old (cdr (assoc path gptel-agent-instructions--registry))) record)
    (condition-case err
        (progn
          (when (file-remote-p path)
            (error "Project instructions do not support remote sources: %s" path))
          (when (or (file-exists-p path) (file-symlink-p path))
            ;; Resolve only local filesystem links, without invoking a remote
            ;; file handler if a link contains a TRAMP-style target name.
            (let ((target (let (file-name-handler-alist) (file-truename path))))
              (when (file-remote-p target)
                (error "Project instructions do not support remote sources: %s" target))
              (unless (and (file-regular-p target) (file-readable-p target))
                (error "Instruction file is not a readable regular file"))
              (when (> (file-attribute-size (file-attributes target))
                       gptel-agent-project-instructions-max-bytes)
                (error "Instruction file exceeds %d bytes" gptel-agent-project-instructions-max-bytes))
              (let ((text (with-temp-buffer
                            ;; Bound the read too, in case the file grew after stat.
                            (insert-file-contents target nil 0 (1+ gptel-agent-project-instructions-max-bytes))
                            (buffer-string))))
                (when (> (string-bytes text) gptel-agent-project-instructions-max-bytes)
                  (error "Instruction file exceeds size limit"))
                (setq record (list :path path :scope (file-name-directory path)
                                   :text text :version (secure-hash 'sha256 text)))))))
      (error
       (let ((reason (error-message-string err)))
         (setq record (list :path path :scope (file-name-directory path)
                            :error reason :version (list 'error reason)))
         (unless (equal (plist-get old :error) reason)
           (display-warning 'gptel-agent (format "%s: %s" path reason) :warning)))))
    (setq gptel-agent-instructions--registry
          (cons (cons path record)
                (assoc-delete-all path gptel-agent-instructions--registry)))
    ;; Removed files are not discovered sources, but will be checked again
    ;; whenever their directory chain is selected.
    (unless record
      (setq gptel-agent-instructions--registry
            (assoc-delete-all path gptel-agent-instructions--registry)))
    record))

(defun gptel-agent-instructions--discover (directory)
  "Refresh DIRECTORY's chain and return records in root-to-leaf order."
  (let* ((dir directory)
         ;; Outside access never changes the conversation's discovery boundary.
         ;; Discover the approved target's own project, or its nearest existing
         ;; directory when it has no project (including newly created paths).
         (boundary
          (if (gptel-agent-instructions--inside-p directory gptel-agent-instructions--boundary)
              gptel-agent-instructions--boundary
            (let ((existing directory))
              (while (not (file-directory-p existing))
                (setq existing (file-name-directory (directory-file-name existing))))
              (let* ((project (project-current nil existing))
                     (root (and project (file-name-as-directory (file-truename (project-root project))))))
                (if (and root (gptel-agent-instructions--inside-p directory root)) root existing)))))
         paths)
    (while (and dir (gptel-agent-instructions--inside-p dir boundary))
      (push (expand-file-name "AGENTS.md" dir) paths)
      (setq dir (unless (equal dir boundary)
                  (file-name-directory (directory-file-name dir)))))
    (delq nil (mapcar #'gptel-agent-instructions--load paths))))

(defun gptel-agent-instructions--records (directories)
  "Refresh DIRECTORIES and return their deduplicated, ordered instruction chains."
  (let (records)
    (dolist (dir (sort (copy-sequence directories) #'string-lessp))
      (dolist (record (gptel-agent-instructions--discover dir))
        (unless (cl-find (plist-get record :path) records
                         :key (lambda (r) (plist-get r :path)) :test #'equal)
          (push record records))))
    (nreverse records)))

(defun gptel-agent-instructions--format (records)
  "Format scoped RECORDS as one replaceable instruction block."
  (when records
    (concat
     "<gptel-project-instructions>\n"
     "Apply each source only to files within its directory scope. "
     "More specific scopes override conflicting parent rules; other parent rules remain. "
     "Explicit user instructions take precedence over these project instructions.\n\n"
     (mapconcat (lambda (record)
                  (format "Source: %s\nDirectory scope: %s\n%s"
                          (plist-get record :path) (plist-get record :scope)
                          (or (plist-get record :text)
                              (concat "UNAVAILABLE: " (plist-get record :error)
                                      ". Resolve this before modifying this scope."))))
                records "\n\n")
     "\n</gptel-project-instructions>")))

(defun gptel-agent-instructions--restore (data rendering)
  "Remove only managed RENDERING from DATA, returning DATA's updated plist.
Used before every send and before saving a retained worker's conversation."
  (when rendering
    (let ((key (plist-get rendering :key)))
      (if (eq key :messages)
          (setf (plist-get data :messages)
                (vconcat (cl-remove (plist-get rendering :message)
                                    (append (plist-get data :messages) nil) :test #'equal :count 1)))
        (if (plist-get rendering :present)
            (setq data (plist-put data key (copy-tree (plist-get rendering :base) t)))
          (cl-remf data key)))))
  data)

(defun gptel-agent-instructions--render (info text)
  "Replace INFO's generated payload block with TEXT, preserving tool history."
  (let* ((data (gptel-agent-instructions--restore
                (copy-tree (plist-get info :data) t)
                (plist-get info :agent-instructions-rendering)))
         (backend (plist-get info :backend)) rendering)
    ;; Stateful provider context could implicitly retain obsolete blocks, even
    ;; when this call is disabling a previously supplied managed block.
    (when (and (or text (plist-get info :agent-instructions-rendering))
               (cl-some (lambda (key) (plist-get data key))
                        '(:previous_response_id :conversation :cachedContent)))
      (error "Project instructions require full-context requests; remove provider continuation parameters"))
    (when text
      (let ((gptel-model (plist-get info :model)))
        (when (gptel--model-capable-p 'nosystem)
          (error "Project instructions require a model that supports system messages")))
      (let* ((bedrock (and (fboundp 'gptel-bedrock-p) (gptel-bedrock-p backend)))
             (key (cond ((plist-member data :input) :instructions)
                        ((plist-member data :contents) :systemInstruction)
                        ((or bedrock (and (fboundp 'gptel-anthropic-p) (gptel-anthropic-p backend)))
                         :system)
                        ((plist-member data :messages) :messages)
                        (t (error "Unsupported project-instruction payload for %s" backend))))
             (base (plist-get data key)))
        (setq rendering (list :key key :present (and (plist-member data key) t)
                              :base (unless (eq key :messages) (copy-tree base t))))
        (pcase key
          (:instructions (setf (plist-get data key) (if base (concat base "\n\n" text) text)))
          (:system
           (cl-flet ((block (value)
                       (if bedrock (list :text value) (list :type "text" :text value))))
             (setf (plist-get data key)
                   (vconcat (if (stringp base) (list (block base)) base)
                            (list (block text))))))
          (:systemInstruction
           (let ((value (copy-tree base t)))
             (setf (plist-get value :parts)
                   (vconcat (plist-get value :parts) (list (list :text text))))
             (setf (plist-get data key) value)))
          (:messages
           (let ((message (list :role "system" :content text)) (messages (append base nil)) prefix)
             (while (member (plist-get (car messages) :role) '("system" "developer"))
               (push (pop messages) prefix))
             (setf (plist-get rendering :message) message
                   (plist-get data key) (vconcat (nreverse prefix) (list message) messages)))))
        (when (eq key :instructions) (setf (plist-get data :store) :json-false))))
    (setf (plist-get info :data) data
          (plist-get info :agent-instructions-rendering) rendering)))

(defun gptel-agent-instructions--live-p (fsm)
  "Whether FSM still has a live owner and has not been cancelled or completed."
  (and (buffer-live-p (plist-get (gptel-fsm-info fsm) :buffer))
       (not (memq (gptel-fsm-state fsm) '(ABRT DONE ERRS)))))

(defun gptel-agent-instructions--before-send (original fsm)
  "Rebuild FSM's managed payload immediately before ORIGINAL sends it."
  (when (gptel-agent-instructions--live-p fsm)
    (let ((info (gptel-agent-instructions--info fsm)))
      (with-current-buffer (plist-get info :buffer)
        (let (records)
          (when (and (gptel-agent-instructions--enabled-p fsm)
                     (gptel-agent-instructions--initialize
                      fsm (gptel-agent-instructions--remote-source)))
            (unless (plist-get info :agent-instructions-started)
              (dolist (path (mapcar #'car gptel-agent-instructions--registry))
                (gptel-agent-instructions--load path))
              ;; Startup discovery is independent of the targets selected for
              ;; delivery (explicit context may point into a sibling scope).
              (gptel-agent-instructions--discover
               (gptel-agent-instructions--directory default-directory t))
              ;; A chat file stores the transcript.  Only an ordinary source
              ;; buffer contributes its visited file as implicit context.
              (let ((context (or (append (plist-get info :agent-instructions-context)
                                         gptel-agent-instructions-context-paths)
                                 (and buffer-file-name (not gptel-mode)
                                      (list buffer-file-name)))))
                (setf (plist-get info :agent-instructions-targets)
                      (or (delete-dups
                           (mapcar #'gptel-agent-instructions--reference-directory context))
                          gptel-agent-instructions--targets
                          (list (gptel-agent-instructions--directory default-directory t))))))
            (setq records (gptel-agent-instructions--records
                           (or (plist-get info :agent-instructions-targets)
                               (list (gptel-agent-instructions--directory default-directory t))))))
          (gptel-agent-instructions--render info (gptel-agent-instructions--format records))
          (setf (plist-get info :agent-instructions-started) t
                (plist-get info :agent-instructions-sent-directory)
                gptel-agent-instructions--working-directory
                (plist-get info :agent-instructions-sent) (copy-tree records t))
          (setq gptel-agent-instructions--sent (copy-tree records t))
          (gptel-agent-instructions--wrap-tools fsm)
          (funcall original fsm))))))

(defun gptel-agent-instructions--tool-targets (name args &optional fsm)
  "Refresh the boundary for FSM and resolve file tool NAME's targets in ARGS."
  (gptel-agent-instructions--initialize fsm)
  ;; Check before the edit parser invokes file-directory-p/file-truename,
  ;; either of which can open a TRAMP connection for a remote path.
  (dolist (key '(:path :file_path :root_directory :directory_path))
    (let ((path (plist-get args key)))
      (when (and (stringp path) (file-remote-p path))
        (error "Project instructions do not support remote targets: %s" path))))
  (cond
   ((equal name "Read")
    (let* ((path (plist-get args :file_path))
           (staged (gptel-agent-edit--staged-read path)))
      (list (if staged (file-name-directory (plist-get staged :path))
              (gptel-agent-instructions--reference-directory path)))))
   ((member name '("Glob" "Grep" "PathInfo" "Mkdir" "Rmdir"))
    (let ((path (pcase name
                  ("Glob" (or (plist-get args :root_directory) "."))
                  ((or "Mkdir" "Rmdir") (plist-get args :directory_path))
                  (_ (plist-get args :path)))))
      (list (gptel-agent-instructions--directory
             path (or (member name '("Glob" "Mkdir" "Rmdir")) (file-directory-p path))))))
   (t
    (delete-dups
     (mapcar (lambda (path) (gptel-agent-instructions--directory (file-name-directory path) t))
             (pcase name
               ((or "Edit" "Insert" "Write") (gptel-agent-edit-targets name args))))))))

(defun gptel-agent-instructions--signature (records directory)
  "Return supplied RECORDS' path/version pairs applicable to DIRECTORY."
  (sort (cl-loop for record in records
                 when (gptel-agent-instructions--inside-p directory (plist-get record :scope))
                 collect (cons (plist-get record :path) (plist-get record :version)))
        (lambda (a b) (string-lessp (car a) (car b)))))

(defun gptel-agent-instructions--check (fsm directories)
  "Return steering text if DIRECTORIES require a new decision by FSM's model."
  (let* ((info (gptel-fsm-info fsm))
         (records (gptel-agent-instructions--records directories))
         (sent (plist-get info :agent-instructions-sent)))
    (when (or (and directories (plist-get info :agent-instructions-sent-directory)
                   (not (equal (plist-get info :agent-instructions-sent-directory)
                               gptel-agent-instructions--working-directory)))
              (cl-some (lambda (r) (plist-get r :error)) records)
              (cl-some (lambda (dir)
                         (not (equal (gptel-agent-instructions--signature records dir)
                                     (gptel-agent-instructions--signature sent dir)))) directories))
      (format (concat "Deferred before staging or writing. Working directory or project instructions changed, or instructions were not "
                      "supplied for targets: %s. Applicable sources: %s. "
                      "Read the updated scoped instructions on the next call, reconsider, and propose "
                      "a new operation. The old arguments will not be replayed.")
              (string-join directories ", ")
              (if records (mapconcat (lambda (r) (plist-get r :path)) records ", ")
                "none (previous sources were removed)")))))

(defun gptel-agent-instructions--extend (fsm directories)
  "Add authorized DIRECTORIES to FSM's current batch and publish its scopes.
Keep the previous selection until this batch has at least one target."
  (when directories
    (let* ((info (gptel-fsm-info fsm))
           (targets (delete-dups (append (plist-get info :agent-instructions-batch-targets)
                                         (copy-sequence directories)))))
      (setf (plist-get info :agent-instructions-batch-targets) targets
            (plist-get info :agent-instructions-targets) targets)
      (setq gptel-agent-instructions--targets (copy-sequence targets)))))

(defun gptel-agent-instructions--read-ack (args)
  "Return an acknowledgement for a managed Read of AGENTS.md in ARGS."
  (let* ((path (expand-file-name (plist-get args :file_path)))
         (staged (gptel-agent-edit--staged-read path))
         (target (if (or staged (equal (file-name-nondirectory path) "AGENTS.md"))
                     path (file-truename path))))
    (when (and (not staged)
               (or (equal (file-name-nondirectory path) "AGENTS.md")
                   (equal (file-name-nondirectory target) "AGENTS.md")))
      (let* ((dir (gptel-agent-instructions--directory
                   (file-name-directory (if (equal (file-name-nondirectory path) "AGENTS.md") path target)) t))
             (source (expand-file-name "AGENTS.md" dir))
             (record (gptel-agent-instructions--load source)))
        (cond ((null record) (format "Instruction source no longer exists: %s" source))
              ((plist-get record :error) (format "Cannot load %s: %s" source (plist-get record :error)))
              (t (format "Loaded project instruction source %s (scope %s). Contents are supplied in the next scoped instruction block; inspect with gptel-agent-describe-project-instructions."
                         source dir)))))))

(defconst gptel-agent-instructions--file-tools '("Read" "Glob" "Grep" "PathInfo" "Edit" "Insert" "Write" "Mkdir" "Rmdir"))
(defconst gptel-agent-instructions--mutating-tools '("Edit" "Insert" "Write" "Mkdir" "Rmdir"))

(defun gptel-agent-instructions--pre-tool (original fsm)
  "Discover all FSM targets and defer stale operations before ORIGINAL's hooks."
  (when (gptel-agent-instructions--live-p fsm)
    (let ((info (gptel-agent-instructions--info fsm)))
      (with-current-buffer (plist-get info :buffer)
        (unless (eq (plist-get info :agent-instructions-tool-batch) (plist-get info :tool-use))
          (setf (plist-get info :agent-instructions-tool-batch) (plist-get info :tool-use)
                (plist-get info :agent-instructions-batch-targets) nil
                (plist-get info :agent-file-approval-directory) nil))
        (when (gptel-agent-instructions--enabled-p fsm)
          (let (directories mutation-directories calls failures)
            (dolist (call (plist-get info :tool-use))
              (when (and (not (plist-get call :result))
                         (not (plist-get call :agent-access-pending))
                         (member (plist-get call :name) gptel-agent-instructions--file-tools)
                         (gptel-agent--find-builtin-tool (plist-get call :name) (plist-get info :tools)))
                (push call calls)
                (condition-case err
                    (let ((dirs (gptel-agent-instructions--tool-targets
                                 (plist-get call :name) (plist-get call :args) fsm)))
                      (setq directories (append directories dirs))
                      (when (member (plist-get call :name) gptel-agent-instructions--mutating-tools)
                        (setq mutation-directories (append mutation-directories dirs))))
                  (error (push (cons call (error-message-string err)) failures)))))
            (setq directories (delete-dups directories))
            (gptel-agent-instructions--extend fsm directories)
            (gptel-agent-instructions--records directories)
            (let ((steering (gptel-agent-instructions--check fsm (delete-dups mutation-directories))))
              (dolist (call (nreverse calls))
                (let* ((name (plist-get call :name))
                       (result (or (cdr (assq call failures))
                                   (cond ((equal name "Read")
                                          (gptel-agent-instructions--read-ack (plist-get call :args)))
                                         ((member name gptel-agent-instructions--mutating-tools) steering)))))
                  (when result
                    (when (assq call failures)
                      (setf (plist-get call :error) t))
                    (gptel--process-tool-call
                     fsm (cl-find name (plist-get info :tools) :key #'gptel-tool-name :test #'equal)
                     call result)))))))
        (let ((gptel-agent-instructions--request fsm))
          (funcall original fsm))))))

(defun gptel-agent-instructions--tool-use (original fsm)
  "Check FSM's tool batch before ORIGINAL if no TPRE handler checked it."
  ;; A host can enter TOOL directly or replace a tool after WAIT.  Inspect
  ;; also looks up edited calls in this table again before confirming.
  (gptel-agent-instructions--wrap-tools fsm)
  (let ((info (gptel-fsm-info fsm)))
    (if (eq (plist-get info :tool-use) (plist-get info :agent-instructions-tool-batch))
        (funcall original fsm)
      (gptel-agent-instructions--pre-tool original fsm))))

(defun gptel-agent-instructions--guard-directories (fsm directories)
  "Recheck DIRECTORIES before staging/writing; signal when FSM must reconsider."
  (when (gptel-agent-instructions--enabled-p fsm)
    (gptel-agent-instructions--initialize fsm)
    (gptel-agent-instructions--extend fsm directories)
    (when-let* ((reason (gptel-agent-instructions--check fsm directories)))
      (error "%s" reason))))

(defun gptel-agent-instructions--before-prepare (name args)
  "Guard NAME/ARGS even when another pre-tool hook changed the proposal."
  (when-let* ((fsm gptel-agent-instructions--request))
    (with-current-buffer (plist-get (gptel-fsm-info fsm) :buffer)
      ;; Preparation now has the actual queue's table, or nil for a disk
      ;; edit.  Never substitute an earlier preflight view at this point.
      (let ((gptel-agent-edit--preflight-changes gptel-agent-edit--staged-changes))
        (when (fboundp 'gptel-agent-access--check-paths)
          (gptel-agent-access--check-paths (gptel-agent-edit-targets name args)))
        (when (gptel-agent-instructions--enabled-p fsm)
          (gptel-agent-instructions--guard-directories
           fsm (gptel-agent-instructions--tool-targets name args)))))))

(defun gptel-agent-instructions--before-apply (changes &rest _)
  "Check saved instruction versions again before applying CHANGES."
  (when-let* ((fsm gptel-agent-instructions--request))
    (with-current-buffer (plist-get (gptel-fsm-info fsm) :buffer)
      (when (fboundp 'gptel-agent-access--check-paths)
        (gptel-agent-access--check-paths (mapcar (lambda (c) (plist-get c :path)) changes)))
      (when (gptel-agent-instructions--enabled-p fsm)
        (gptel-agent-instructions--guard-directories
         fsm (delete-dups (mapcar (lambda (c) (gptel-agent-instructions--directory
                                               (file-name-directory (plist-get c :path)) t))
                                  changes)))))))

(defun gptel-agent-instructions--file-check (fsm tool values)
  "Return an early result for TOOL and VALUES in FSM's requesting buffer."
  (let ((name (gptel-tool-name tool)) args)
    (cl-mapc (lambda (spec value)
               (setq args (plist-put args (intern (concat ":" (plist-get spec :name))) value)))
             (gptel-tool-args tool) values)
    (when (fboundp 'gptel-agent-access--check-confirmation)
      (gptel-agent-access--check-confirmation fsm name args))
    (when (gptel-agent-instructions--enabled-p fsm)
      (gptel-agent-instructions--initialize fsm)
      (let ((dirs (gptel-agent-instructions--tool-targets name args)))
        (gptel-agent-instructions--extend fsm dirs)
        (let ((reason (gptel-agent-instructions--check fsm dirs)))
          (if (member name gptel-agent-instructions--mutating-tools) reason
            (and (equal name "Read") (gptel-agent-instructions--read-ack args))))))))

(defun gptel-agent-instructions--call-file-tool (fsm tool function &rest values)
  "Run TOOL's FUNCTION with VALUES in FSM's owner, even after Inspect closes."
  (let ((callback (and (gptel-tool-async tool) (pop values))))
    (if (not (gptel-agent-instructions--live-p fsm))
        (let ((result "Error: Cancelled because the request or its owner is no longer active."))
          (if callback (funcall callback result) result))
      (with-current-buffer (plist-get (gptel-fsm-info fsm) :buffer)
        (let* ((gptel-agent-instructions--request fsm)
               (result (condition-case err
                           (gptel-agent-instructions--file-check fsm tool values)
                         (error (concat "Error: " (error-message-string err))))))
          (cond (result (if callback (funcall callback result) result))
                (callback (apply function callback values))
                (t (apply function values))))))))

(defun gptel-agent-instructions--wrap-tools (fsm)
  "Run file tools in FSM's owner, even when instruction discovery is off."
  (let ((info (gptel-agent-instructions--info fsm)))
    (setf (plist-get info :tools)
          (mapcar
           (lambda (tool)
             (if (or (not (member (gptel-agent--builtin-tool-name tool) gptel-agent-instructions--file-tools))
                     (memq (gptel-tool-function tool) (plist-get info :agent-instructions-wrapped))) tool
               (let ((copy (gptel--copy-tool tool)))
                 (setf (gptel-tool-function copy)
                       (apply-partially #'gptel-agent-instructions--call-file-tool
                                        fsm tool (gptel-tool-function tool)))
                 (push (gptel-tool-function copy) (plist-get info :agent-instructions-wrapped))
                 copy)))
           (plist-get info :tools)))))

;;;###autoload
(defun gptel-agent-toggle-project-instructions (&optional arg)
  "Toggle project instructions locally.
With ARG, enable if positive and disable otherwise."
  (interactive "P")
  (setq-local gptel-agent-use-project-instructions
              (if arg (> (prefix-numeric-value arg) 0)
                (not (gptel-agent-instructions--configuration))))
  (message "Project instructions %s for this conversation at the next model call"
           (if gptel-agent-use-project-instructions "enabled" "disabled")))

;;;###autoload
(defun gptel-agent-describe-project-instructions ()
  "Show this conversation's discovered sources and latest delivered snapshot."
  (interactive)
  (let ((enabled (gptel-agent-instructions--configuration))
        (boundary gptel-agent-instructions--boundary)
        (records (copy-tree gptel-agent-instructions--registry t))
        (sent (copy-tree gptel-agent-instructions--sent t))
        (owner (buffer-name)))
    (with-help-window "*gptel project instructions*"
      (princ (format "Conversation: %s\nEnabled: %s\nDiscovery boundary: %s\n\nDiscovered sources:\n"
                     owner (if enabled "yes" "no") (or boundary "not discovered")))
      (dolist (entry records)
        (princ (format "\n%s\nScope: %s\nVersion: %s\n%s\n"
                       (car entry) (plist-get (cdr entry) :scope)
                       (plist-get (cdr entry) :version)
                       (or (plist-get (cdr entry) :text) (plist-get (cdr entry) :error)))))
      (princ "\nLatest request actually received:\n")
      (princ (or (gptel-agent-instructions--format sent) "No managed instructions.\n")))))

(add-hook 'gptel-prompt-transform-functions #'gptel-agent-instructions--transform t)
(advice-add 'gptel-context--wrap :around #'gptel-agent-instructions--wrap-context)
;; Also capture final @preset/context settings when callers supply their own
;; transform list.  This runs in the prompt buffer and never alters its text.
(advice-add 'gptel--realize-query :before #'gptel-agent-instructions--transform)
(advice-add 'gptel--handle-wait :around #'gptel-agent-instructions--before-send)
(advice-add 'gptel--handle-pre-tool :around #'gptel-agent-instructions--pre-tool)
(advice-add 'gptel--handle-tool-use :around #'gptel-agent-instructions--tool-use)
(advice-add 'gptel-agent-edit-prepare :before #'gptel-agent-instructions--before-prepare)
(advice-add 'gptel-agent-edit-apply :before #'gptel-agent-instructions--before-apply)

(provide 'gptel-agent-instructions)
;;; gptel-agent-instructions.el ends here
