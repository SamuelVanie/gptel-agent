;;; gptel-agent-access-test.el --- Outside file approvals -*- lexical-binding: t; -*-

(require 'gptel-agent-instructions-test)

(cl-defmacro gptel-agent-access-test--with-project (&body body)
             (declare (indent 0))
             `(gptel-agent-instructions-test--with-project
               (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil)))
                        (with-current-buffer parent (cd front))
                        (gptel-agent-instructions-test--write (concat back "data.txt") "OUTSIDE-CONTENT")
                        ,@body)))

(defun gptel-agent-access-test--ask (fsm name args)
  "Submit NAME/ARGS to FSM and return its pending approvals."
  (let ((callback (plist-get (gptel-fsm-info fsm) :callback)) pending)
    (unwind-protect
        (progn
          (setf (plist-get (gptel-fsm-info fsm) :callback)
                (lambda (response info &rest extra)
                  (if (eq (car-safe response) 'tool-call)
                      (setq pending (cdr response))
                    (apply callback response info extra))))
          (gptel-agent-instructions-test--tool fsm name args)
          pending)
      (setf (plist-get (gptel-fsm-info fsm) :callback) callback))))

(ert-deftest gptel-agent-access-policy-outside-reads-and-recursive-grep ()
  (gptel-agent-access-test--with-project
    (let* ((gptel-agent-policy--definitions (make-hash-table :test #'eq))
           (shared (expand-file-name "specs/" back))
           (hidden (expand-file-name "private" shared))
           (sibling (expand-file-name "specs-private/secret" back)))
      (gptel-agent-instructions-test--write (concat shared "public") "fixture: authorized")
      (gptel-agent-instructions-test--write (expand-file-name "nested/ok" shared) "fixture: nested")
      (gptel-agent-instructions-test--write (expand-file-name "sensitive-name" hidden) "fixture: hidden")
      (gptel-agent-instructions-test--write sibling "fixture: private")
      (make-symbolic-link sibling (concat shared "link"))
      (make-directory (expand-file-name "nested/" front))
      (make-symbolic-link sibling (expand-file-name "nested/AGENTS.md" front))
      (gptel-agent-define-tool-policy
       'read-specs :allow `((:tool "Read" :args (:file_path (under workspace ,shared)))
                            (:tool "Grep" :args (:path (under workspace ,shared)))
                            (:tool "Glob" :args (:root_directory (under workspace ,shared))))
       :deny `((:tool "Grep" :args (:path ,hidden))
               (:tool "Glob" :args (:root_directory ,hidden))))
      (with-current-buffer parent (setq-local gptel-agent-tool-policy 'read-specs))
      (setq fsm (gptel-agent-instructions-test--request parent))
      (should-not (gptel-agent-access-test--ask fsm "Read" (list :file_path (concat shared "public"))))
      (should (string-match-p "fixture: authorized" (gptel-agent-instructions-test--payload fsm)))
      ;; Even an existing conversation grant cannot lift the policy ceiling.
      (with-current-buffer parent
        (setq-local gptel-agent-access--grant (cons default-directory (file-truename default-directory))))
      (dolist (path (list sibling (concat shared "link") "nested/AGENTS.md"))
        (should-not (gptel-agent-access-test--ask fsm "Read" (list :file_path path)))
        (should-not (string-match-p "fixture: private" (gptel-agent-instructions-test--payload fsm))))
      (dolist (call `(("Grep" (:regex "fixture" :path ,shared))
                      ("Glob" (:pattern "*" :root_directory ,shared))))
        (should-not (gptel-agent-access-test--ask fsm (car call) (cadr call)))
        (let ((deadline (+ (float-time) 10)))
          (while (and (eq (gptel-fsm-state fsm) 'TOOL) (< (float-time) deadline))
            (accept-process-output nil 0.02)))
        (let ((payload (gptel-agent-instructions-test--payload fsm)))
          (should (eq (gptel-fsm-state fsm) 'WAIT))
          (should (string-match-p "fixture: nested" payload))
          (should (string-match-p "paths excluded by tool policy" payload))
          (should-not (string-match-p "fixture: private\\|fixture: hidden\\|sensitive-name" payload)))))))

(ert-deftest gptel-agent-access-policy-outside-literal-link-needs-approval ()
  (gptel-agent-access-test--with-project
    (let ((gptel-agent-policy--definitions (make-hash-table :test #'eq))
          (alias (expand-file-name "link" front)))
      (make-symbolic-link (expand-file-name "data.txt" back) alias)
      (gptel-agent-define-tool-policy 'one-link :allow '((:tool "Read" :args (:file_path "link"))))
      (with-current-buffer parent (setq-local gptel-agent-tool-policy 'one-link))
      (setq fsm (gptel-agent-instructions-test--request parent))
      (let ((pending (gptel-agent-access-test--ask fsm "Read" '(:file_path "link"))))
        (should pending)
        (should-not (string-match-p "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload fsm)))
        (gptel--accept-tool-calls pending)
        (should (string-match-p "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload fsm)))))))

(ert-deftest gptel-agent-access-policy-broad-read-keeps-outside-approval ()
  (gptel-agent-access-test--with-project
    (let ((gptel-agent-policy--definitions (make-hash-table :test #'eq)))
      (gptel-agent-define-tool-policy 'reads :allow '((:tool "Read")))
      (with-current-buffer parent (setq-local gptel-agent-tool-policy 'reads))
      (setq fsm (gptel-agent-instructions-test--request parent))
      (let ((calls (gptel-agent-access-test--ask fsm "Read" (list :file_path (concat back "data.txt")))))
        (should calls)
        (gptel--accept-tool-calls calls)
        (should (string-match-p "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload fsm)))))))

(ert-deftest gptel-agent-access-read-one-call-all-providers ()
  (dolist (backend (list (gptel-make-openai "access-openai" :key "unused" :models '(test))
                         (gptel-make-openai-responses "access-responses" :key "unused" :models '(test))
                         (gptel-make-anthropic "access-anthropic" :key "unused" :models '(test))
                         (gptel-make-gemini "access-gemini" :models '(test))
                         (gptel-make-ollama "access-ollama" :models '(test))))
    (let ((gptel-agent-instructions-test--backend backend))
      (gptel-agent-access-test--with-project
       (setq fsm (gptel-agent-instructions-test--request parent))
       (let ((calls (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt"))))
         (should (= (length calls) 1))
         (should (equal (plist-get (cadar calls) :file_path) (concat back "data.txt")))
         (should-not (string-match-p "BACK-INSTRUCTION" (gptel-agent-instructions-test--payload fsm)))
         (should-not (string-match-p "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload fsm)))
         (with-temp-buffer
           (setq default-directory root)
           (gptel--accept-tool-calls calls)
           (should (equal default-directory root)))
         (should (string-match-p "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload fsm)))
         (should (string-match-p "BACK-INSTRUCTION" (gptel-agent-instructions-test--payload fsm)))
         (should (equal (buffer-local-value 'default-directory parent) front))
         (should (equal (buffer-local-value 'gptel-agent-instructions--boundary parent) front))
         (should-error (apply (gptel-tool-function (caar calls))
                              (gptel--map-tool-args (caar calls) (cadar calls))))
         ;; Neither the same path nor another outside call inherits approval.
         (let ((again (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt"))))
           (should again)
           (gptel-agent-allow-outside-access again)
           (should-not (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt")))))))))

(ert-deftest gptel-agent-access-settings-and-skill-grants-do-not-bypass ()
  (dolist (setting '(nil auto t))
    (dolist (instructions '(nil t))
      (gptel-agent-access-test--with-project
       (with-current-buffer parent
         (setq gptel-confirm-tool-calls setting
               gptel-agent-use-project-instructions instructions
               gptel-pre-tool-call-functions (list (lambda (_) '(:confirm nil)))))
       (setq fsm (gptel-agent-instructions-test--request parent))
       (let ((grant (gptel--copy-tool (gptel-get-tool "Read"))))
         (setf (gptel-tool-confirm grant) nil
               (plist-get (gptel-fsm-info fsm) :tools) (list grant)))
       (should (gptel-agent-access-test--ask fsm "Read" (list :file_path (concat back "data.txt"))))))))

(ert-deftest gptel-agent-access-supervised-reads-use-live-request ()
  (gptel-agent-access-test--with-project
   (let ((scope (gptel-agent-supervise parent))
         (args '(:file_path "../backend/data.txt"))
         observed)
     (with-current-buffer parent
       (setq-local gptel-pre-tool-call-functions
                   (list (lambda (call) (push (plist-get call :name) observed) nil)))
       (setq fsm (gptel-request "Read outside" :buffer parent :stream nil :callback #'ignore
                   :transforms (list #'gptel-agent-instructions--transform
                                     (lambda (request)
                                       (gptel-agent-supervision-allow-outside-reads scope request)))
                   :fsm (gptel-make-fsm :table gptel-send--transitions
                                        :handlers gptel-send--handlers))))
     (should-not (gptel-agent-access-test--ask fsm "Read" args))
     (should (equal observed '("Read")))
     (should (string-match-p "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload fsm)))
     (should (string-match-p "BACK-INSTRUCTION" (gptel-agent-instructions-test--payload fsm)))
     (with-current-buffer parent
       (should-not gptel-agent-access--grant)
       (should (gptel-agent-access--outside-p "Read" args))
       (should (gptel-agent-access--outside-p "Write" args fsm))
       (should-error (gptel-agent-access--outside-p "Read" '(:file_path "/ssh:host:/data") fsm)))
     (gptel-agent-supervision-stop scope)
     (with-current-buffer parent (should (gptel-agent-access--outside-p "Read" args fsm))))))

(ert-deftest gptel-agent-access-auto-approval-without-agent-transforms ()
  (dolist (start '(setup pending retry))
    (gptel-agent-access-test--with-project
      (let ((scope (gptel-agent-supervise parent))
            (gptel-agent-history-directory (expand-file-name "history/" root))
            (gptel-agent-review-apply-immediately nil))
        (with-current-buffer parent
          (setq-local gptel-confirm-tool-calls t
                      gptel-agent-use-project-instructions nil
                      gptel-pre-tool-call-functions '(smv/gptel-ediff-tool-call))
          (setq fsm
                (gptel-request "Edit" :buffer parent :stream nil :callback #'ignore
                  :transforms (when (eq start 'setup)
                                (list (lambda (request)
                                        (gptel-agent-supervision-set-auto-approve-tools
                                         scope t request))))
                  :fsm (gptel-make-fsm :table gptel-send--transitions
                                       :handlers gptel-send--handlers)))
          (when (eq start 'retry)
            (should-not (gptel-agent--workers-for fsm))
            (setf (plist-get (gptel-fsm-info fsm) :error) "Unavailable"
                  (plist-get (gptel-fsm-info fsm) :http-status) "503")
            (gptel--fsm-transition fsm 'ERRS)
            (gptel-agent-supervision-set-auto-approve-tools scope t)
            (gptel-agent-supervision-retry scope fsm)
            (setf (plist-get (gptel-fsm-info fsm) :error) nil)
            (gptel--fsm-transition fsm 'WAIT))
          ;; An outside write defers its pre-tool hooks until acceptance.
          (dolist (path (list (concat back "outside") (concat front "inside")))
            (let* ((calls (gptel-agent-access-test--ask
                           fsm "Write" (list :file_path path :content "approved")))
                   (info (gptel-fsm-info fsm)))
              (should calls)
              (should-not (file-exists-p path))
              (when (eq start 'pending)
                (gptel-agent-supervision-set-auto-approve-tools scope t fsm)
                (should (eq info (gptel-fsm-info fsm))))
              (gptel--accept-tool-calls calls)
              (should (file-exists-p path))
              (should-not gptel-agent-review--queue)
              (should-not gptel-agent-access--grant)
              (should (eq gptel-confirm-tool-calls t))))
          ;; Switching modes cannot discard or apply an existing review.
          (gptel-agent-supervision-set-auto-approve-tools scope nil)
          (should-not (gptel-agent-access-test--ask
                       fsm "Write" '(:file_path "staged" :content "first")))
          (let ((queue gptel-agent-review--queue))
            (should queue)
            (gptel-agent-supervision-set-auto-approve-tools scope t)
            (should-not (gptel-agent-access-test--ask
                         fsm "Write" '(:file_path "staged" :content "second")))
            (should (eq gptel-agent-review--queue queue))
            (should (equal (plist-get (car (gptel-agent-review--queue-files queue)) :after)
                           "second"))
            (should-not (file-exists-p "staged")))
          (gptel-agent-supervision-stop scope)
          (should-not (gptel-agent--supervision-auto-approve-tools-p fsm))
          (should-error (gptel-agent-supervision-set-auto-approve-tools scope t)
                        :type 'user-error))))))

(ert-deftest gptel-agent-access-remember-across-calls-and-turns ()
  (dolist (instructions '(nil t))
    (gptel-agent-access-test--with-project
     (with-current-buffer parent (setq gptel-agent-use-project-instructions instructions))
     (setq fsm (gptel-agent-instructions-test--request parent))
     (let ((calls (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt"))))
       (should calls)
       ;; Acceptance can happen in a different buffer, as for worker previews.
       (with-temp-buffer
         (gptel-agent-allow-outside-access calls)
         (should-not gptel-agent-access--grant)))
     (should (buffer-local-value 'gptel-agent-access--grant parent))
     (should-not (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt")))
     (should-not (gptel-agent-access-test--ask fsm "Write" '(:file_path "../backend/new.txt" :content "new")))
     (should (file-exists-p (concat back "new.txt")))
     (setq fsm (gptel-agent-instructions-test--request parent))
     (should-not (gptel-agent-access-test--ask fsm "PathInfo" (list :path root)))
     (should (equal (buffer-local-value 'default-directory parent) front))
     (should (equal (buffer-local-value 'gptel-agent-instructions--boundary parent) front))
     (with-current-buffer parent (gptel-agent-revoke-outside-access))
     (should (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt"))))))

(ert-deftest gptel-agent-access-remember-survives-instruction-deferral ()
  (gptel-agent-access-test--with-project
   (setq fsm (gptel-agent-instructions-test--request parent))
   (let* ((path (concat back "new.txt"))
          (args (list :file_path path :content "new"))
          (calls (gptel-agent-access-test--ask fsm "Write" args)))
     (should calls)
     (gptel-agent-allow-outside-access calls)
     (should-not (file-exists-p path))
     (should (string-match-p "Deferred before staging" (gptel-agent-instructions-test--payload fsm)))
     (should-not (gptel-agent-access-test--ask fsm "Write" args))
     (should (file-exists-p path))
     ;; A later instruction change must still defer the write.
     (gptel-agent-instructions-test--write (concat back "AGENTS.md") "UPDATED-INSTRUCTION")
     (should-not (gptel-agent-access-test--ask fsm "Write" (list :file_path path :content "changed")))
     (should (equal (with-temp-buffer (insert-file-contents path) (buffer-string)) "new"))
     (should (string-match-p "UPDATED-INSTRUCTION" (gptel-agent-instructions-test--payload fsm))))))

(ert-deftest gptel-agent-access-remember-preserves-confirmations-and-reviews ()
  (gptel-agent-access-test--with-project
   (with-current-buffer parent (setq gptel-agent-use-project-instructions nil))
   (setq fsm (gptel-agent-instructions-test--request parent))
   (gptel-agent-allow-outside-access
    (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt")))
   (with-current-buffer parent (setq gptel-confirm-tool-calls t))
   (let ((calls (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt"))))
     (should calls)
     (gptel--accept-tool-calls calls))
   (with-current-buffer parent
     (setq gptel-confirm-tool-calls 'auto
           gptel-pre-tool-call-functions '(smv/gptel-ediff-tool-call)))
   (should-not (gptel-agent-access-test--ask fsm "Write" '(:file_path "../backend/new.txt" :content "new")))
   (should (buffer-local-value 'gptel-agent-review--queue parent))
   (should (file-exists-p (concat back "new.txt")))))

(ert-deftest gptel-agent-access-remember-expires-on-directory-change ()
  (gptel-agent-access-test--with-project
   (setq fsm (gptel-agent-instructions-test--request parent))
   (gptel-agent-allow-outside-access
    (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt")))
   (with-current-buffer parent (cd back))
   ;; A new turn in another directory revokes even before a file tool runs.
   (setq fsm (gptel-agent-instructions-test--request parent))
   (should-not (buffer-local-value 'gptel-agent-access--grant parent))
   (with-current-buffer parent (cd front))
   (should (gptel-agent-access-test--ask fsm "Read" (list :file_path (concat root "old.txt"))))
   (should-not (buffer-local-value 'gptel-agent-access--grant parent))))

(ert-deftest gptel-agent-access-remember-still-rejects-remote-targets ()
  (gptel-agent-access-test--with-project
   (setq fsm (gptel-agent-instructions-test--request parent))
   (gptel-agent-allow-outside-access
    (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt")))
   (should-not (gptel-agent-access-test--ask fsm "Read" '(:file_path "/ssh:host:/data.txt")))
   (should (string-match-p "do not support remote targets" (gptel-agent-instructions-test--payload fsm)))))

(ert-deftest gptel-agent-access-write-discovers-instructions-after-approval ()
  (gptel-agent-access-test--with-project
   (setq fsm (gptel-agent-instructions-test--request parent))
   (let* ((path (concat back "new.txt"))
          (args (list :file_path path :content "new"))
          (calls (gptel-agent-access-test--ask fsm "Write" args)))
     (should calls)
     (should-not (file-exists-p path))
     (gptel--accept-tool-calls calls)
     (should-not (file-exists-p path))
     (should (string-match-p "Deferred before staging" (gptel-agent-instructions-test--payload fsm)))
     (should (string-match-p "BACK-INSTRUCTION" (gptel-agent-instructions-test--payload fsm)))
     (setq calls (gptel-agent-access-test--ask fsm "Write" args))
     (should calls)
     (gptel--accept-tool-calls calls)
     (should (file-exists-p path))
     (should (equal (buffer-local-value 'default-directory parent) front)))))

(ert-deftest gptel-agent-access-review-does-not-stage-until-approved ()
  (gptel-agent-access-test--with-project
   (with-current-buffer parent
     (setq gptel-agent-use-project-instructions nil
           gptel-confirm-tool-calls 'auto
           gptel-pre-tool-call-functions '(smv/gptel-ediff-tool-call)))
   (setq fsm (gptel-agent-instructions-test--request parent))
   (let* ((path (concat back "new.txt"))
          (calls (gptel-agent-access-test--ask fsm "Write" (list :file_path path :content "new"))))
     (should calls)
     (should-not (file-exists-p path))
     (should-not (buffer-local-value 'gptel-agent-review--queue parent))
     (gptel--accept-tool-calls calls)
     (should (buffer-local-value 'gptel-agent-review--queue parent))
     (should (file-exists-p path)))))

(ert-deftest gptel-agent-access-stale-approvals-cannot-write ()
  (dolist (action '(abort directory symlink arguments))
    (gptel-agent-access-test--with-project
     (with-current-buffer parent (setq gptel-agent-use-project-instructions nil))
     (make-symbolic-link back (concat front "link"))
     (setq fsm (gptel-agent-instructions-test--request parent))
     (let* ((calls (gptel-agent-access-test--ask fsm "Write" '(:file_path "link/new.txt" :content "new")))
            (tool (caar calls))
            (values (gptel--map-tool-args tool (cadar calls))))
       (should calls)
       (pcase action
         ('abort (gptel--fsm-transition fsm 'ABRT))
         ('directory (with-current-buffer parent (cd root)))
         ('symlink (delete-file (concat front "link"))
                   (make-symbolic-link root (concat front "link")))
         ('arguments (setcar values (concat back "other.txt"))))
       (let ((gptel-agent-access--remember t))
         (should-error (apply (gptel-tool-function tool) values)))
       (should-not (buffer-local-value 'gptel-agent-access--grant parent))
       (should-not (file-exists-p (concat back "new.txt")))
       (should-not (file-exists-p (concat root "new.txt")))
       (should-not (file-exists-p (concat back "other.txt")))))))

(ert-deftest gptel-agent-access-outside-symlink-entry-deletion-requires-approval ()
  (dolist (retarget '(nil t))
    (gptel-agent-access-test--with-project
      (with-current-buffer parent (setq gptel-agent-use-project-instructions nil))
      (let ((gptel-agent-history-directory (expand-file-name "history/" root))
            (alias (concat back "alias"))
            (target "../frontend/AGENTS.md"))
        (make-symbolic-link target alias)
        (setq fsm (gptel-agent-instructions-test--request parent))
        (let* ((args (list :mode "patch" :file_path "../backend/alias"
                           :new_str (concat "--- alias\n+++ /dev/null\n@@ -1 +0,0 @@\n-"
                                            target "\n\\ No newline at end of file\n")))
               (pending (gptel-agent-access-test--ask fsm "Edit" args)))
          (should pending)
          (should (equal (file-symlink-p alias) target))
          (when retarget
            (delete-file alias)
            (make-symbolic-link "data.txt" alias))
          (gptel--accept-tool-calls pending)
          (if retarget
              (progn
                (should (equal (file-symlink-p alias) "data.txt"))
                (should (string-match-p "target changed"
                                        (gptel-agent-instructions-test--payload fsm))))
            (should-not (file-symlink-p alias))
            (should-not (file-exists-p alias)))
          (should (file-exists-p (concat front "AGENTS.md")))
          (should (file-exists-p (concat back "data.txt"))))))))

(ert-deftest gptel-agent-access-unlinks-local-entry-with-outside-referent ()
  (gptel-agent-access-test--with-project
    (with-current-buffer parent (setq gptel-agent-use-project-instructions nil))
    (let ((gptel-agent-history-directory (expand-file-name "history/" root))
          (target (expand-file-name "data.txt" back))
          (alias (expand-file-name "alias" front)))
      (make-symbolic-link target alias)
      (setq fsm (gptel-agent-instructions-test--request parent))
      (should-not (gptel-agent-access-test--ask
                   fsm "Edit" '(:mode "batch" :root_directory "."
                                :operations [(:operation "delete" :file_path "alias")])))
      (should-not (file-symlink-p alias))
      (should-not (file-exists-p alias))
      (should (equal (with-temp-buffer (insert-file-contents target) (buffer-string))
                     "OUTSIDE-CONTENT")))))

(ert-deftest gptel-agent-access-staged-unlink-write-and-read-use-local-entry ()
  (pcase-dolist (`(,referent ,policy)
                '(("missing.txt" nil) ("../backend/data.txt" nil)
                  ("missing.txt" staged-local) ("../backend/data.txt" staged-local)))
    (gptel-agent-access-test--with-project
      (let ((alias (expand-file-name "link.txt" front))
            (gptel-agent-history-directory (expand-file-name "history/" root))
            (gptel-agent-review-apply-immediately nil)
            (gptel-agent-policy--definitions (make-hash-table)))
        (when policy
          (gptel-agent-define-tool-policy
           policy :allow '((:tool "Edit" :args (:operations (every (object :file_path (under workspace)))))
                           (:tool "Write" :args (:file_path (under workspace)))
                           (:tool "Read" :args (:file_path (under workspace))))))
        (make-symbolic-link referent alias)
        (with-current-buffer parent
          (setq-local gptel-agent-tool-policy policy
                      gptel-confirm-tool-calls 'auto
                      gptel-pre-tool-call-functions '(smv/gptel-ediff-tool-call)))
        (setq fsm (gptel-agent-instructions-test--request parent))
        (cl-letf (((symbol-function 'display-buffer) #'ignore))
          ;; Use separate backend responses so every access and instructions
          ;; prehook has to resolve the path from the owner's pending review.
          (dolist (call '(("Edit" (:mode "batch" :root_directory "."
                                   :operations [(:operation "delete" :file_path "link.txt")]))
                          ("Write" (:file_path "link.txt" :content "local replacement"))
                          ("Read" (:file_path "link.txt"))))
            (should-not (gptel-agent-access-test--ask fsm (car call) (cadr call)))
            (should (eq (gptel-fsm-state fsm) 'WAIT))
            (should (equal (plist-get (gptel-fsm-info fsm) :agent-instructions-targets)
                           (list front)))
            (should (equal (file-symlink-p alias) referent))))
        (let* ((data (plist-get (gptel-fsm-info fsm) :data))
               (messages (or (plist-get data :input) (plist-get data :messages)))
               (result (car (last (append messages nil)))))
          (should (or (equal (plist-get result :role) "tool")
                      (equal (plist-get result :type) "function_call_output")))
          (should (equal (or (plist-get result :output) (plist-get result :content))
                         "local replacement")))
        (when (equal referent "../backend/data.txt")
          ;; Removing the review hook sends Read to disk.  A pending local
          ;; replacement cannot authorize the physical link's outside target.
          (with-current-buffer parent (setq-local gptel-pre-tool-call-functions nil))
          (let* ((disk-fsm (gptel-agent-instructions-test--request parent))
                 (pending (gptel-agent-access-test--ask disk-fsm "Read" '(:file_path "link.txt")))
                 (payload (gptel-agent-instructions-test--payload disk-fsm)))
            (if policy
                (progn (should-not pending)
                       (should (string-match-p "Tool policy denied Read" payload)))
              (should pending))
            (should-not (string-match-p "OUTSIDE-CONTENT" payload))))
        (let ((queue (buffer-local-value 'gptel-agent-review--queue parent)))
          (should (= 1 (length (gptel-agent-review--queue-files queue))))
          (with-current-buffer (gptel-agent-review--queue-buffer queue)
            (gptel-agent-review-accept-all)
            (gptel-agent-review-done)))
        (should-not (file-symlink-p alias))
        (should (equal (with-temp-buffer (insert-file-contents alias) (buffer-string))
                       "local replacement"))
        (should-not (file-exists-p (expand-file-name "missing.txt" front)))
        (should (equal (with-temp-buffer
                         (insert-file-contents (expand-file-name "data.txt" back)) (buffer-string))
                       "OUTSIDE-CONTENT"))))))

(ert-deftest gptel-agent-access-disk-hook-cannot-use-a-staged-link-replacement ()
  (gptel-agent-access-test--with-project
    (let ((alias (expand-file-name "link.txt" front))
          (gptel-agent-history-directory (expand-file-name "history/" root))
          (gptel-agent-review-apply-immediately nil)
          hook-ran)
      (make-symbolic-link "../backend/data.txt" alias)
      (with-current-buffer parent
        (setq-local gptel-confirm-tool-calls 'auto
                    gptel-pre-tool-call-functions '(smv/gptel-ediff-tool-call)))
      (setq fsm (gptel-agent-instructions-test--request parent))
      (cl-letf (((symbol-function 'display-buffer) #'ignore))
        (should-not (gptel-agent-access-test--ask
                     fsm "Edit" '(:mode "batch" :root_directory "."
                                  :operations [(:operation "delete" :file_path "link.txt")
                                               (:operation "write" :file_path "link.txt" :content "staged")]))))
      (let* ((queue (buffer-local-value 'gptel-agent-review--queue parent))
             (file (car (gptel-agent-review--queue-files queue))))
        (should (equal (plist-get file :after) "staged")))
      (should (equal (file-symlink-p alias) "../backend/data.txt"))
      ;; Additional prehooks can open the disk operand themselves.  Preserve
      ;; its outside guard before any such hook runs.
      (with-current-buffer parent
        (add-hook 'gptel-pre-tool-call-functions (lambda (_) (setq hook-ran t) nil) nil t))
      (setq fsm (gptel-agent-instructions-test--request parent))
      (let ((pending (gptel-agent-access-test--ask fsm "Read" '(:file_path "link.txt"))))
        (should (= 1 (length pending)))
        (should-not hook-ran)
        (should-not (string-search "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload fsm)))
        (with-current-buffer parent (gptel--reject-tool-calls pending))
        (should-not (string-search "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload fsm)))))))

(ert-deftest gptel-agent-access-unlink-uses-local-instruction-scope ()
  (dolist (batch '(nil t))
    (gptel-agent-access-test--with-project
      (let* ((link (concat front "AGENTS.md"))
             (target (concat back "data.txt"))
             (relative (file-relative-name target front))
             (args (if batch '(:mode "batch" :root_directory "."
                               :operations [(:operation "delete" :file_path "AGENTS.md")])
                     (list :mode "patch" :file_path "AGENTS.md"
                           :new_str (concat "--- AGENTS.md\n+++ /dev/null\n@@ -1 +0,0 @@\n-"
                                            relative "\n\\ No newline at end of file\n"))))
             (gptel-agent-history-directory (expand-file-name "history/" root)))
        (make-symbolic-link relative link t)
        (setq fsm (gptel-agent-instructions-test--request parent))
        (should (string-match-p "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload fsm)))
        ;; Changed local rules defer the mutation until the next model turn,
        ;; even though the link itself is inside the workspace.
        (gptel-agent-instructions-test--write target "NEW-SHARED-RULE")
        (should-not (gptel-agent-access-test--ask fsm "Edit" args))
        (should (equal (file-symlink-p link) relative))
        (should (string-match-p "Deferred before staging" (gptel-agent-instructions-test--payload fsm)))
        (should-not (gptel-agent-access-test--ask fsm "Edit" args))
        (should-not (file-symlink-p link))
        (should (equal (with-temp-buffer (insert-file-contents target) (buffer-string))
                       "NEW-SHARED-RULE"))
        (should-not (string-match-p "BACK-INSTRUCTION" (gptel-agent-instructions-test--payload fsm)))
        (should (equal (buffer-local-value 'gptel-agent-instructions--targets parent)
                       (list front)))))))

(ert-deftest gptel-agent-access-async-searches-ask-and-complete ()
  (dolist (name '("Glob" "Grep"))
    (gptel-agent-access-test--with-project
     (setq fsm (gptel-agent-instructions-test--request parent))
     (let ((calls (gptel-agent-access-test--ask
                   fsm name (if (equal name "Glob")
                                (list :root_directory back :pattern "*.txt")
                              (list :path back :regex "OUTSIDE-CONTENT")))))
       (should calls)
       (gptel--accept-tool-calls calls)
       (let ((deadline (+ (float-time) 10)))
         (while (and (eq (gptel-fsm-state fsm) 'TOOL) (< (float-time) deadline))
           (accept-process-output nil 0.02)))
       (should (eq (gptel-fsm-state fsm) 'WAIT))
       (should (string-match-p "data.txt" (gptel-agent-instructions-test--payload fsm)))
       (should (equal (buffer-local-value 'default-directory parent) front))))))

(ert-deftest gptel-agent-access-stale-async-approval-finishes-once-without-grant ()
  (dolist (name '("Grep" "Glob"))
    (gptel-agent-access-test--with-project
      (setq fsm (gptel-agent-instructions-test--request parent))
      (let* ((calls (gptel-agent-access-test--ask
                     fsm name (if (equal name "Grep")
                                  (list :path back :regex "OUTSIDE-CONTENT")
                                (list :root_directory back :pattern "*.txt"))))
             (done (nth 2 (car calls))) results)
        (should (eq (gptel-fsm-state fsm) 'TOOL))
        (setf (nth 2 (car calls))
              (lambda (result) (push result results) (funcall done result)))
        (with-current-buffer parent (cd root))
        (cl-letf (((symbol-function 'gptel-agent--grep)
                   (lambda (&rest _) (ert-fail "Executed stale Grep")))
                  ((symbol-function 'gptel-agent--glob)
                   (lambda (&rest _) (ert-fail "Executed stale Glob"))))
          (gptel-agent-allow-outside-access calls)
          ;; A retained approval cannot deliver a second result to a later round.
          (gptel-agent-allow-outside-access calls))
        (should (= (length results) 1))
        (should (string-match-p "Error: .*changed.*fresh call" (car results)))
        (should (eq (gptel-fsm-state fsm) 'WAIT))
        (should (= 2 (length requests)))
        (should (string-search (car results) (gptel-agent-instructions-test--payload fsm)))
        (should-not (buffer-local-value 'gptel-agent-access--grant parent))
        (should-not (buffer-local-value 'gptel-agent-access--folders parent))))))

(ert-deftest gptel-agent-access-api-without-pre-tool-still-asks ()
  (gptel-agent-access-test--with-project
   (with-current-buffer parent
     (setq fsm (gptel-request "Read" :buffer parent :callback #'ignore
                              :transforms '(gptel-agent-instructions--transform))))
   (should-not (assq 'TPRE (gptel-fsm-handlers fsm)))
   (let ((calls (gptel-agent-access-test--ask fsm "Read" (list :file_path (concat back "data.txt")))))
     (should calls)
     (gptel--accept-tool-calls calls)
     (should (string-match-p "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload fsm))))))

(ert-deftest gptel-agent-access-mixed-batch-runs-local-call-while-outside-waits ()
  (gptel-agent-access-test--with-project
   (with-current-buffer parent (setq gptel-agent-use-project-instructions nil))
   (setq fsm (gptel-agent-instructions-test--request parent))
   (let* ((info (gptel-fsm-info fsm)) pending
          (calls (list (list :id "local" :name "Write" :args (list :file_path "local.txt" :content "local"))
                       (list :id "outside" :name "Write" :args (list :file_path "../backend/new.txt" :content "outside")))))
     (setf (plist-get info :callback)
           (lambda (response _info)
             (when (eq (car-safe response) 'tool-call) (setq pending (cdr response)))))
     (gptel--parse-response
      (plist-get info :backend)
      (if (gptel-openai-responses-p (plist-get info :backend))
          `(:output ,(vconcat (mapcar (lambda (call)
                                        `(:type "function_call" :call_id ,(plist-get call :id)
                                                :name ,(plist-get call :name)
                                                :arguments ,(gptel--json-encode (plist-get call :args))))
                                      calls)))
        `(:choices [(:message (:role "assistant" :content :null
                                     :tool_calls ,(vconcat
                                                   (mapcar (lambda (call)
                                                             `(:id ,(plist-get call :id) :type "function"
                                                                   :function (:name ,(plist-get call :name)
                                                                                    :arguments ,(gptel--json-encode (plist-get call :args)))))
                                                           calls))))])) info)
     (gptel--fsm-transition fsm 'TYPE)
     (gptel--fsm-transition fsm)
     (should (= (length pending) 1))
     (should (file-exists-p (concat front "local.txt")))
     (should-not (file-exists-p (concat back "new.txt")))
     (with-current-buffer parent (gptel--reject-tool-calls pending))
     (should-not (file-exists-p (concat back "new.txt")))
     (gptel--fsm-transition fsm 'ABRT)
     (gptel--accept-tool-calls pending)
     (should-not (file-exists-p (concat back "new.txt"))))))

(ert-deftest gptel-agent-access-batch-edit-inherited-review-hooks-wait ()
  (gptel-agent-access-test--with-project
   (with-current-buffer parent
     (setq gptel-agent-use-project-instructions nil gptel-confirm-tool-calls 'auto
           gptel-pre-tool-call-functions '(t)))
   (setq fsm (gptel-agent-instructions-test--request parent))
   (let ((calls (gptel-agent-access-test--ask
                 fsm "Edit" (list :mode "batch" :root_directory root
                                  :operations [(:operation "write" :file_path "frontend/local.txt" :content "local")
                                               (:operation "write" :file_path "backend/new.txt" :content "outside")]))))
     (should calls)
     (should-not (buffer-local-value 'gptel-agent-review--queue parent))
     (should-not (file-exists-p (concat front "local.txt")))
     (should-not (file-exists-p (concat back "new.txt")))
     (gptel--accept-tool-calls calls)
     (should (file-exists-p (concat front "local.txt")))
     (should (file-exists-p (concat back "new.txt"))))))

(ert-deftest gptel-agent-access-other-file-tools-use-single-call-approval ()
  (dolist (name '("PathInfo" "Mkdir" "Rmdir" "Insert" "Edit"))
    (gptel-agent-access-test--with-project
     (with-current-buffer parent (setq gptel-agent-use-project-instructions nil))
     (make-directory (concat back "empty"))
     (setq fsm (gptel-agent-instructions-test--request parent))
     (let* ((args (pcase name
                    ("PathInfo" (list :path (concat back "data.txt")))
                    ("Mkdir" (list :directory_path (concat back "new/nested")))
                    ("Rmdir" (list :directory_path (concat back "empty")))
                    ("Insert" (list :file_path (concat back "data.txt") :line_number -1 :new_str "added"))
                    ("Edit" (list :mode "replace" :file_path (concat back "data.txt")
                                  :old_str "OUTSIDE-CONTENT" :new_str "changed"))))
            (calls (gptel-agent-access-test--ask fsm name args)))
       (should calls)
       (gptel--accept-tool-calls calls)
       (should (eq (gptel-fsm-state fsm) 'WAIT))
       (should (equal (buffer-local-value 'default-directory parent) front))
       (pcase name
         ("Mkdir" (should (file-directory-p (concat back "new/nested"))))
         ("Rmdir" (should-not (file-exists-p (concat back "empty"))))
         ((or "Insert" "Edit")
          (should (string-match-p (if (equal name "Insert") "added" "changed")
                                  (with-temp-buffer
                                    (insert-file-contents (concat back "data.txt"))
                                    (buffer-string))))))))))

(ert-deftest gptel-agent-access-worker-approval-stays-in-worker-directory ()
  (gptel-agent-access-test--with-project
   (gptel-agent-workers-test--with-chat
    (with-current-buffer parent
      (cd front)
      (setq-local gptel-agent-preset '(:tools ("Read"))))
    (let* ((run (gptel-agent-workers-test--launch fsm))
           (child (gptel-agent--run-child-buffer run))
           (worker (gptel-agent--run-fsm run)))
      (gptel-agent-workers-test--tool worker "Read" '(:file_path "../backend/data.txt"))
      (with-current-buffer parent
        (let* ((overlay (cl-find-if (lambda (ov) (overlay-get ov 'gptel-tool))
                                    (overlays-in (point-min) (point-max))))
               (calls (overlay-get overlay 'gptel-tool)))
          (should (equal (gptel-tool-name (caar calls)) "Read"))
          (gptel--accept-tool-calls calls overlay)))
      (should (equal (buffer-local-value 'default-directory child) front))
      (should (equal (buffer-local-value 'default-directory parent) front))
      (should (string-match-p "OUTSIDE-CONTENT" (gptel-agent-instructions-test--payload worker)))
      (gptel-agent-workers-test--answer worker "Done")))))

(ert-deftest gptel-agent-access-worker-grant-belongs-to-worker ()
  (gptel-agent-access-test--with-project
   (gptel-agent-workers-test--with-chat
    (with-current-buffer parent
      (cd front)
      (setq-local gptel-agent-preset '(:tools ("Read"))))
    (let* ((run (gptel-agent-workers-test--launch fsm))
           (child (gptel-agent--run-child-buffer run))
           (worker (gptel-agent--run-fsm run)))
      (gptel-agent-workers-test--tool worker "Read" '(:file_path "../backend/data.txt"))
      (with-current-buffer parent
        (let* ((overlay (cl-find-if (lambda (ov) (overlay-get ov 'gptel-tool))
                                   (overlays-in (point-min) (point-max))))
               (prompt (car (overlay-get overlay 'prompt))))
          (should (string-match-p "allow all outside paths" (overlay-get prompt 'before-string)))
          (goto-char (overlay-start overlay))
          (call-interactively (lookup-key gptel-tool-call-actions-map (kbd "C-c C-a")))))
      (should (buffer-local-value 'gptel-agent-access--grant child))
      (should-not (buffer-local-value 'gptel-agent-access--grant parent))
      (should-not (gptel-agent-access-test--ask worker "Read" '(:file_path "../backend/data.txt")))
      (gptel-agent-workers-test--answer worker "Done")))))

(ert-deftest gptel-agent-access-minibuffer-offers-once-or-remember ()
  (dolist (choice '(?y ?a ?n))
    (gptel-agent-access-test--with-project
     (setq fsm (gptel-agent-instructions-test--request parent))
     (let* ((calls (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt")))
            (info (gptel-fsm-info fsm)))
       (cl-letf (((symbol-function 'read-multiple-choice)
                  (lambda (_prompt choices &rest _)
                    (should (assq ?a choices))
                    (assq choice choices))))
         (gptel--display-tool-calls calls info t))
       (should (eq (and (buffer-local-value 'gptel-agent-access--grant parent) t) (= choice ?a)))
       (when (= choice ?n) (gptel--fsm-transition fsm 'ABRT))))))

(ert-deftest gptel-agent-access-workers-do-not-inherit-grants ()
  (gptel-agent-access-test--with-project
   (gptel-agent-workers-test--with-chat
    (with-current-buffer parent
      (cd front)
      (setq-local gptel-agent-preset '(:tools ("Read"))))
    (push (gptel-get-tool "Read") (plist-get (gptel-fsm-info fsm) :tools))
    (gptel-agent-allow-outside-access
     (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt")))
    (should (buffer-local-value 'gptel-agent-access--grant parent))
    (let* ((run (gptel-agent-workers-test--launch fsm))
           (child (gptel-agent--run-child-buffer run))
           (worker (gptel-agent--run-fsm run)))
      (should-not (buffer-local-value 'gptel-agent-access--grant child))
      (should (gptel-agent-access-test--ask worker "Read" '(:file_path "../backend/data.txt")))
      (gptel--fsm-transition worker 'ABRT)))))

(ert-deftest gptel-agent-access-discussions-do-not-inherit-grants ()
  (gptel-agent-access-test--with-project
   (gptel-agent-discussion-test--with-chat
    (with-current-buffer parent (cd front))
    (push (gptel-get-tool "Read") (plist-get (gptel-fsm-info fsm) :tools))
    (gptel-agent-allow-outside-access
     (gptel-agent-access-test--ask fsm "Read" '(:file_path "../backend/data.txt")))
    (should (buffer-local-value 'gptel-agent-access--grant parent))
    (setq chat (gptel-agent-discussion-test--spawn fsm parent))
    (let ((child (gptel-agent-discussion--chat-buffer chat))
          (worker (gptel-agent-discussion--chat-fsm chat)))
      (should-not (buffer-local-value 'gptel-agent-access--grant child))
      (push (gptel-get-tool "Read") (plist-get (gptel-fsm-info worker) :tools))
      (should (gptel-agent-access-test--ask worker "Read" '(:file_path "../backend/data.txt")))))))

(ert-deftest gptel-agent-access-discussion-approval-and-cancellation ()
  (dolist (approve '(nil once remember))
    (gptel-agent-access-test--with-project
     (gptel-agent-discussion-test--with-chat
      (with-current-buffer parent (cd front))
      (setq chat (gptel-agent-discussion-test--spawn fsm parent))
      (let* ((child (gptel-agent-discussion--chat-buffer chat))
             (worker (gptel-agent-discussion--chat-fsm chat))
             (path (concat back "new.txt")))
        (with-current-buffer child (setq gptel-agent-use-project-instructions nil))
        (push (gptel-get-tool "Write") (plist-get (gptel-fsm-info worker) :tools))
        (gptel-agent-workers-test--tool worker "Write" (list :file_path path :content "new"))
        (let* ((pending (car (gptel-agent-discussion--chat-pending chat)))
               (calls (gptel-agent-discussion--interaction-calls pending))
               (overlay (car (gptel-agent-discussion--interaction-overlays pending))))
          (should calls)
          (should-not (file-exists-p path))
          (with-current-buffer child
            (pcase approve
              ('remember (gptel-agent-allow-outside-access calls overlay))
              ('once (gptel--accept-tool-calls calls overlay))
              (_ (gptel--reject-tool-calls calls overlay))))
          (should (eq (file-exists-p path) (and approve t)))
          (should (eq (and (buffer-local-value 'gptel-agent-access--grant child) t)
                      (eq approve 'remember)))
          (should-not (buffer-local-value 'gptel-agent-access--grant parent))
          (should (equal (buffer-local-value 'default-directory child) front))
          (should (equal (buffer-local-value 'default-directory parent) front))
          (unless approve
            (should (eq (gptel-fsm-state worker) 'ABRT))
            (gptel--accept-tool-calls calls)
            (should-not (file-exists-p path)))))))))

(ert-deftest gptel-agent-access-clone-requires-its-own-outside-approval ()
  (gptel-agent-access-test--with-project
   (setq fsm (gptel-agent-instructions-test--request parent))
   (let ((args '(:file_path "../backend/data.txt")) clone)
     (unwind-protect
         (progn
           (gptel-agent-allow-outside-access
            (gptel-agent-access-test--ask fsm "Read" args))
           (with-current-buffer parent
             (should-not (gptel-agent-access--outside-p "Read" args))
             (setq clone (clone-buffer " *access-independent-clone*")))
           (with-current-buffer clone
             (should (gptel-agent-access--outside-p "Read" args))
             (should-not gptel-agent-access--grant))
           (with-current-buffer parent
             (should (gptel-agent-access--granted-p))
             (should-not (gptel-agent-access--outside-p "Read" args))))
       (when (buffer-live-p clone) (kill-buffer clone))))))

(provide 'gptel-agent-access-test)
;;; gptel-agent-access-test.el ends here
