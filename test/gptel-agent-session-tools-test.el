;;; gptel-agent-session-tools-test.el --- Durable tool identities -*- lexical-binding: t; -*-

(require 'gptel-agent-session-manager-test)

(ert-deftest gptel-agent-session-tools-restore-folds-and-tab ()
  (gptel-agent-session-test--with-store
    (dolist (mode '(text-mode org-mode))
      (with-temp-buffer
        (funcall mode)
        (setq-local gptel-backend (gptel-make-openai "fold" :key "unused" :models '(test))
                    gptel-model 'test gptel-include-tool-results t)
        (gptel-mode 1)
        (insert "Read the examples")
        (let* ((tool (gptel-get-tool "Read"))
               (example "Example\n```js\nx\n```\nEnd of example")
               (info (list :position (point-marker) :buffer (current-buffer)
                           :callback #'gptel--insert-response :tools (list tool)
                           :tool-use '((:name "Read" :id "call1")))))
          (dolist (result (list "Ordinary result" example
                                "Unlabelled\n```\nx\n```\nEnd of unlabelled example"
                                "Incomplete example\n```js\nx"))
            (gptel--display-tool-results (list (list tool '(:file_path "a.md") result)) info))
          (goto-char (point-max))
          ;; An archive created by newer gptel can also be opened on 0.9.9.6,
          ;; whose own renderer only writes three backticks.
          (when (eq mode 'text-mode)
            (dolist (fence '("`````" "```````"))
              (insert (propertize (concat fence " tool (Read)") 'gptel 'ignore)
                      (propertize (concat "\n(:name \"Read\")\n\n" example) 'gptel '(tool . "saved"))
                      (propertize (concat "\n" fence "\n") 'gptel 'ignore))))
          (insert "Next prompt\n```\nVisible")
          (let ((record (gptel-agent-session-buffer-record (current-buffer))))
            (with-current-buffer (gptel-agent-session-buffer-from-record record)
              (should (eq major-mode mode))
              (should (equal (buffer-string) (plist-get record :text)))
              (should (equal (gptel--get-buffer-bounds) (plist-get record :bounds)))
              (should-not (invisible-p (1- (point-max))))
              (let ((bounds (alist-get 'tool (plist-get record :bounds))))
                (should (= (length bounds) (if (eq mode 'text-mode) 6 4)))
                (dolist (bound bounds)
                  (let ((body (1+ (car bound))))
                    (should (invisible-p body))
                    (should (invisible-p (1- (cadr bound))))
                    (when (eq mode 'text-mode)
                      (goto-char (car bound))
                      (beginning-of-line)
                      (should-not (invisible-p (point)))
                      (call-interactively (key-binding (kbd "TAB")))
                      (should-not (invisible-p body))
                      (should-not (invisible-p (1- (cadr bound))))
                      (goto-char (cadr bound))
                      (forward-line 1)
                      (call-interactively (key-binding (kbd "<tab>")))
                      (should (invisible-p body))
                      (should (invisible-p (1- (cadr bound)))))))
                (goto-char (point-max))
                (search-backward "Next prompt")
                (should-not (invisible-p (point)))))))))))

(ert-deftest gptel-agent-session-tools-standalone-keeps-selected-category ()
  (gptel-agent-session-test--with-store
    (let* ((gptel--known-tools (copy-tree gptel--known-tools))
           (intended (gptel-make-tool :name "session_same_name" :category "session-intended"
                                     :description "Selected tool" :args nil :confirm t
                                     :function (lambda () "intended")))
           (_other (gptel-make-tool :name "session_same_name" :category "session-other"
                                   :description "Other tool" :args nil
                                   :function (lambda () "other")))
           (source (gptel-agent-session-test--buffer " *tool-source*" "Prompt"))
           (file (expand-file-name "tools.eld" gptel-agent-session-directory)))
      (with-current-buffer source (setq-local gptel-tools (list intended)))
      (gptel-agent-session-export-buffer source file)
      (let* ((restored (gptel-agent-session-import-buffer file))
             (tool (car (buffer-local-value 'gptel-tools restored))))
        (should (eq tool intended))
        (should (gptel-tool-confirm tool))
        (should (equal (funcall (gptel-tool-function tool)) "intended"))))))

(ert-deftest gptel-agent-session-tools-default-category-and-legacy-records ()
  (gptel-agent-session-test--with-store
    (let* ((gptel--known-tools (copy-tree gptel--known-tools))
           (tool (gptel-make-tool :name "session_uncategorized" :description "Default category"
                                 :args nil :function #'ignore))
           (source (gptel-agent-session-test--buffer " *default-tool-source*" "Prompt")))
      (with-current-buffer source (setq-local gptel-tools (list tool)))
      (let ((record (gptel-agent-session-buffer-record source)))
        (should (equal (plist-get record :tools) '(("misc" "session_uncategorized"))))
        (should (eq tool (car (buffer-local-value
                              'gptel-tools (gptel-agent-session-buffer-from-record record)))))
        ;; Existing archives carry bare tool names rather than qualified paths.
        (setf (plist-get record :tools) '("session_uncategorized"))
        (should (eq tool (car (buffer-local-value
                              'gptel-tools (gptel-agent-session-buffer-from-record record)))))))))

(ert-deftest gptel-agent-session-tools-missing-category-never-substitutes ()
  (gptel-agent-session-test--with-store
    (let* ((gptel--known-tools (copy-tree gptel--known-tools))
           (intended (gptel-make-tool :name "session_same_name" :category "session-intended"
                                     :description "Selected tool" :args nil :function #'ignore))
           (_other (gptel-make-tool :name "session_same_name" :category "session-other"
                                   :description "Other tool" :args nil :function #'ignore))
           (source (gptel-agent-session-test--buffer " *missing-tool-source*" "Prompt"))
           warnings)
      (with-current-buffer source (setq-local gptel-tools (list intended)))
      (let ((record (gptel-agent-session-buffer-record source)))
        (setq gptel--known-tools (assoc-delete-all "session-intended" gptel--known-tools))
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (_type text &rest _) (push text warnings))))
          (let ((restored (gptel-agent-session-buffer-from-record record)))
            (should-not (buffer-local-value 'gptel-tools restored))))
        (should (= 1 (length warnings)))
        (should (string-match-p "Missing saved tool.*session-intended.*session_same_name"
                                (car warnings)))))))

(ert-deftest gptel-agent-session-tools-invalid-references-are-rejected ()
  (gptel-agent-session-test--with-store
    (let* ((source (gptel-agent-session-test--buffer " *invalid-tool-source*" "Prompt"))
           (record (gptel-agent-session-buffer-record source)))
      (dolist (reference '(nil ("gptel-agent") ("gptel-agent" "Read" "extra")
                          ("gptel-agent" . "Read") ("gptel-agent" Read)
                          ["gptel-agent" "Read"]))
        (should-error (gptel-agent-session-buffer-from-record
                       (plist-put (copy-sequence record) :tools (list reference))))))))

(ert-deftest gptel-agent-session-tools-family-restores-each-category ()
  (gptel-agent-session-test--with-store
    (let* ((gptel--known-tools (copy-tree gptel--known-tools))
           (first (gptel-make-tool :name "session_same_name" :category "session-first"
                                  :description "First tool" :args nil :function #'ignore))
           (second (gptel-make-tool :name "session_same_name" :category "session-second"
                                   :description "Second tool" :args nil :function #'ignore))
           (parent (gptel-agent-session-test--buffer " *tool-parent*" "Parent"))
           (child (gptel-agent-session-manager-test--child parent " *tool-child*")) id)
      (with-current-buffer parent (setq-local gptel-tools (list first)))
      (with-current-buffer child (setq-local gptel-tools (list second)))
      (gptel-agent-session-mode 1)
      (gptel-agent-session-save)
      (setq id (gptel-agent-session-manager-test--id parent))
      (gptel-agent-session-test--forget child parent)
      (setq parent (gptel-agent-session-restore id)
            child (gptel-agent-discussion--chat-buffer
                   (car (buffer-local-value 'gptel-agent-discussion--children parent))))
      (should (eq first (car (buffer-local-value 'gptel-tools parent))))
      (should (eq second (car (buffer-local-value 'gptel-tools child)))))))

(ert-deftest gptel-agent-session-tools-restored-send-discovers-workers-in-workspace ()
  (gptel-agent-session-test--with-store
    (let* ((gptel-agent-dirs '("agents/"))
           (gptel-agent-skill-dirs nil)
           (gptel-agent-use-project-instructions nil)
           (gptel--known-presets (copy-tree gptel--known-presets))
           gptel-agent--registered-agents gptel-agent--additional-subagents
           gptel-agent--agents gptel-agent--agent-files gptel-agent--file-cache
           (alpha (expand-file-name "alpha/" gptel-agent-session-directory))
           (bravo (expand-file-name "bravo/" gptel-agent-session-directory))
           (empty (expand-file-name "empty/" gptel-agent-session-directory))
           (file (expand-file-name "chat.eld" gptel-agent-session-directory))
           (source (gptel-agent-session-test--buffer " *workspace-source*" "Review the task."))
           record request)
      (make-directory empty)
      (dolist (project (list alpha bravo))
        (let ((name (file-name-nondirectory (directory-file-name project))))
          (make-directory (expand-file-name "agents/" project) t)
          (with-temp-file (expand-file-name "agents/worker.md" project)
            (insert "---\nname: " name "-worker\ndescription: " name "\n---\n" name))))
      (with-current-buffer source
        (setq default-directory alpha)
        (gptel-agent-update)
        (setq-local gptel-tools (list (gptel-get-tool "Agent"))
                    gptel-use-tools t gptel-use-curl t gptel-stream nil
                    gptel-system-prompt "Saved custom prompt")
        (setq record (gptel-agent-session-buffer-record source))
        (gptel-agent-session-export-buffer source file))
      (with-temp-buffer
        (setq default-directory bravo)
        (gptel-agent-update))
      (dolist (kind '(standalone external empty))
        (let ((chat (if (eq kind 'standalone)
                        (gptel-agent-session-import-buffer file)
                      (gptel-agent-session-buffer-from-record record t))))
          (with-current-buffer chat
            (should (eq gptel-agent-session-managed-externally (not (eq kind 'standalone))))
            (should (equal gptel-system-prompt "Saved custom prompt"))
            (should (equal default-directory alpha))
            ;; A host can set the node workspace after importing its record.
            (when (eq kind 'empty) (setq default-directory empty))
            (setq request nil)
            (cl-letf (((symbol-function 'gptel-curl-get-response)
                       (lambda (fsm) (setq request fsm)))
                      ((symbol-function 'gptel--url-get-response)
                       (lambda (&rest _) (ert-fail "Unexpected URL transport"))))
              (gptel-send))
            (should request)
            (let* ((tools (plist-get (gptel-fsm-info request) :tools))
                   (agent (cl-find "Agent" tools :key #'gptel-tool-name :test #'equal)))
              (if (eq kind 'empty)
                  (should-not agent)
                (should (equal (plist-get (car (gptel-tool-args agent)) :enum)
                               ["alpha-worker"]))))
            ;; First use in a restored chat must leave other callers' registry alone.
            (should (equal (mapcar #'car gptel-agent--agents) '("bravo-worker")))))))))

(provide 'gptel-agent-session-tools-test)
;;; gptel-agent-session-tools-test.el ends here
