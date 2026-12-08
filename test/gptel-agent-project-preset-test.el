;;; gptel-agent-project-preset-test.el --- Project-specific presets -*- lexical-binding: t; -*-

(require 'gptel-agent-startup-header-test)
(require 'gptel-agent-discussion-test)
(require 'gptel-agent-followup-test)
(require 'gptel-transient)
(require 'gptel-openai)

(defun gptel-agent-project-preset-test--project (root name tokens)
  "Create project NAME under ROOT with a distinct prompt and token limit."
  (let* ((project (file-name-as-directory (expand-file-name name root)))
         (dir (expand-file-name "agents" project)))
    (make-directory dir t)
    (dolist (preset '("gptel-agent" "gptel-plan"))
      (with-temp-file (expand-file-name (concat preset ".md") dir)
        (insert (format "---\nuser-invocable: true\nmax-tokens: %d\n---\n%s %s" tokens name preset))))
    (with-temp-file (expand-file-name (concat name "-worker.md") dir)
      (insert "---\ndescription: Project worker\n---\nWork on this project."))
    project))

(defun gptel-agent-project-preset-test--refresh (directory)
  (with-temp-buffer
    (setq default-directory directory)
    (gptel-agent-update)))

(defun gptel-agent-project-preset-test--agent-enum (fsm)
  "Return the worker names advertised in FSM's outgoing Agent tool schema."
  (let* ((data (plist-get (gptel-fsm-info fsm) :data))
         (tools (json-parse-string (gptel--json-encode (plist-get data :tools))
                                   :object-type 'plist))
         (agent (seq-find (lambda (tool) (equal (map-nested-elt tool '(:function :name)) "Agent"))
                          tools)))
    (map-nested-elt agent '(:function :parameters :properties :subagent_type :enum))))

(defmacro gptel-agent-project-preset-test--with-projects (&rest body)
  "Run BODY with Alpha and Bravo projects and collect outgoing request settings."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "gptel-agent-presets-" t))
          (alpha (gptel-agent-project-preset-test--project root "Alpha" 111))
          (bravo (gptel-agent-project-preset-test--project root "Bravo" 222))
          (gptel-agent-dirs '("agents")) (gptel-agent-skill-dirs nil)
          (gptel-agent--agents nil) (gptel-agent--agent-files nil)
          (gptel-agent--registered-agents nil) (gptel-agent--file-cache nil)
          (gptel-agent--withdrawn-project-presets nil)
          (gptel--known-presets nil) (gptel--known-backends nil)
          (gptel-backend (gptel-make-openai "presets-test" :host "presets.invalid"
                                            :key "unused" :models '(test)))
          (gptel-model 'test) (gptel-default-mode 'text-mode)
          (gptel-use-curl t) (gptel-stream nil) (gptel--set-buffer-locally t)
          (gptel-agent-session-mode nil) requests)
     (unwind-protect
         (cl-letf (((symbol-function 'gptel-curl-get-response)
                    (lambda (fsm)
                      (let* ((data (plist-get (gptel-fsm-info fsm) :data))
                             (system (aref (plist-get data :messages) 0)))
                        (push (list (plist-get system :content)
                                    (plist-get data :max_tokens)) requests)))))
           (gptel-agent-project-preset-test--refresh alpha)
           (gptel-agent-project-preset-test--refresh bravo)
           ,@body)
       (delete-directory root t))))

(ert-deftest gptel-agent-startup-without-arguments-resolves-directory ()
  (gptel-agent-project-preset-test--with-projects
    (let* ((subdir (file-name-as-directory (expand-file-name "src" alpha)))
           (gptel-agent-dirs (list (expand-file-name "agents" alpha)))
           (gptel-display-buffer-action '(display-buffer-same-window)))
      (make-directory subdir)
      (dolist (project (list (cons 'transient alpha) nil))
        (save-window-excursion
          (let ((default-directory subdir)
                (project-find-functions (list (lambda (_dir) project)))
                chat)
            (unwind-protect
                (progn
                  (gptel-agent)
                  (setq chat (window-buffer))
                  (with-current-buffer chat
                    (should (equal default-directory (or (cdr project) subdir)))
                    (should (eq gptel--preset 'gptel-agent))
                    (should (equal gptel-system-prompt "Alpha gptel-agent"))))
              (when (buffer-live-p chat) (kill-buffer chat)))))))))

(ert-deftest gptel-agent-startup-skips-unreadable-project-skill-directory ()
  (gptel-agent-project-preset-test--with-projects
    (let* ((gptel-agent-skill-dirs '(".agents/skills"))
           (skills-dir (expand-file-name ".agents/skills" alpha))
           (blocked (expand-file-name "blocked" skills-dir))
           (list-files (symbol-function 'directory-files))
           (gptel-display-buffer-action '(display-buffer-same-window)))
      (dolist (name '("blocked" "healthy"))
        (let ((dir (expand-file-name name skills-dir)))
          (make-directory dir t)
          (with-temp-file (expand-file-name "SKILL.md" dir)
            (insert "---\nname: " name "\ndescription: Project skill\n---\nReady"))))
      (save-window-excursion
        (cl-letf (((symbol-function 'directory-files)
                   (lambda (dir &rest args)
                     (if (equal dir blocked)
                         (signal 'file-error (list "Opening directory" "Permission denied" dir))
                       (apply list-files dir args)))))
          (gptel-agent alpha)
          (with-current-buffer (window-buffer)
            (unwind-protect
                (progn
                  (should gptel-mode)
                  (should (equal gptel-agent--current-agent "gptel-agent"))
                  (should (assoc "managed-discussions" gptel-agent--skills))
                  (should (assoc "healthy" gptel-agent--skills))
                  (should-not (assoc "blocked" gptel-agent--skills)))
              (kill-buffer (current-buffer)))))))))

(ert-deftest gptel-agent-startup-default-can-be-a-file-defined-main ()
  (gptel-agent-project-preset-test--with-projects
    (let ((gptel-display-buffer-action '(display-buffer-same-window)))
      (with-temp-file (expand-file-name "agents/gptel-agent.md" alpha)
        (insert "---\ndescription: A worker\n---\nWorker"))
      (gptel-make-preset 'gptel-agent :system "Explicit native preset")
      (delete-file (expand-file-name "agents/gptel-plan.md" alpha))
      (with-temp-file (expand-file-name "agents/reviewer.md" alpha)
        (insert "---\nuser-invocable: true\n---\nReview"))
      (dolist (case '((nil "reviewer" "Review")
                      (gptel-agent "gptel-agent" "Explicit native preset")))
        (save-window-excursion
          (should (equal (gptel-agent alpha (car case)) (nth 1 case)))
          (with-current-buffer (window-buffer)
            (unwind-protect
                (should (equal gptel-system-prompt (nth 2 case)))
              (kill-buffer (current-buffer)))))))))

(ert-deftest gptel-agent-project-preset-omitted-role-makes-any-name-a-worker ()
  (gptel-agent-project-preset-test--with-projects
    (with-temp-buffer
      (setq default-directory alpha)
      (let ((names '("ask" "gptel-agent" "gptel-plan")))
        (with-temp-file (expand-file-name "agents/reviewer.md" alpha)
          (insert "---\nuser-invocable: true\ntools: [Agent]\n"
                  "agents: [ask, gptel-agent, gptel-plan]\n---\nReview."))
        ;; Demote two previously published main presets and discover a third
        ;; historical name as an ordinary worker from its first appearance.
        (dolist (name names)
          (with-temp-file (expand-file-name (concat "agents/" name ".md") alpha)
            (insert "---\ndescription: Worker\n---\nWork.")))
        (gptel-agent-update)
        (dolist (name names)
          (should-not (gptel-get-preset (intern name))))
        (gptel-preset 'reviewer)
        (let ((fsm (gptel-request "Delegate" :transforms gptel-prompt-transform-functions)))
          (should (equal (sort (append (gptel-agent-project-preset-test--agent-enum fsm) nil)
                               #'string<)
                         names)))))))

(ert-deftest gptel-agent-startup-failed-preset-keeps-original-window ()
  (gptel-agent-project-preset-test--with-projects
    (let ((gptel-display-buffer-action '(display-buffer-same-window))
          (original (window-buffer))
          (buffers-before (buffer-list)))
      (save-window-excursion
        (should-error (gptel-agent alpha 'unknown-preset) :type 'user-error)
        (should (eq (window-buffer) original))
        (should-not
         (cl-find-if (lambda (buf) (and (not (memq buf buffers-before))
                                        (string-prefix-p "*gptel-agent:" (buffer-name buf))))
                     (buffer-list)))))))

(ert-deftest gptel-agent-project-preset-header-selects-current-project ()
  (gptel-agent-project-preset-test--with-projects
    (let ((gptel-display-buffer-action '(display-buffer-same-window))
          (gptel-use-header-line t)
          chat)
      (save-window-excursion
        (unwind-protect
            (progn
              (gptel-agent alpha)
              (setq chat (window-buffer))
              (should (equal (buffer-name chat)
                             (format "*gptel-agent:%s[main] Alpha*"
                                     (gptel-agent-discussion-test--family-tag chat))))
              (gptel-agent-project-preset-test--refresh bravo)
              (with-current-buffer chat
                (gptel-agent-startup-header-test--click-selector header-line-format)
                (gptel-request "Plan this change")
                (should (equal (pop requests) '("Alpha gptel-plan" 111)))))
          (when (buffer-live-p chat) (kill-buffer chat)))))))

(ert-deftest gptel-agent-project-preset-menu-and-inline-select-current-project ()
  (gptel-agent-project-preset-test--with-projects
    (with-temp-buffer
      (setq default-directory alpha)
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "gptel-plan")))
        (call-interactively #'gptel-preset))
      (gptel-request "Plan this change")
      (should (equal (pop requests) '("Alpha gptel-plan" 111)))
      ;; A programmatic send can originate outside the chat.  Both its
      ;; directory and its local discovery configuration belong to the chat.
      (rename-file (expand-file-name "agents" alpha) (expand-file-name "local-agents" alpha))
      (setq-local gptel-agent-dirs '("local-agents"))
      (let ((chat (current-buffer)))
        (with-temp-buffer
          (setq default-directory bravo)
          (gptel-agent-update)
          (gptel-request "@gptel-agent Write the change" :buffer chat
            :transforms '(gptel--transform-apply-preset))))
      (should (equal (pop requests) '("Alpha gptel-agent" 111)))
      (should (equal gptel-system-prompt "Alpha gptel-plan")))
    ;; An ordinary chat has no prior agent snapshot.  Its first inline Plan
    ;; request must retain the workers selected in the temporary prompt.
    (with-temp-buffer
      (setq-local default-directory alpha gptel-agent-dirs '("local-agents")
                  gptel-use-tools t gptel-tools (list (gptel-get-tool "Agent")))
      (let ((fsm (gptel-request "@gptel-plan Delegate the investigation"
                   :transforms '(gptel--transform-apply-preset gptel-agent--localize-agent-tool))))
        (should (equal (gptel-agent-project-preset-test--agent-enum fsm) ["Alpha-worker"]))))))

(ert-deftest gptel-agent-project-preset-custom-main-delegates-to-declared-worker ()
  (gptel-agent-project-preset-test--with-projects
    (with-temp-buffer
      (setq default-directory alpha)
      (with-temp-file (expand-file-name "agents/reviewer.agent.md" alpha)
        (insert "---\ndescription: Reviewer\nuser-invocable: true\n"
                "tools: [Agent]\nuse-tools: true\nagents: [code-auditor]\n---\nReview code."))
      (with-temp-file (expand-file-name "agents/code-auditor.org" alpha)
        (insert ":PROPERTIES:\n:description: Audit code\n:user-invocable: false\n:END:\nAudit code."))
      (gptel-agent-update)
      (should-not (gptel-get-preset 'code-auditor))
      (gptel-preset 'reviewer)
      (should (equal gptel-agent--current-agent "reviewer"))
      (let ((fsm (gptel-request "Review the changes." :transforms gptel-prompt-transform-functions)))
        (should (string-match-p (regexp-quote "Review code.") (car (pop requests))))
        (should (equal (gptel-agent-project-preset-test--agent-enum fsm) ["code-auditor"]))))))

(ert-deftest gptel-agent-project-preset-completion-shows-local-description ()
  (gptel-agent-project-preset-test--with-projects
    (let ((projects (list (cons alpha "Review Alpha") (cons bravo "Review Bravo"))))
      (pcase-dolist (`(,project . ,description) projects)
        (with-temp-file (expand-file-name "agents/reviewer.md" project)
          (insert "---\nuser-invocable: true\ndescription: " description "\n---\nReview."))
        (gptel-agent-project-preset-test--refresh project))
      (pcase-dolist (`(,project . ,description) projects)
        (with-temp-buffer
          (setq default-directory project)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _)
                       (let ((annotate (plist-get completion-extra-properties :annotation-function)))
                         (should (equal (string-trim (funcall annotate "reviewer")) description)))
                       "reviewer")))
            (call-interactively #'gptel-preset))
          (insert "@rev")
          (let ((annotate (plist-get (nthcdr 3 (gptel-preset-capf)) :annotation-function)))
            (with-temp-buffer
              (setq default-directory root)
              (should (equal (funcall annotate "reviewer") description)))))))))

(ert-deftest gptel-agent-project-preset-selects-only-available-names ()
  (let ((builtin (copy-tree (assq 'gptel-default gptel--known-presets))))
    (gptel-agent-project-preset-test--with-projects
      (push builtin gptel--known-presets)
      (gptel-make-preset 'personal :system "Personal prompt")
      (gptel-make-preset 'derived :parents '(personal alpha-only))
      (with-temp-file (expand-file-name "agents/alpha-only.md" alpha)
        (insert "---\nuser-invocable: true\n---\nAlpha only"))
      (gptel-agent-project-preset-test--refresh alpha)
      (dolist (project (list alpha bravo))
        (with-temp-buffer
          (setq default-directory project)
          (cl-flet ((check-choices (choices)
                      (dolist (name '(gptel-default personal derived gptel-agent gptel-plan))
                        (should (assq name choices)))
                      (if (equal project alpha)
                          (should (assq 'alpha-only choices))
                        (should-not (assq 'alpha-only choices)))))
            (insert "@")
            (check-choices (nth 2 (gptel-preset-capf)))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _)
                         (check-choices choices)
                         "gptel-plan")))
              (call-interactively #'gptel-preset)))
          (should (equal gptel-system-prompt
                         (if (equal project alpha) "Alpha gptel-plan" "Bravo gptel-plan")))
          (when (equal project bravo)
            ;; A stale choice can still arrive from Lisp or a completion frontend.
            (let ((header (gptel-agent--header-selector))
                  (global-preset (default-value 'gptel--preset))
                  (global-prompt (default-value 'gptel-system-prompt))
                  (request-hooks gptel-post-request-hook))
              (dolist (gptel--set-buffer-locally '(t nil 1))
                (dolist (name '(alpha-only derived))
                  (should-error (gptel-preset name) :type 'user-error)
                  (should (eq gptel--preset 'gptel-plan))
                  (should (equal (gptel-agent--header-selector) header))
                  (should (equal gptel-agent--current-agent "gptel-plan"))
                  (should (equal gptel-system-prompt "Bravo gptel-plan"))
                  (should (eq (default-value 'gptel--preset) global-preset))
                  (should (equal (default-value 'gptel-system-prompt) global-prompt))
                  (should (equal gptel-post-request-hook request-hooks)))))))))))

(ert-deftest gptel-agent-project-preset-preserves-native-application ()
  (let* ((gptel--known-presets nil)
         (gptel-agent--withdrawn-project-presets nil)
         (gptel-agent-dirs nil) (gptel-agent--registered-agents nil)
         (setter (lambda (symbol value) (set (make-local-variable symbol) value)))
         calls
         (observe (lambda (&rest args) (push args calls))))
    (gptel-make-preset 'prepare
      :post (lambda ()
              (gptel-make-preset 'late-parent
                :pre (lambda () (should (eq gptel--preset 'ordinary)))
                :system "From hook")))
    (gptel-make-preset 'ordinary
      :parents '(prepare late-parent)
      :post (lambda () (list gptel--preset gptel-system-prompt)))
    ;; Observe the arguments reaching native gptel, inside the package advice.
    (advice-add 'gptel--apply-preset :before observe '((depth . 90)))
    (unwind-protect
        (dolist (args (list '(ordinary) (list 'ordinary setter)))
          (with-temp-buffer
            (setq-local gptel--preset nil gptel-system-prompt "Initial")
            ;; The first parent's hook replaces an unavailable project marker
            ;; before gptel looks up the second parent.
            (gptel-agent--make-project-preset 'late-parent)
            (setq calls nil)
            (should (equal (apply #'gptel--apply-preset args) '(ordinary "From hook")))
            (should (equal (car (last calls)) args))))
      (advice-remove 'gptel--apply-preset observe))))

(ert-deftest gptel-agent-project-preset-custom-main-refresh-preserves-native-presets ()
  (gptel-agent-project-preset-test--with-projects
    (with-temp-buffer
      (setq default-directory alpha)
      (let ((file (expand-file-name "agents/reviewer.md" alpha)))
        (with-temp-file file
          (insert "---\ndescription: Reviewer\nuser-invocable: true\n---\nFirst review."))
        (gptel-agent-update)
        (should (equal (plist-get (gptel-get-preset 'reviewer) :system) "First review."))
        (should (equal (plist-get (alist-get 'reviewer gptel--known-presets) :description)
                       "Reviewer"))
        (with-temp-file file
          (insert "---\ndescription: Updated reviewer\nuser-invocable: true\n---\nFirst review."))
        (gptel-agent-update)
        (should (equal (plist-get (alist-get 'reviewer gptel--known-presets) :description)
                       "Updated reviewer"))
        (with-temp-file file
          (insert "---\nuser-invocable: true\n---\nFirst review."))
        (gptel-agent-update)
        (should (equal (plist-get (alist-get 'reviewer gptel--known-presets) :description)
                       "Use the reviewer definition from this directory."))
        ;; Demotion removes the preset and makes this name available for delegation.
        (with-temp-file file
          (insert "---\ndescription: Reviewer\nuser-invocable: false\n---\nDelegated review."))
        (gptel-agent-update)
        (should-not (gptel-get-preset 'reviewer))
        (should (assoc "reviewer" (gptel-agent--snapshot-agent-definitions)))
        (with-temp-file file
          (insert "---\ndescription: Reviewer\nuser-invocable: true\n---\nAnother review."))
        (gptel-agent-update)
        (should (equal (plist-get (gptel-get-preset 'reviewer) :system) "Another review."))
        (delete-file file)
        (gptel-agent-update)
        (should-not (gptel-get-preset 'reviewer))
        (gptel-preset 'gptel-plan)
        (should-error (gptel-preset 'reviewer) :type 'user-error)
        (should (eq gptel--preset 'gptel-plan))
        (should (equal gptel-system-prompt "Alpha gptel-plan"))
        ;; A user's native gptel preset wins over a same-named file on refresh.
        (gptel-make-preset 'reviewer :system "My own preset" :description "Personal reviewer")
        (with-temp-file file
          (insert "---\ndescription: Reviewer\nuser-invocable: true\n---\nFile review."))
        (gptel-agent-update)
        (should (equal (gptel-get-preset 'reviewer)
                       '(:system "My own preset" :description "Personal reviewer")))
        (gptel-preset 'reviewer)
        (should (equal gptel-system-prompt "My own preset"))))))

(ert-deftest gptel-agent-project-preset-reload-upgrades-active-chats-before-refresh ()
  (gptel-agent-project-preset-test--with-projects
    (with-temp-buffer
      (setq default-directory alpha)
      (let ((gptel--known-presets nil))
        ;; This is the pair of private keys emitted by the old installer.
        (gptel-make-preset 'gptel-plan
          :system "Bravo gptel-plan" :agent--current-agent "gptel-plan"
          :agent--registry-snapshot '(:eval (gptel-agent--refresh-registry)))
        (with-temp-file (expand-file-name "agents/gptel-agent.md" alpha)
          (insert "---\ndescription: A worker\n---\nWorker"))
        (gptel-make-preset 'gptel-agent
          :system "Stale main" :agent--current-agent "gptel-agent"
          :agent--registry-snapshot '(:eval (gptel-agent--refresh-registry)))
        (gptel-make-preset 'ask :system "User instructions")
        (load "gptel-agent" nil t)
        (should-not (gptel-get-preset 'gptel-agent))
        (should-error (gptel-preset 'gptel-agent) :type 'user-error)
        (should (equal (gptel-get-preset 'ask) '(:system "User instructions")))
        (gptel-preset 'gptel-plan)
        (gptel-request "Use the current project")
        (should (equal (pop requests) '("Alpha gptel-plan" 111)))))))

(ert-deftest gptel-agent-project-preset-honors-explicit-overrides ()
  (gptel-agent-project-preset-test--with-projects
    (with-temp-buffer
      (setq default-directory alpha)
      ;; Refresh must also upgrade the package's entries after a live reload.
      (gptel-make-preset 'gptel-plan
        :system "Previous project" :agent--current-agent "gptel-plan"
        :agent--registry-snapshot '(:eval (gptel-agent--refresh-registry)))
      (gptel-agent-project-preset-test--refresh bravo)
      (gptel-make-preset 'custom-plan :parents 'gptel-plan :max-tokens 333)
      (gptel-preset 'custom-plan)
      (gptel-request "Use the derived preset")
      (should (equal (pop requests) '("Alpha gptel-plan" 333)))
      (setq-local gptel-max-tokens 555)
      (gptel-request "Use my request settings" :system "Turn override")
      (should (equal (pop requests) '("Turn override" 555)))
      (dolist (name '(unrelated gptel-plan))
        (gptel-make-preset name :system "User preset" :max-tokens 444)
        (gptel-agent-project-preset-test--refresh bravo)
        (gptel-preset name)
        (gptel-request "Use my preset")
        (should (equal (pop requests) '("User preset" 444)))))))

(ert-deftest gptel-agent-project-preset-rejects-missing-definition ()
  (gptel-agent-project-preset-test--with-projects
    (with-temp-buffer
      (setq default-directory (file-name-as-directory root))
      (should-error (gptel-preset 'gptel-plan) :type 'user-error))))

(ert-deftest gptel-agent-project-preset-same-name-can-have-different-roles ()
  (gptel-agent-project-preset-test--with-projects
    (dolist (project (list alpha bravo))
      (with-temp-file (expand-file-name "agents/reviewer.md" project)
        (insert "---\nuser-invocable: true\n---\nReview this project."))
      (gptel-agent-project-preset-test--refresh project))
    (with-temp-buffer
      (setq default-directory bravo)
      (with-temp-file (expand-file-name "agents/reviewer.md" bravo)
        (insert "---\nuser-invocable: false\n---\nReview for the parent."))
      (gptel-agent-update)
      (should-not (gptel-get-preset 'reviewer))
      (should (assoc "reviewer" (gptel-agent--snapshot-agent-definitions))))
    (with-temp-buffer
      (setq default-directory alpha)
      (gptel-preset 'reviewer)
      (should (equal gptel-system-prompt "Review this project."))
      (delete-file (expand-file-name "agents/reviewer.md" alpha))
      (gptel-agent-update)
      (should-not (assq 'reviewer gptel--known-presets)))))

(defvar gptel-runner--agents)
(defvar gptel-runner--runs)

(ert-deftest gptel-agent-project-preset-runner-selects-node-workspace ()
  (skip-unless (require 'gptel-runner nil t))
  (gptel-agent-project-preset-test--with-projects
    (let* ((gptel-runner--agents (make-hash-table :test #'eq))
           (gptel-runner--runs (make-hash-table :test #'equal))
           (default-directory bravo)
           run chat)
      (unwind-protect
          (progn
            (gptel-runner-register-agent 'planner :preset 'gptel-plan)
            (setq run (gptel-runner-start
                       (gptel-runner-agent-step :id 'plan :agent 'planner :prompt "Plan this change")
                       :workspace alpha :completion 'response :persist nil)
                  chat (gptel-runner-call-buffer (car (gptel-runner-run-calls run))))
            (should (equal (pop requests) '("Alpha gptel-plan" 111))))
        (when run (gptel-runner-abort-run run))
        (when (buffer-live-p chat) (kill-buffer chat))))))

(ert-deftest gptel-agent-project-preset-children-resolve-in-selected-workspace ()
  (gptel-agent-project-preset-test--with-projects
    (gptel-agent-project-preset-test--refresh alpha)
    (gptel-agent-discussion-test--with-chat
      (with-current-buffer parent
        (setq default-directory alpha)
        (gptel-agent-workers-test--tool
         fsm "Discussion" (list :title "Review" :prompt "Review"
                                :preset "gptel-plan" :directory bravo))
        (setq chat (car gptel-agent-discussion--children))
        (with-current-buffer (gptel-agent-discussion--chat-buffer chat)
          (should (equal gptel-system-prompt "Bravo gptel-plan"))
          (should (= gptel-max-tokens 222))
          (should (assoc "Bravo-worker" gptel-agent--registry-snapshot))
          (should-not (assoc "Alpha-worker" gptel-agent--registry-snapshot)))))
    (gptel-agent-followup-test--with-chat
      (with-current-buffer parent
        (setq default-directory alpha)
        (setq-local gptel-agent-preset 'gptel-plan)
        (gptel-agent--task deliver "researcher" "Review" "Review"
                           parent-fsm snapshot nil nil nil nil bravo)
        (should (gptel-fsm-p (car requests)))
        (with-current-buffer (plist-get (gptel-fsm-info (car requests)) :buffer)
          (should (= gptel-max-tokens 222))
          (should (equal gptel-agent--current-agent "researcher"))
          (should (equal gptel-agent--agent-snapshot snapshot)))
        (gptel-agent-followup-test--finish (car requests) "Done")))))

(provide 'gptel-agent-project-preset-test)
;;; gptel-agent-project-preset-test.el ends here
