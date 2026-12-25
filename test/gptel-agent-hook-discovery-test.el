;;; gptel-agent-hook-discovery-test.el --- Agent hook discovery -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-agent)
(require 'gptel-transient)

(defvar gptel-agent-hook-discovery-test--events nil)

(ert-deftest gptel-agent-discovery-only-registers-definition-files ()
  (let* ((root (make-temp-file "gptel-agent-types-" t))
         (gptel-agent-dirs (list root))
         gptel-agent--agents gptel-agent--agent-files gptel-agent--file-cache
         gptel-agent--registered-agents gptel-agent--additional-subagents)
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "worker.agent.md" root)
            (insert "---\ndescription: Worker\n---\nWork."))
          (with-temp-file (expand-file-name "reviewer.org" root)
            (insert ":PROPERTIES:\n:description: Reviewer\n:END:\nReview."))
          ;; An unrelated file with the same base name must not shadow a worker.
          (dolist (name '("worker.agent.md~" "reviewer.txt" "LICENSE" ".DS_Store"))
            (with-temp-file (expand-file-name name root) (insert "Some text")))
          (gptel-agent--update-agents)
          (should (equal (sort (mapcar #'car gptel-agent--agents) #'string<)
                         '("reviewer" "worker")))
          (should (= (length gptel-agent--agent-files) 2))
          (should-not (gptel-agent-read-file (expand-file-name "LICENSE" root))))
      (delete-directory root t))))

(ert-deftest gptel-agent-discovery-decodes-complete-header-lines ()
  (dolist (markdown '(t nil))
    (let* ((file (make-temp-file "gptel-agent-unicode-" nil (if markdown ".md" ".org")))
           (start (if markdown "---\ndescription: " ":PROPERTIES:\n:description: "))
           (end (if markdown "\nagents: []\n---" "\n:agents:\n:END:")))
      (unwind-protect
          (dolist (coding-system-for-write '(utf-8-unix utf-8-dos utf-8-with-signature-dos))
            (with-temp-file file (insert start "雪📋" end "\nThe prompt."))
            ;; Exercise partial openers, UTF-8 characters and line endings.
            (dolist (gptel-agent--metadata-read-chunk-size '(2 6 13 18 19 20 28 29 30))
              (let ((metadata (cdr (gptel-agent-read-file file nil t))))
                (should (equal (plist-get metadata :description) "雪📋"))
                (should (plist-member metadata :agents))
                (should-not (plist-get metadata :agents))
                (should-not (plist-member metadata :system)))))
        (delete-file file)))))

(ert-deftest gptel-agent-discovery-skips-long-single-line-prompts ()
  (let ((file (make-temp-file "gptel-agent-plain-" nil ".md" (make-string 12000 ?x))))
    (unwind-protect
        (dolist (format '(markdown org))
          (with-temp-buffer
            (should-not (gptel-agent--insert-definition file format t))
            (should (<= (buffer-size) gptel-agent--metadata-read-chunk-size))))
      (delete-file file))))

(ert-deftest gptel-agent-discovery-rejects-partial-closing-delimiters ()
  (dolist (markdown '(t nil))
    (let* ((file (make-temp-file "gptel-agent-partial-" nil (if markdown ".md" ".org")))
           (header (if markdown "---\ndescription: Test\n---"
                     ":PROPERTIES:\n:description: Test\n:END:"))
           (gptel-agent--metadata-read-chunk-size (length header)))
      (unwind-protect
          (progn
            (with-temp-file file (insert header "more\n"))
            (should-error (gptel-agent-read-file file nil t))
            (with-temp-file file (insert header))
            (should (equal (plist-get (cdr (gptel-agent-read-file file nil t))
                                      :description) "Test")))
        (delete-file file)))))

(ert-deftest gptel-agent-read-org-parents-as-symbols ()
  (let ((file (make-temp-file "gptel-agent-parents-" nil ".org")))
    (unwind-protect
        (dolist (case '(("(base)" (base))
                        ("base" (base))
                        ("\"base\"" (base))
                        ("(\"base\" \"extra\")" (base extra))
                        ("(base extra \"last\")" (base extra last))))
          (with-temp-file file
            (insert ":PROPERTIES:\n:PARENTS: " (car case) "\n:END:\nReview code."))
          (dolist (metadata-only '(t nil))
            (let ((definition (cdr (gptel-agent-read-file file nil metadata-only))))
              (should (equal (plist-get definition :parents) (cadr case))))))
      (delete-file file))))

(ert-deftest gptel-agent-user-invocable-file-metadata ()
  (let ((root (make-temp-file "gptel-agent-visibility-" t)))
    (unwind-protect
        (dolist (filename '("reviewer.agent.md" "reviewer.org"))
          (let ((file (expand-file-name filename root))
                (markdown (string-suffix-p ".md" filename)))
            (dolist (value '(nil "true" "false" "invalid"))
              (with-temp-file file
                (insert (if markdown "---\ndescription: Review\n"
                          ":PROPERTIES:\n:description: Review\n"))
                (when value
                  (insert (if markdown "user-invocable: " ":user-invocable: ") value "\n"))
                (insert (if markdown "---\n" ":END:\n") "Review code."))
              (dolist (metadata-only '(t nil))
                (if (equal value "invalid")
                    (should-error (gptel-agent-read-file file nil metadata-only))
                  (pcase-let ((`(,name . ,definition)
                               (gptel-agent-read-file file nil metadata-only)))
                    (should (equal name "reviewer"))
                    (should (eq (null (plist-member definition :user-invocable))
                                (null value)))
                    (should (eq (plist-get definition :user-invocable)
                                (equal value "true")))))))))
      (delete-directory root t))))

(defun gptel-agent-hook-discovery-test--hook (id)
  "Record evaluation of ID's expression and return a hook recording its call."
  (push (list id 'evaluated) gptel-agent-hook-discovery-test--events)
  (lambda () (push (list id gptel-system-prompt) gptel-agent-hook-discovery-test--events)))

(ert-deftest gptel-agent-hook-discovery-applies-only-selected-preset ()
  (let* ((root (make-temp-file "gptel-agent-hooks-" t))
         (md (expand-file-name "gptel-plan.md" root))
         (org (expand-file-name "ask.org" root))
         (gptel-agent-dirs (list root)) (gptel-agent-skill-dirs nil)
         gptel-agent--agents gptel-agent--agent-files gptel-agent--file-cache
         gptel-agent--registered-agents gptel-agent--additional-subagents
         gptel--known-presets gptel-agent-hook-discovery-test--events)
    (unwind-protect
        (with-temp-buffer
          (setq default-directory (file-name-as-directory root))
          (with-temp-file md
            (insert "---\nuser-invocable: true\npre: \"(gptel-agent-hook-discovery-test--hook 'plan)\"\n---\nPlan"))
          (with-temp-file org
            (insert ":PROPERTIES:\n:user-invocable: true\n:POST: (gptel-agent-hook-discovery-test--hook 'ask)"
                    "\n:END:\nAsk"))
          ;; Exercise cold reads, the metadata/full cache filled by refresh,
          ;; registration of project presets and subsequent display lookups.
          (dotimes (_ 2)
            (dolist (file (list md org))
              (should (gptel-agent-read-file file nil t))
              (should (plist-get (cdr (gptel-agent-read-file file)) :system)))
            (gptel-agent-update)
            (dolist (preset '(gptel-plan ask))
              (should (assq preset gptel--known-presets))
              (should (plist-get (gptel-get-preset preset) :system))
              (gptel--preset-mismatch-p preset))
            (should-not gptel-agent-hook-discovery-test--events))
          (setq-local gptel-system-prompt "Initial")
          (let ((setter (lambda (sym val) (set (make-local-variable sym) val))))
            (gptel-preset 'gptel-plan setter)
            (should (equal gptel-agent-hook-discovery-test--events
                           '((plan "Initial") (plan evaluated))))
            ;; An edited hook invalidates the cache without running at refresh.
            (with-temp-file org
              (insert ":PROPERTIES:\n:user-invocable: true\n:POST: (gptel-agent-hook-discovery-test--hook 'revised)"
                      "\n:END:\nRevised"))
            (set-file-times org (time-add (current-time) 2))
            (setq gptel-agent-hook-discovery-test--events nil)
            (gptel-agent-update)
            (should-not gptel-agent-hook-discovery-test--events)
            (gptel-preset 'ask setter)
            (should (equal gptel-agent-hook-discovery-test--events
                           '((revised "Revised") (revised evaluated))))
            ;; Reapplying the same cached definition calls the resolved hook.
            (setq gptel-agent-hook-discovery-test--events nil)
            (gptel-agent-update)
            (gptel-preset 'ask setter)
            (should (equal gptel-agent-hook-discovery-test--events '((revised "Revised"))))))
      (delete-directory root t))))

(ert-deftest gptel-agent-discovery-isolates-damaged-files-and-recovers-after-repair ()
  (let* ((root (make-temp-file "gptel-agent-discovery-" t))
         (ask (expand-file-name "ask.md" root))
         (plan (expand-file-name "gptel-plan.org" root))
         (gptel-agent-dirs (list root)) (gptel-agent-skill-dirs nil)
         gptel-agent--agents gptel-agent--agent-files gptel-agent--file-cache
         gptel-agent--registered-agents gptel-agent--additional-subagents
         gptel--known-presets warnings)
    (unwind-protect
        (with-temp-buffer
          (with-temp-file plan (insert ":PROPERTIES:\n:user-invocable: true\n:DESCRIPTION: Planner\n:END:\nPlan"))
          (with-temp-file ask (insert "---\ndescription: Unfinished"))
          (cl-letf (((symbol-function 'display-warning)
                     (lambda (type message &rest _)
                       (when (eq type 'gptel-agent) (push message warnings)))))
            (gptel-agent-update)
            (should (equal (plist-get (gptel-get-preset 'gptel-plan) :system) "Plan"))
            (should-not (assoc "ask" gptel-agent--registry-snapshot))
            (should-error (gptel--apply-preset 'ask) :type 'user-error)
            (should (length= warnings 1))
            (should (string-search ask (car warnings)))
            (should (string-search "no closing delimiter" (car warnings)))
            ;; A closing delimiter at end of file is valid without a prompt body.
            (with-temp-file ask (insert "---\nuser-invocable: true\ndescription: Repaired\n---"))
            (gptel-agent-update)
            (should (equal (plist-get (gptel-get-preset 'ask) :description) "Repaired"))
            ;; A later full read can encounter damage after metadata discovery.
            ;; Neither the direct lookup nor a fresh project preset uses stale metadata.
            (with-temp-file ask (insert "---\ndescription: Editing again"))
            (should-not (assoc "ask" (gptel-agent--full-agent-definitions)))
            (should-not (gptel-get-preset 'ask))
            (should-error (gptel--apply-preset 'ask) :type 'user-error)
            (gptel-agent-update)
            (should (equal (plist-get (gptel-get-preset 'gptel-plan) :system) "Plan"))
            (should-not (assq 'ask gptel--known-presets))
            (should (length= warnings 2))
            (with-temp-file ask (insert "---\nuser-invocable: true\ndescription: Finished\n---\nAsk again"))
            (gptel-agent-update)
            (should (equal (plist-get (gptel-get-preset 'ask) :system) "Ask again"))))
      (delete-directory root t))))

(provide 'gptel-agent-hook-discovery-test)
;;; gptel-agent-hook-discovery-test.el ends here
