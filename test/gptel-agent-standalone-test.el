;;; gptel-agent-standalone-test.el --- Optional package coverage -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-agent)
(require 'gptel-agent-tools-introspection)

(ert-deftest gptel-agent-standalone-bundled-definitions-and-introspection ()
  (let ((original (symbol-function 'require))
        (gptel-agent-dirs (list (expand-file-name "../agents/" gptel-agent--bundled-skill-dir)))
        (gptel-agent-skill-dirs nil)
        gptel-agent--file-cache gptel-agent--skill-file-cache
        gptel-agent--agents gptel-agent--agent-files gptel--known-presets
        gptel-agent--registered-agents gptel-agent--additional-subagents)
    (cl-letf (((symbol-function 'require)
               (lambda (feature &optional file noerror)
                 (if (memq feature '(yaml orderless))
                     (unless noerror (ert-fail (list "Missing optional package" feature)))
                   (funcall original feature file noerror)))))
      (with-temp-buffer
        (gptel-agent-update)
        (dolist (name '("ask" "gptel-agent" "gptel-plan" "introspector" "researcher" "result-explorer"))
          (let ((definition (cdr (assoc name gptel-agent--registry-snapshot))))
            (should (stringp (plist-get definition :system)))
            (should (consp (plist-get definition :tools)))))
        (should (equal (plist-get (gptel-agent--agent-plist "ask") :agents)
                       '("researcher" "result-explorer")))
        (should (= (plist-get (gptel-agent--agent-plist "researcher") :task-timeout) 3600))
        (dolist (name '("main-chat-messages" "managed-discussions"))
          (let* ((entry (assoc name gptel-agent--skills))
                 (file (expand-file-name "SKILL.md" (cadr entry)))
                 (skill (cdr (gptel-agent--cached-read-skill-file file t))))
            (should (stringp (plist-get skill :system)))
            (should (stringp (plist-get skill :allowed-tools)))))
        (dolist (spec '(("function_completions" "gptel-agent-update")
                        ("command_completions" "gptel-agent-update")
                        ("variable_completions" "gptel-agent-dirs")))
          (let ((matches (funcall (gptel-tool-function (gptel-get-tool (car spec))) (cadr spec))))
            (should (member (cadr spec) (split-string matches "\n")))))))))

(ert-deftest gptel-agent-standalone-frontmatter-preserves-restrictions ()
  (cl-letf (((symbol-function 'gptel-agent--frontmatter-data) #'gptel-agent--simple-frontmatter))
    (let ((result (gptel-agent--parse-yaml-frontmatter
                   (concat "name: reviewer\n"
                           "description: 'Inspect the team''s work'\n"
                           "agents: []\ntools:\n  - Read\n  - \"Grep\"\n"
                           "user-invocable: true\nagent-tool-policy: review-only # required\n")
                   #'always)))
      (should (eq (plist-get result :agent-tool-policy) 'review-only))
      (should (equal (plist-get result :description) "Inspect the team's work"))
      (should (plist-member result :agents))
      (should-not (plist-get result :agents))
      (should (equal (plist-get result :tools) '("Read" "Grep"))))
    (dolist (invalid '("agent-tool-policy: &base review" "agent-tool-policy: *base"
                       "agent-tool-policy: []" "agent-tool-policy: {allow: Read}"
                       "agent-tool-policy:\n  allow: Read" "agents: [Read"
                       "agent-tool-policy: review\nagent-tool-policy: null"
                       "description: |\n  agent-tool-policy: review"))
      (should-error (gptel-agent--parse-yaml-frontmatter invalid #'always)))))

(provide 'gptel-agent-standalone-test)
;;; gptel-agent-standalone-test.el ends here
