;;; gptel-agent-plan-review-test.el --- Private, local plan reviews -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'ert-x)
(require 'gptel-agent-session-test)
(require 'gptel-agent-plan-review)

(defconst gptel-agent-plan-test--text
  "# Plan: Review
Goal
## S1 Add the option
Today: `source.el:2` `my-option` does X. Also `../secret.el:1`.
Proposed: Extend it.
Related: `test.el:1` checks X.
Check: Exercise X.
## S2 Document it
After: S1
Today: `new.el` is new.
Proposed: Document X.
## Notes
<script>alert('text')</script>")

(defmacro gptel-agent-plan-test--with-host (&rest body)
  "Run BODY without launching a browser, network request or model."
  (declare (indent 0))
  `(ert-with-temp-directory directory
     (let* ((default-directory (file-name-as-directory (file-truename directory)))
            (gptel-canvas--apps (make-hash-table :test #'equal))
            (gptel-canvas-directory (expand-file-name "library/" default-directory))
            (gptel-agent-canvas-enabled nil)
            display)
       (make-directory ".git")
       (with-temp-file "source.el" (insert "one\nsource-anchor\nthree\n"))
       (with-temp-file "test.el" (insert "test-anchor\n"))
       (cl-letf (((symbol-function 'gptel-canvas-open)
                  (lambda (_app mode) (setq display mode)))
                 ((symbol-function 'gptel-canvas--webkit-p) #'ignore)
                 ((symbol-function 'gptel-canvas-available-p) #'always)
                 ((symbol-function 'gptel-canvas-http-stop) #'ignore)
                 ((symbol-function 'gptel-request)
                  (lambda (&rest _) (ert-fail "Unexpected model request"))))
         (save-window-excursion ,@body)))))

(defmacro gptel-agent-plan-test--chat (&rest body)
  "Create a temporary interactive chat and review its response in BODY."
  (declare (indent 0))
  `(with-current-buffer (generate-new-buffer " *plan chat*")
     (setq-local gptel-mode t)
     (insert "Prompt\n" (propertize gptel-agent-plan-test--text 'gptel 'response))
     (unwind-protect (progn ,@body)
       (when (buffer-live-p gptel-agent-draft--buffer)
         (kill-buffer gptel-agent-draft--buffer))
       (kill-buffer (current-buffer)))))

(defun gptel-agent-plan-test--call (app name &rest args)
  "Exercise the authenticated host API for APP using action NAME and ARGS."
  (gptel-canvas--api
   (gptel-canvas-id app) (gptel-canvas-secret app)
   (json-serialize `((method . "call") (version . 1) (name . ,(concat "plan." name))
                     (args . ,args)))))

(defun gptel-agent-plan-test--mark (app id &optional undo)
  (gptel-agent-plan-test--call app "review" (cons 'id id) (cons 'reviewed (if undo :false t))))

(ert-deftest gptel-agent-plan-review-private-and-lazy ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-plan-test--chat
      (let* ((source (buffer-string))
             (tick (buffer-chars-modified-tick))
             (app (gptel-agent-plan-review))
             (id (gptel-canvas-id app))
             (key (gptel-canvas-secret app))
             (state (gptel-canvas-state app))
             (step (aref (alist-get 'steps state) 0))
             (ref (aref (alist-get 'todayRefs step) 0))
             (args (cons 'id (alist-get 'id ref)))
             (gptel-canvas-chat-function (lambda (&rest _) (ert-fail "Unexpected chat routing"))))
        (should (eq display 'browser))
        (should-not gptel-agent-canvas--grant)
        (should-not (gptel-canvas-owner app))
        (should-not (gptel-canvas-list))
        (should-error (gptel-canvas--choose) :type 'user-error)
        (should-error (gptel-canvas-save app) :type 'user-error)
        (should-error (gptel-canvas-update app "<p>Other</p>") :type 'user-error)
        (should-error (gptel-agent-canvas-attach id) :type 'user-error)
        (should-not (file-exists-p gptel-canvas-directory))
        (should (eq :false (alist-get 'chatAvailable
                                      (gptel-canvas--api id key '((method . "load"))))))
        (dolist (method '("chat" "chooseChat" "patch"))
          (should-error (gptel-canvas--api id key `((method . ,method) (version . 1)
                                                  (revision . 1) (patch (steps . []))))
                        :type 'user-error))
        (should-not (string-search "source-anchor" (json-serialize state)))
        (should-not (string-search "alert('text')" (gptel-canvas-html app)))
        (should (= (length (alist-get 'todayRefs step)) 1))
        (should (equal (alist-get 'text (gptel-agent-plan-test--call app "original"))
                       gptel-agent-plan-test--text))
        (should (equal (alist-get 'lines (gptel-agent-plan-test--call app "excerpt" args))
                       ["one" "source-anchor" "three"]))
        (should (equal (alist-get 'lines
                                  (gptel-agent-plan-test--call
                                   app "excerpt" (assq 'id (aref (alist-get 'relatedRefs step) 0))))
                       ["test-anchor"]))
        (dolist (op '("excerpt" "open"))
          (should (alist-get 'error (gptel-agent-plan-test--call app op '(id . "source.el"))))
          (should (alist-get 'error (gptel-agent-plan-test--call app op args '(path . "test.el")))))
        (let ((gptel-agent-canvas-enabled t))
          (gptel-agent-plan-test--chat
            (setq-local gptel-use-tools t)
            (gptel-agent-canvas-enable)
            (should-not (gptel-agent-canvas-reference id))
            (should-error (gptel-agent-canvas--app (gptel-agent-canvas--current) id))))
        (should (equal source (buffer-string)))
        (should (= tick (buffer-chars-modified-tick)))))))

(ert-deftest gptel-agent-plan-review-selects-only-finished-responses ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-plan-test--chat
      (let ((old (point)))
        (insert "\nQuestion\n" (propertize "## S9 Newer" 'gptel 'response)
                "\n``` reasoning\n" (propertize "## S8 Hidden" 'gptel 'response)
                "\n```\n" (propertize "## S7 Tool" 'gptel '(tool . "Read")) "\n")
        (let ((pos (point-marker)))
          (insert (propertize "## S6 Streaming" 'gptel 'response))
          (setq-local gptel--fsm-last (gptel-make-fsm :state 'WAIT :info (list :position pos)))
          (dolist (state '(WAIT ABRT ERRS))
            (setf (gptel-fsm-state gptel--fsm-last) state)
            (should-error (gptel-agent-plan-review) :type 'user-error))
          (insert "\n"))
        (let ((app (gptel-agent-plan-review)))
          (should (equal (alist-get 'text (gptel-agent-plan-test--call app "original"))
                         "## S9 Newer"))
          (goto-char old)
          (let ((history (gptel-agent-plan-review)))
            (should-not (gptel-canvas-get (gptel-canvas-id app)))
            (should (equal (alist-get 'text (gptel-agent-plan-test--call history "original"))
                           gptel-agent-plan-test--text))))))))

(ert-deftest gptel-agent-plan-review-region-including-oversize-text ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-plan-test--chat
      (let ((text (concat "Old unstructured handoff " (make-string 140000 ?λ)))
            (transient-mark-mode t) (gptel-canvas--max-bytes 32768))
        (insert "\n")
        (push-mark (point) t t)
        (insert text)
        (let* ((app (gptel-agent-plan-review))
               (first (gptel-agent-plan-test--call app "original"))
               (next (gptel-agent-plan-test--call app "original" (cons 'offset (alist-get 'next first)))))
          (should (equal [] (alist-get 'steps (gptel-canvas-state app))))
          (should (equal text (concat (alist-get 'text first) (alist-get 'text next)))))))))

(ert-deftest gptel-agent-plan-review-webkit-prefix-and-failed-launch ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-plan-test--chat
      (cl-letf (((symbol-function 'gptel-canvas--webkit-p) #'always))
        (gptel-agent-plan-review)
        (should (eq display 'xwidget))
        (let ((app (gptel-agent-plan-review t)))
          (should (eq display 'browser))
          (cl-letf (((symbol-function 'gptel-canvas-open)
                     (lambda (&rest _) (user-error "Launch failed"))))
            (should-error (gptel-agent-plan-review) :type 'user-error)
            (should (= (hash-table-count gptel-canvas--apps) 1))
            (should (eq app (gptel-canvas-get (gptel-canvas-id app))))))))
    (should (zerop (hash-table-count gptel-canvas--apps)))))

(ert-deftest gptel-agent-plan-review-close-is-local-and-revokes-actions ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-plan-test--chat
      (let ((app (gptel-agent-plan-review)))
        (should (alist-get 'ok (gptel-agent-plan-test--mark app "S1")))
        (gptel-agent-plan-test--chat
          (should-error (gptel-agent-plan-review-close) :type 'user-error)
          (let ((other (gptel-agent-plan-review)))
            (should (equal [] (alist-get 'reviewed (gptel-canvas-state other))))
            (call-interactively #'gptel-agent-plan-review-close)
            (should-error (gptel-agent-plan-test--call other "original") :type 'user-error)))
        (should (eq app (gptel-canvas-get (gptel-canvas-id app))))
        (call-interactively #'gptel-agent-plan-review-close)
        (should-not gptel-agent-plan--active)
        (should-error (gptel-agent-plan-test--mark app "S2") :type 'user-error)
        (should (equal ["S1"] (alist-get 'reviewed (gptel-canvas-state (gptel-agent-plan-review)))))))))

(ert-deftest gptel-agent-plan-review-no-project-or-remote-keeps-plan-text ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-plan-test--chat
      (dolist (default-directory (list default-directory "/ssh:host:/checkout/"))
        (cl-letf (((symbol-function 'project-current)
                   (lambda (&rest _)
                     (when (file-remote-p default-directory) (ert-fail "Remote discovery")) nil)))
          (let* ((app (gptel-agent-plan-review))
                 (step (aref (alist-get 'steps (gptel-canvas-state app)) 0)))
            (should (equal [] (alist-get 'todayRefs step)))
            (should (string-search "source.el:2" (alist-get 'today step)))))))))

(ert-deftest gptel-agent-plan-review-feedback-drafts-only-in-live-origin ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-plan-test--chat
      (let* ((chat (setq-local gptel-agent-discussion--self
                               (gptel-agent-discussion--make-chat
                                :id "review" :title "Plan" :buffer (current-buffer))))
             (app (gptel-agent-plan-review))
             (transcript (buffer-string))
             (draft (gptel-agent-draft--get (current-buffer)))
             (feedback (lambda () (gptel-agent-plan-test--call
                                   app "feedback" '(id . "S1") '(message . "Check [x](file:///a)")))))
        (with-current-buffer draft (insert "My earlier draft"))
        (with-temp-buffer (should (alist-get 'ok (funcall feedback))))
        (with-current-buffer draft
          (should (string-prefix-p "My earlier draft" (buffer-string)))
          (should (string-search "S1 — Add the option" (buffer-string)))
          (should (string-search "Check [x] (file:///a)" (buffer-string)))
          (setq-local gptel-agent-draft--pending '(queue)))
        (should (alist-get 'error (funcall feedback)))
        (should (equal transcript (buffer-string)))
        (gptel-agent-discussion--close chat)
        (should-not gptel-agent-plan--active)
        (should-error (funcall feedback) :type 'user-error)))))

(ert-deftest gptel-agent-plan-review-revalidates-plan-and-source ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-plan-test--chat
      (let ((app (gptel-agent-plan-review)))
        (should (alist-get 'ok (gptel-agent-plan-test--mark app "S1")))
        (with-temp-file "source.el" (insert "changed\nanchor\n"))
        (should (eq t (alist-get 'stale (gptel-agent-plan-test--call app "excerpt" '(id . "r0")))))
        (should (alist-get 'error (gptel-agent-plan-test--call app "open" '(id . "r0"))))
        (should (alist-get 'error (gptel-agent-plan-test--mark app "S1")))
        (setq app (gptel-agent-plan-review))
        (should (equal [] (alist-get 'reviewed (gptel-canvas-state app))))
        (should (alist-get 'ok (gptel-agent-plan-test--mark app "S2")))
        (should (equal ["S2"] (alist-get 'reviewed (gptel-canvas-state app))))
        (let ((default-directory "/")) (should (alist-get 'error (gptel-agent-plan-test--mark app "S2"))))
        (goto-char (point-min))
        (search-forward "Add the option")
        (insert "new")
        (should (alist-get 'error (gptel-agent-plan-test--call app "original")))
        (should (alist-get 'error (gptel-agent-plan-test--call app "excerpt" '(id . "r0"))))
        (should (alist-get 'error (gptel-agent-plan-test--mark app "S2")))
        (should (alist-get 'error (gptel-agent-plan-test--call
                                   app "feedback" '(id . "S2") '(message . "stale"))))
        (should-not gptel-agent-draft--buffer)))))

(ert-deftest gptel-agent-plan-review-opens-verified-source-at-line ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-plan-test--chat
      (let* ((file (expand-file-name "source.el"))
             (app (gptel-agent-plan-review))
             (step (aref (alist-get 'steps (gptel-canvas-state app)) 0)))
        (unwind-protect
            (progn
              (should (alist-get 'ok (gptel-agent-plan-test--call
                                      app "open" (assq 'id (aref (alist-get 'todayRefs step) 0)))))
              (with-current-buffer (window-buffer)
                (should (equal file buffer-file-name))
                (should (looking-at-p "source-anchor"))
                (should-not (buffer-modified-p))))
          (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer)))))))

(ert-deftest gptel-agent-plan-review-session-rebuilds-by-chat-and-revision ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-session-test--with-store
      (let* ((chat (gptel-agent-session-test--buffer "*Plan chat*" "Prompt\n"))
             (answer (propertize gptel-agent-plan-test--text 'gptel 'response))
             id saved)
        (with-current-buffer chat
          (insert answer)
          (let ((app (gptel-agent-plan-review)))
            (should (alist-get 'ok (gptel-agent-plan-test--mark app "S1"))))
          (insert "\nRevise\n" (propertize (concat answer " revised") 'gptel 'response))
          (let ((app (gptel-agent-plan-review)))
            (should (equal [] (alist-get 'reviewed (gptel-canvas-state app))))
            (should (alist-get 'ok (gptel-agent-plan-test--mark app "S2"))))
          (gptel-agent-session-save)
          (setq id gptel-agent-session--id saved (gptel-agent-session--read id))
          (should-not (plist-get saved :canvases))
          (should-not (string-match-p "source-anchor\\|<!doctype\\|preview-"
                                      (prin1-to-string saved))))
        (gptel-agent-session-test--forget chat)
        (should (zerop (hash-table-count gptel-canvas--apps)))
        (with-current-buffer (gptel-agent-session-restore id)
          (should-not gptel-agent-plan--active)
          (should (equal ["S2"] (alist-get 'reviewed (gptel-canvas-state (gptel-agent-plan-review)))))
          (goto-char (point-min))
          (search-forward "## S1")
          (let ((app (gptel-agent-plan-review)))
            (should (equal ["S1"] (alist-get 'reviewed (gptel-canvas-state app))))
            (let ((copy (clone-buffer nil nil)))
              (unwind-protect
                  (with-current-buffer copy
                    (should-not gptel-agent-plan--active)
                    (should-not gptel-agent-session--plan-reviews))
                (kill-buffer copy)))
            (should (alist-get 'ok (gptel-agent-plan-test--mark app "S1" t)))
            (should (equal [] (alist-get 'reviewed (gptel-canvas-state app))))))))))

(ert-deftest gptel-agent-plan-review-checkpoint-alone-never-requests-a-title ()
  (gptel-agent-plan-test--with-host
    (gptel-agent-session-test--with-store
      (with-current-buffer (gptel-agent-session-test--buffer "*Untitled plan*" "Prompt\n")
        (insert (propertize gptel-agent-plan-test--text 'gptel 'response))
        (gptel-agent-session-save)
        (let ((app (gptel-agent-plan-review))
              (gptel-agent-session-auto-title t)
              calls)
          (cl-letf (((symbol-function 'gptel-agent-session--request-title)
                     (lambda (&rest _) (push t calls))))
            (should (alist-get 'ok (gptel-agent-plan-test--mark app "S1")))
            (should (alist-get 'ok (gptel-agent-plan-test--mark app "S2")))
            (gptel-agent-session--drain t)
            (should-not calls)
            (insert "\nMore input")
            (gptel-agent-session--drain t)
            (should calls)))))))

(provide 'gptel-agent-plan-review-test)
;;; gptel-agent-plan-review-test.el ends here
