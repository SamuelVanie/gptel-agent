;;; gptel-canvas.el --- Browser applications backed by a live Emacs -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Standalone host shared by Agent and Runner.  Loading it does not start
;; a listener.  An app is a self-contained HTML document plus a set of
;; explicit Elisp actions.  Neither gptel nor a model is needed for local
;; interactions.  Only the trusted outer page gets the app's bearer key.

;;; Code:

(require 'cl-lib)
(require 'browse-url)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'gptel-canvas-http)

(declare-function xwidget-webkit-browse-url "xwidget" (url &optional new-session))
(declare-function xwidget-webkit-goto-uri "xwidget.c" (xwidget uri))
(declare-function xwidget-at "xwidget" (pos))
(defvar xwidget-webkit-buffer-name-format)

(defgroup gptel-canvas nil
  "Browser applications backed by Emacs."
  :group 'applications)

(defcustom gptel-canvas-directory (locate-user-emacs-file "gptel-canvas/")
  "Local directory for saved canvas documents, data and version history."
  :type 'directory)

(defcustom gptel-canvas-display 'browser
  "Open apps in the default browser or in an Emacs WebKit buffer."
  :type '(choice (const browser) (const xwidget)))

(defconst gptel-canvas--host-file
  (expand-file-name "canvas/host.html"
                    (file-name-directory (or load-file-name buffer-file-name))))

(cl-defstruct (gptel-canvas (:constructor gptel-canvas--make))
  id title html owner actions extra secret state saved-file saved-stamp
  (revision 0) (version 1) browser-actions last-seen client errors requests views private)

(cl-defstruct (gptel-canvas--request (:constructor gptel-canvas--request-create))
  id action args callback live-p delivered timer)

(defvar gptel-canvas--apps (make-hash-table :test #'equal))
(defvar gptel-canvas--activity (make-hash-table :test #'eq :weakness 'key)
  "Last open or focused check-in, scoped to a live instance, never a saved ID.")
(defvar gptel-canvas--sequence 0)
(defvar gptel-canvas--calling nil)
(defvar-local gptel-canvas--view-id nil)
(defvar-local gptel-canvas--view-seen nil)
(defvar-local gptel-canvas--origin nil)
(defvar-local gptel-canvas--inspected nil)
(defvar gptel-canvas-save-hook nil
  "Functions called with the app after an explicit save or restore.")
(defvar gptel-canvas-chat-function nil
  "Optional trusted host handler for choosing and addressing a chat.
Called with APP, METHOD and DATA.  On load return a chat configuration
or nil to leave the app's original capabilities unchanged.")
(defconst gptel-canvas--max-bytes (* 1024 1024))

(defun gptel-canvas-available-p ()
  "Check for the browser host and secure local session key support."
  (and (fboundp 'gnutls-hash-digest) (file-readable-p gptel-canvas--host-file)))

(defun gptel-canvas-get (id)
  "Return the active app with ID, or nil."
  (gethash id gptel-canvas--apps))

(defun gptel-canvas-list ()
  "Return all discoverable live apps in this Emacs session."
  (seq-remove #'gptel-canvas-private (hash-table-values gptel-canvas--apps)))

(defun gptel-canvas-last-active (app)
  "Return the time APP was last opened or focused, or zero if unknown."
  (gethash app gptel-canvas--activity 0))

(defun gptel-canvas--check (app)
  "Check APP identity before granting access to the active session."
  (unless (and (gptel-canvas-available-p) app
               (eq app (gptel-canvas-get (gptel-canvas-id app)))
               (or (not (bufferp (gptel-canvas-owner app)))
                   (buffer-live-p (gptel-canvas-owner app))))
    (user-error "This canvas is unavailable or closed")))

(defun gptel-canvas--validate-html (html)
  "Validate self-contained HTML size before storing it."
  (unless (and (stringp html) (not (string-blank-p html))
               (<= (string-bytes html) (* 2 gptel-canvas--max-bytes)))
    (user-error "Expected a non-empty canvas document of at most 2 MiB")))

(defun gptel-canvas--object-p (object)
  "Check that OBJECT is a JSON object represented by a symbol alist."
  (and (proper-list-p object)
       (cl-every (lambda (item) (and (consp item) (symbolp (car item)))) object)))

(cl-defun gptel-canvas-create (&key id title html owner actions state private)
  "Create an independent app named TITLE with HTML, OWNER, ACTIONS and STATE.
ID defaults to a new opaque identifier.  ACTIONS maps string names to
trusted functions of (APP ARGS).  ARGS and STATE use JSON symbol alists.
PRIVATE creates an unlisted, unsavable host view with no chat routing
or browser patches.  Use `gptel-canvas-add-actions' for its operations."
  (unless (gptel-canvas-available-p)
    (user-error "Browser apps require GnuTLS and the bundled canvas/host.html"))
  (unless (and (stringp title) (not (string-blank-p title))
               (<= (length title) 160))
    (user-error "Provide a canvas title of 1–160 characters"))
  (gptel-canvas--validate-html html)
  (when (and private (or id owner actions))
    (user-error "Private views require a fresh ID and no chat owner or actions"))
  (setq id (or id (concat (when private "preview-") (substring (gptel-canvas-http-key) 0 24))))
  (unless (string-match-p "\\`[a-zA-Z0-9_-]\\{1,64\\}\\'" id)
    (user-error "Invalid canvas ID"))
  (when (gptel-canvas-get id)
    (user-error "Canvas %s is already open" id))
  (let ((app (gptel-canvas--make :id id :title title :owner owner
                                 :actions actions :html html :private private
                                 :secret (gptel-canvas-http-key))))
    (puthash id app gptel-canvas--apps)
    (condition-case err
        (when state (gptel-canvas-patch app state))
      (error (remhash id gptel-canvas--apps) (signal (car err) (cdr err))))
    app))

(defun gptel-canvas--arm (app)
  "Start the timeout for APP's next browser request."
  (when-let* ((request (car (gptel-canvas-requests app))))
    (unless (gptel-canvas--request-timer request)
      (setf (gptel-canvas--request-timer request)
            (run-at-time 45 nil #'gptel-canvas--timeout app request)))))

(defun gptel-canvas--timeout (app request)
  "Expire REQUEST on APP, distinguishing a missing reply from no delivery."
  (gptel-canvas--finish
   app request nil
   (if (gptel-canvas--request-delivered request)
       "Browser timed out after delivery. Check state before retrying"
     "Browser timed out before delivery. Action was not sent")))

(defun gptel-canvas--finish (app request result error-message)
  "Complete REQUEST on APP with RESULT or ERROR-MESSAGE at most once."
  (when (memq request (gptel-canvas-requests app))
    (setf (gptel-canvas-requests app) (delq request (gptel-canvas-requests app)))
    (when-let* ((timer (gptel-canvas--request-timer request)))
      (cancel-timer timer))
    (gptel-canvas--arm app)
    (funcall (gptel-canvas--request-callback request) result error-message)))

(defun gptel-canvas--reset (app)
  "Revoke APP's runtime bindings and fail any pending browser calls."
  ;; A callback may immediately poll the replacement or queue new work.
  ;; Detach the entire old queue before invoking any callback.
  (let ((requests (gptel-canvas-requests app)))
    (setf (gptel-canvas-requests app) nil
          (gptel-canvas-extra app) nil
          (gptel-canvas-browser-actions app) nil
          (gptel-canvas-errors app) nil
          (gptel-canvas-client app) nil
          (gptel-canvas-last-seen app) nil)
    ;; Only the head has a timer.
    (when-let* ((head (car requests))
                (timer (gptel-canvas--request-timer head)))
      (cancel-timer timer))
    (dolist (req requests)
      (condition-case err
          (funcall (gptel-canvas--request-callback req)
                   nil (if (gptel-canvas--request-delivered req)
                           "Canvas closed or replaced after delivery. Check state before retrying"
                         "Canvas closed or replaced"))
        ((error quit)
         (display-warning 'gptel-canvas
                          (format "Canvas cancellation callback failed (%s)" (car err))))))))

(defun gptel-canvas--check-version (app expected-version)
  "Require the live APP to match EXPECTED-VERSION before changing source."
  (gptel-canvas--check app)
  (unless (equal expected-version (gptel-canvas-version app))
    (user-error "Canvas source changed. Read it again before editing")))

(defun gptel-canvas-update (app html &optional expected-version)
  "Replace APP's HTML, preserving data but revoking added capabilities.
When EXPECTED-VERSION is supplied, reject changes to an outdated source."
  (if expected-version (gptel-canvas--check-version app expected-version)
    (gptel-canvas--check app))
  (when (gptel-canvas-private app) (user-error "Private view source is read-only"))
  (gptel-canvas--validate-html html)
  (when (gptel-canvas-saved-file app)
    (gptel-canvas--persist app html (gptel-canvas-state app) 'replace))
  (setf (gptel-canvas-html app) html)
  (cl-incf (gptel-canvas-version app))
  (gptel-canvas--reset app)
  (gptel-canvas-describe app))

(defun gptel-canvas-replace-text (app old new expected-version)
  "Replace one exact occurrence of OLD with NEW in APP at EXPECTED-VERSION.
Fail without changing APP if OLD is absent or ambiguous.  Like
`gptel-canvas-update', return the updated app description."
  (gptel-canvas--check-version app expected-version)
  (unless (and (stringp old) (not (string-empty-p old)) (stringp new)
               (not (equal old new)))
    (user-error "Supply a nonempty old string and a different new string"))
  (let* ((html (gptel-canvas-html app))
         (start (string-search old html)))
    (unless (and start (not (string-search old html (1+ start))))
      (user-error "Old text must occur exactly once in the canvas source"))
    (gptel-canvas-update app (concat (substring html 0 start) new
                                      (substring html (+ start (length old))))
                         expected-version)))

(defun gptel-canvas-add-actions (app actions)
  "Grant extra host ACTIONS to the current source version of APP."
  (gptel-canvas--check app)
  (setf (gptel-canvas-extra app) actions))

(defun gptel-canvas-close (app)
  "Revoke APP's URL and all its actions immediately."
  (when (eq app (gptel-canvas-get (gptel-canvas-id app)))
    (remhash (gptel-canvas-id app) gptel-canvas--apps)
    (gptel-canvas--reset app)
    (when (zerop (hash-table-count gptel-canvas--apps))
      (gptel-canvas-http-stop))))

(defun gptel-canvas--choose (&optional predicate)
  "Read a live app matching PREDICATE using completion."
  (let ((items (mapcar (lambda (app)
                         (cons (format "%s  [%s]" (gptel-canvas-title app)
                                       (gptel-canvas-id app)) app))
                       (if predicate (seq-filter predicate (gptel-canvas-list))
                         (gptel-canvas-list)))))
    (unless items (user-error "No matching open canvases"))
    (cdr (assoc (completing-read "Canvas: " items nil t) items))))

(defun gptel-canvas--target ()
  "Return the app being inspected, or prompt for an open one."
  (or gptel-canvas--inspected (gptel-canvas--choose)))

(defun gptel-canvas-url (app)
  "Start the listener if necessary and return APP's private browser URL."
  (gptel-canvas--check app)
  (format "%s/#%s.%s"
          (gptel-canvas-http-start gptel-canvas--host-file #'gptel-canvas--api)
          (gptel-canvas-id app) (gptel-canvas-secret app)))

(defun gptel-canvas--webkit-p ()
  "Whether a WebKit view can be created on the selected frame."
  (and (display-graphic-p) (featurep 'xwidget-internal) (require 'xwidget nil t)))

(defun gptel-canvas--views (app)
  "Return APP's surviving embedded view buffers, newest first."
  (setf (gptel-canvas-views app)
        (seq-filter (lambda (buffer)
                      (and (buffer-live-p buffer)
                           (buffer-local-value 'gptel-canvas--view-id buffer)))
                    (gptel-canvas-views app))))

(defun gptel-canvas--start-view (app)
  "Launch APP in a fresh WebKit buffer in the selected window."
  ;; WebKit inserts its initial URL into the buffer, invisibly.  Navigate
  ;; only after creation, and avoid user formats that include the URI.
  (let ((source (current-buffer)))
    (xwidget-webkit-browse-url "about:blank" t)
    (when (eq source (current-buffer)) (error "No new WebKit buffer"))
    (setq-local xwidget-webkit-buffer-name-format "*Canvas: %T*"
                gptel-canvas--view-id (number-to-string (cl-incf gptel-canvas--sequence))
                gptel-canvas--view-seen (float-time))
    (use-local-map (copy-keymap (current-local-map)))
    (local-set-key (kbd "C-c r") #'gptel-canvas-return)
    (xwidget-webkit-goto-uri
     (xwidget-at (point-min)) (concat (gptel-canvas-url app) "." gptel-canvas--view-id))
    (push (current-buffer) (gptel-canvas-views app))))

(defun gptel-canvas--beside (app new-view)
  "Display APP beside the selected window, optionally forcing NEW-VIEW."
  (unless (gptel-canvas--webkit-p)
    (user-error "WebKit unavailable here. Use M-x gptel-canvas-open-externally"))
  (let* ((origin (selected-window))
         (source (window-buffer origin))
         (switch-to-buffer-obey-display-actions nil)
         (views (unless new-view (gptel-canvas--views app)))
         (view (or (seq-find #'get-buffer-window views) (car views)))
         (visible (and view (get-buffer-window view)))
         (target (or visible (ignore-errors (split-window-right))
                     (ignore-errors (split-window-below))
                     (user-error "Enlarge the frame or use gptel-canvas-open-externally")))
         success)
    (unwind-protect
        (with-selected-window target
          (cond
           ;; A different, healthy tab can mask this view going offline.
           ;; Preserve the stale buffer and any unsent input it holds.
           ((or (not view)
                (>= (- (float-time) (buffer-local-value 'gptel-canvas--view-seen view)) 10))
            (condition-case nil
                (gptel-canvas--start-view app)
              (error (user-error "Could not open Canvas in WebKit. Try gptel-canvas-open-externally"))))
           ((not visible) (switch-to-buffer view)))
          (unless (eq target origin)
            (setq-local gptel-canvas--origin (cons origin source)))
          (setq success t))
      (when (and (not success) (window-live-p target))
        (if visible (set-window-buffer target view) (delete-window target))))))

;;;###autoload
(defun gptel-canvas-return ()
  "Return from a WebKit canvas to the window that opened it."
  (interactive)
  (let ((window (car gptel-canvas--origin))
        (buffer (cdr gptel-canvas--origin)))
    (cond
     ((not (buffer-live-p buffer)) (user-error "No live originating buffer"))
     ((and (window-live-p window) (eq (window-buffer window) buffer))
      (select-window window))
     (t (pop-to-buffer buffer)))))

;;;###autoload
(defun gptel-canvas-open (app &optional display new-view)
  "Open APP using DISPLAY, either `browser' or `xwidget'.
By default use `gptel-canvas-display'.  Reuse an embedded view unless
NEW-VIEW (interactively, a prefix argument) is non-nil.  Return APP's ID."
  (interactive (list (gptel-canvas--choose) nil current-prefix-arg))
  (gptel-canvas--check app)
  (pcase (or display gptel-canvas-display)
    ('xwidget (gptel-canvas--beside app new-view))
    ('browser
     ;; A browser error can contain the private launch URL.  Do not pass
     ;; it through a tool callback or include it in a chat transcript.
     (condition-case nil
         (browse-url-default-browser (gptel-canvas-url app) t)
       (error (user-error "Could not open Canvas in the external browser"))))
    (_ (user-error "Unknown Canvas display")))
  ;; A new view may not have had time to poll before the next chat turn.
  (puthash app (float-time) gptel-canvas--activity)
  (gptel-canvas-id app))

;;;###autoload
(defun gptel-canvas-open-beside (app &optional new-view)
  "Open APP beside the current window, reusing WebKit unless NEW-VIEW."
  (interactive (list (gptel-canvas--target) current-prefix-arg))
  (gptel-canvas-open app 'xwidget new-view))

;;;###autoload
(defun gptel-canvas-open-externally (app)
  "Open APP in the external browser without changing the display default."
  (interactive (list (gptel-canvas--target)))
  (gptel-canvas-open app 'browser))

;;;###autoload
(defun gptel-canvas-new-view (app)
  "Open another view of APP using `gptel-canvas-display'."
  (interactive (list (gptel-canvas--choose)))
  (gptel-canvas-open app nil t))

(defun gptel-canvas-whiteboard (owner actions)
  "Create a drawing board for OWNER with the supplied host ACTIONS."
  (gptel-canvas-create
   :title "Whiteboard" :owner owner :actions actions
   :html (with-temp-buffer
           (insert-file-contents
            (expand-file-name "whiteboard.html" (file-name-directory gptel-canvas--host-file)))
           (buffer-string))))

;;;###autoload
(defun gptel-canvas-stop ()
  "Close one app and revoke its URL.  Saved apps remain in the library."
  (interactive)
  (gptel-canvas-close (gptel-canvas--choose)))

(defun gptel-canvas--snapshot (app)
  "Return APP's current versioned state."
  (list (cons 'revision (gptel-canvas-revision app))
        (cons 'state (gptel-canvas-state app))))

(defun gptel-canvas-patch (app patch &optional expected-revision)
  "Merge PATCH into APP's state and return a snapshot.
When EXPECTED-REVISION is supplied, reject changes to an outdated snapshot."
  (gptel-canvas--check app)
  (unless (gptel-canvas--object-p patch)
    (user-error "Canvas patch must be a JSON object"))
  (when (and expected-revision
             (not (equal expected-revision (gptel-canvas-revision app))))
    (user-error "Canvas changed, inspect it again before editing"))
  (let ((state (copy-alist (gptel-canvas-state app))))
    (dolist (pair patch)
      (setf (alist-get (car pair) state) (cdr pair)))
    (when (> (string-bytes (json-serialize state)) gptel-canvas--max-bytes)
      (user-error "Canvas state exceeds 1 MiB"))
    (unless (equal state (gptel-canvas-state app))
      ;; Commit first.  A failed disk write must not acknowledge or publish
      ;; a state change that a subsequent session cannot recover.
      (when (gptel-canvas-saved-file app)
        (gptel-canvas--persist app (gptel-canvas-html app) state))
      (setf (gptel-canvas-state app) state)
      (cl-incf (gptel-canvas-revision app)))
    (gptel-canvas--snapshot app)))

(defun gptel-canvas--online-p (app &optional since)
  "Whether a browser has recently polled APP, at or after SINCE if given."
  (and (gptel-canvas-last-seen app)
       (or (null since) (>= (gptel-canvas-last-seen app) since))
       (< (- (float-time) (gptel-canvas-last-seen app)) 10)))

(defun gptel-canvas--actions (app)
  "Return all trusted Elisp actions of APP."
  (append (gptel-canvas-actions app) (gptel-canvas-extra app)))

(defun gptel-canvas-describe (app &optional since)
  "Return APP's data and callable operations without browser secrets.
With SINCE, only report a browser that has polled since that time."
  (gptel-canvas--check app)
  (let ((online (gptel-canvas--online-p app since)))
    (append
     (list (cons 'id (gptel-canvas-id app))
           (cons 'title (gptel-canvas-title app))
           (cons 'version (gptel-canvas-version app))
           (cons 'online (or online :false))
           (cons 'errors (vconcat (gptel-canvas-errors app)))
           (cons 'actions
                 (vconcat
                  (mapcar (lambda (action) (list (cons 'name (car action))
                                                 '(kind . "emacs")))
                          (gptel-canvas--actions app))
                  (and online (gptel-canvas-browser-actions app)))))
     (gptel-canvas--snapshot app))))

(defun gptel-canvas--call (app name args)
  "Run the named Emacs action NAME with ARGS on APP."
  (gptel-canvas--check app)
  (let ((fn (cdr (assoc name (gptel-canvas--actions app)))))
    (unless fn (user-error "No such Emacs action: %s" name))
    (unless (gptel-canvas--object-p args) (user-error "Expected an argument object"))
    (when gptel-canvas--calling (user-error "Another canvas action is in progress"))
    (let ((gptel-canvas--calling t))
      (funcall fn app args))))

(defun gptel-canvas-invoke (app name args callback &optional live-p)
  "Call APP action NAME with ARGS, reporting (RESULT ERROR) to CALLBACK.
Local actions run in this Emacs.  Browser actions require an open tab.
Each browser request is dispatched at most once, even with multiple tabs.
If supplied, LIVE-P is a zero-argument predicate checked just before
delivery to a browser.  A false result cancels the undelivered request.
Once delivered, the action cannot be recalled or automatically retried."
  (let (result failure queued)
    (condition-case err
        (progn
          (gptel-canvas--check app)
          (unless (and (stringp name) (gptel-canvas--object-p args))
            (user-error "Expected an action name and argument object"))
          (if (assoc name (gptel-canvas--actions app))
              (setq result (gptel-canvas--call app name args))
            (unless (and (gptel-canvas--online-p app)
                         (seq-find (lambda (a) (equal (alist-get 'name a) name))
                                   (gptel-canvas-browser-actions app)))
              (user-error "Open this canvas in a browser with action %s first" name))
            (let ((req (gptel-canvas--request-create
                        :id (cl-incf gptel-canvas--sequence) :action name
                        :args args :callback callback :live-p live-p)))
              (setf (gptel-canvas-requests app)
                    (nconc (gptel-canvas-requests app) (list req)))
              (gptel-canvas--arm app)
              (setq queued t))))
      ((error quit) (setq failure (error-message-string err))))
    (unless queued (funcall callback result failure))))

(defun gptel-canvas--action-choices (description)
  "Return the callable names and annotations from app DESCRIPTION."
  (let (choices)
    (seq-doseq (action (alist-get 'actions description))
      (let ((name (alist-get 'name action)))
        ;; Emacs handlers precede browser actions of the same name.
        (unless (assoc name choices)
          (push (cons name
                      (if-let* ((text (alist-get 'description action)))
                          (concat "  Browser  " (string-clean-whitespace text))
                        "  Emacs"))
                choices))))
    (nreverse choices)))

(defun gptel-canvas--action-result (app name result failure)
  "Show RESULT or FAILURE from APP action NAME without selecting a window."
  (let ((buffer (get-buffer-create (format "*Canvas result %s*" (gptel-canvas-id app)))))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize (format "%s · %s\n\n" (gptel-canvas-title app) name) 'face 'bold))
        (if failure (insert (propertize failure 'face 'error))
          (json-insert result))
        (goto-char (point-min))
        (set-buffer-modified-p nil)))
    (display-buffer buffer)))

(defun gptel-canvas--read-arguments (action)
  "Read JSON arguments for an annotated ACTION without saving input history."
  (let* ((history-add-new-input nil)
         (prompt (format "%s%s — JSON arguments: " (car action)
                         (truncate-string-to-width (cdr action) 100 nil nil "…")))
         (input (string-trim-left (read-string prompt nil nil "{}"))))
    (unless (string-prefix-p "{" input) (user-error "Expected a JSON object"))
    (condition-case nil
        (json-parse-string input :object-type 'alist)
      (json-error (user-error "Invalid JSON arguments")))))

;;;###autoload
(defun gptel-canvas-invoke-action (app)
  "Choose an advertised APP action and enter a JSON argument object.
Show the response in a read-only buffer.  Do not retry failed actions."
  (interactive (list (gptel-canvas--target)))
  (let* ((description (gptel-canvas-describe app))
         (choices (gptel-canvas--action-choices description))
         (host (gptel-canvas--actions app))
         (client (gptel-canvas-client app)))
    (unless choices
      (user-error "No actions available. Open the canvas and wait for it to register actions"))
    (let* ((name (let ((completion-extra-properties
                        (list :annotation-function (lambda (key) (cdr (assoc key choices))))))
                   (completing-read "Canvas action: " choices nil t)))
           (action (or (assoc name choices) (user-error "Choose a listed action")))
           (handler (cdr (assoc name host)))
           (args (gptel-canvas--read-arguments action)))
      (gptel-canvas--check-version app (alist-get 'version description))
      (let ((current-p
             (lambda ()
               (and (eq handler (cdr (assoc name (gptel-canvas--actions app))))
                    (or handler
                        (and (equal client (gptel-canvas-client app))
                             (member action (gptel-canvas--action-choices
                                             (gptel-canvas-describe app)))))))))
        (unless (funcall current-p)
          (user-error "Canvas view or action changed. Choose it again"))
        (gptel-canvas-invoke app name args
                             (apply-partially #'gptel-canvas--action-result app name)
                             current-p)))))

(defvar-keymap gptel-canvas-inspect-mode-map
  :parent special-mode-map
  "a" #'gptel-canvas-invoke-action
  "o" #'gptel-canvas-open-beside
  "b" #'gptel-canvas-open-externally)

(define-derived-mode gptel-canvas-inspect-mode special-mode "Canvas"
  "Inspect a live app, its registered actions and recent errors."
  (setq-local revert-buffer-function #'gptel-canvas--inspect-refresh))

(defun gptel-canvas--inspect-refresh (&rest _)
  "Refresh the current Canvas inspection without running any actions."
  (let* ((app gptel-canvas--inspected)
         (data (gptel-canvas-describe app))
         (owner (gptel-canvas-owner app))
         (online (eq t (alist-get 'online data)))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (propertize (alist-get 'title data) 'face 'bold) "  "
            (propertize (if online "Online" "Offline") 'face (if online 'success 'warning))
            (format "\nID       %s\nOwner    %s\nSource   v%d    State revision   %d\n"
                    (alist-get 'id data)
                    (cond ((buffer-live-p owner) (buffer-name owner))
                          ((equal (alist-get 'id data) "runner") "Runner")
                          (t "Standalone"))
                    (alist-get 'version data) (alist-get 'revision data))
            "\ng Refresh    a Invoke    o Open beside    b Browser    q Quit\n"
            (propertize "\nActions\n" 'face 'bold))
    (if-let* ((choices (gptel-canvas--action-choices data)))
        (dolist (entry choices) (insert (car entry) (cdr entry) "\n"))
      (insert "No registered actions\n"))
    (insert (propertize "\nRecent errors\n" 'face 'bold))
    (if (zerop (length (alist-get 'errors data))) (insert "None\n")
      (seq-doseq (entry (alist-get 'errors data))
        (insert (string-clean-whitespace entry) "\n")))
    (insert (propertize "\nShared state\n" 'face 'bold))
    (json-insert (alist-get 'state data))
    (insert "\n")
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

;;;###autoload
(defun gptel-canvas-inspect (app)
  "Inspect APP's status, owner, actions, recent errors and data in Emacs."
  (interactive (list (gptel-canvas--target)))
  (gptel-canvas--check app)
  (let ((buffer (get-buffer-create (format "*Canvas %s*" (gptel-canvas-id app)))))
    (with-current-buffer buffer
      (gptel-canvas-inspect-mode)
      (setq gptel-canvas--inspected app)
      (gptel-canvas--inspect-refresh))
    (pop-to-buffer buffer)))

(defun gptel-canvas--record-error (app text)
  "Keep a bounded list of recent browser errors TEXT for APP."
  (let ((message (truncate-string-to-width text 1000)))
    (setf (gptel-canvas-errors app)
          (seq-take (cons message (delete message (gptel-canvas-errors app))) 8))))

(defun gptel-canvas--poll (app data)
  "Check in a browser client for APP and return work for its DATA."
  (let ((case-fold-search nil)
        (version (gptel-canvas-version app))
        (client (alist-get 'client data))
        (active (eq t (alist-get 'active data)))
        (actions (alist-get 'actions data)))
    (unless (and (stringp client) (<= 1 (length client) 80)
                 (vectorp actions)
                 (or (<= (length actions) 128)
                     (and (= (length actions) 129)
                          (= 1 (cl-count "canvas.screenshot" actions
                                         :key (lambda (a) (alist-get 'name a)) :test #'equal))))
                 (seq-every-p
                  (lambda (item)
                    (let ((name (alist-get 'name item))
                          (description (alist-get 'description item)))
                      (and (stringp name) (<= 1 (length name) 100)
                           (not (string-match-p "\\`\\(?:runner\\|chat\\)\\." name))
                           (stringp description) (<= (length description) 1024))))
                  actions))
      (user-error "Invalid client or action descriptions"))
    (when-let* ((view (alist-get 'view data))
                ((stringp view))
                (buffer (seq-find (lambda (b)
                                    (equal view (buffer-local-value 'gptel-canvas--view-id b)))
                                  (gptel-canvas--views app))))
      (with-current-buffer buffer (setq gptel-canvas--view-seen (float-time))))
    (when (or active
              (not (gptel-canvas--online-p app))
              (equal client (gptel-canvas-client app)))
      (setf (gptel-canvas-last-seen app) (float-time)
            (gptel-canvas-client app) client
            (gptel-canvas-browser-actions app) actions)
      ;; Background polls keep the view online without selecting its app.
      (when active
        (puthash app (gptel-canvas-last-seen app) gptel-canvas--activity)))
    (let ((req (car (gptel-canvas-requests app))))
      ;; A finished turn may still have queued work.  Drain canceled
      ;; heads now so this very poll can take the next valid request.
      ;; Keep delivered calls in order until the original client replies
      ;; or times out, even if a different tab now has focus.
      (while (and req (not (gptel-canvas--request-delivered req))
                  (gptel-canvas--request-live-p req)
                  (not (ignore-errors (funcall (gptel-canvas--request-live-p req)))))
        (gptel-canvas--finish app req nil "Canvas action canceled before delivery")
        ;; A callback may close the app or replace its source.
        (gptel-canvas--check app)
        (unless (= version (gptel-canvas-version app))
          (user-error "Canvas replaced during poll"))
        (setq req (car (gptel-canvas-requests app))))
      (append
       (unless (equal (alist-get 'revision data) (gptel-canvas-revision app))
         (gptel-canvas--snapshot app))
       (when (and req (not (gptel-canvas--request-delivered req))
                  (equal client (gptel-canvas-client app))
                  (seq-some (lambda (item)
                              (equal (alist-get 'name item)
                                     (gptel-canvas--request-action req)))
                            actions))
         (setf (gptel-canvas--request-delivered req) client)
         (list (cons 'request
                     (list (cons 'id (gptel-canvas--request-id req))
                           (cons 'name (gptel-canvas--request-action req))
                           (cons 'args (gptel-canvas--request-args req))))))))))

(defun gptel-canvas--api (id key data)
  "Authenticate ID and KEY and process one JSON message DATA."
  (let ((app (gptel-canvas-get id))
        (method (and (listp data) (alist-get 'method data))))
    (unless (and app (equal key (gptel-canvas-secret app)))
      (user-error "Canvas closed or access revoked"))
    (gptel-canvas--check app)
    (when (stringp data)
      (setq data (json-parse-string data :object-type 'alist)
            method (alist-get 'method data)))
    (cond
     ((equal method "load")
      (let ((chat (and (not (gptel-canvas-private app)) gptel-canvas-chat-function
                       (funcall gptel-canvas-chat-function app method data))))
        (append (gptel-canvas--snapshot app)
                (when chat (list (cons 'chat chat)))
                (list (cons 'title (gptel-canvas-title app))
                      (cons 'html (gptel-canvas-html app))
                      (cons 'chatAvailable (if (or chat (assoc "chat.send" (gptel-canvas-actions app)))
                                               t :false))
                      (cons 'version (gptel-canvas-version app))))))
     ((not (equal (alist-get 'version data) (gptel-canvas-version app)))
      (if (equal method "poll") '((reload . t))
        (user-error "This version of the canvas has expired")))
     ((and (gptel-canvas-private app) (member method '("chooseChat" "chat" "patch")))
      (user-error "Unavailable in a private view"))
     ((member method '("chooseChat" "chat"))
      ;; Only the outer host can choose a destination.  It is never a
      ;; registered app action or part of the untrusted argument object.
      (unless gptel-canvas-chat-function (user-error "Chat unavailable"))
      (when gptel-canvas--calling (user-error "Another canvas action is in progress"))
      (let ((gptel-canvas--calling t))
        (funcall gptel-canvas-chat-function app method data)))
     ((equal method "call")
      (gptel-canvas--call app (alist-get 'name data) (alist-get 'args data)))
     ((equal method "patch")
      (unless (integerp (alist-get 'revision data)) (user-error "Missing revision"))
      (gptel-canvas-patch app (alist-get 'patch data) (alist-get 'revision data)))
     ((equal method "poll") (gptel-canvas--poll app data))
     ((equal method "result")
      (let ((req (car (gptel-canvas-requests app))))
        (unless (and req (equal (alist-get 'id data) (gptel-canvas--request-id req))
                     (stringp (alist-get 'client data))
                     (equal (alist-get 'client data) (gptel-canvas--request-delivered req)))
          (user-error "Unknown or expired action"))
        (when-let* ((failure (alist-get 'error data)))
          (unless (stringp failure) (user-error "Expected browser error text"))
          (gptel-canvas--record-error app (concat (gptel-canvas--request-action req)
                                                  " — " failure)))
        (gptel-canvas--finish app req (alist-get 'result data)
                              (alist-get 'error data))
        t))
     ((equal method "error")
      (gptel-canvas--record-error app (alist-get 'message data))
      t)
     (t (user-error "Unknown browser operation")))))

(defun gptel-canvas--save-id-p (id)
  "Whether ID names a persistable document, excluding host dashboards."
  (let ((case-fold-search nil))
    (and (stringp id) (string-match-p "\\`[a-f0-9]\\{24\\}\\'" id))))

(defun gptel-canvas--file (id)
  "Return a local save file for an opaque generated ID."
  (unless (and (gptel-canvas--save-id-p id) (not (file-remote-p gptel-canvas-directory)))
    (user-error "Invalid canvas save ID or directory"))
  (expand-file-name (concat id ".json") gptel-canvas-directory))

(defun gptel-canvas--write (file data &optional replace)
  "Write document DATA atomically to FILE, overwriting only with REPLACE."
  (let ((directory (file-name-directory file))
        (coding-system-for-write 'utf-8-unix))
    (make-directory directory t)
    (let ((temp (make-temp-file (expand-file-name ".canvas-" directory))))
      (unwind-protect
          (progn
            (write-region (json-serialize data) nil temp nil 'silent)
            (rename-file temp file replace))
        (when (file-exists-p temp) (delete-file temp))))))

(defun gptel-canvas--history-directory (id)
  "Return the local version directory for ID."
  (let ((directory (concat (file-name-sans-extension (gptel-canvas--file id)) ".versions")))
    (when (file-symlink-p directory) (user-error "Invalid canvas history directory"))
    directory))

(defun gptel-canvas-versions (id)
  "List saved version numbers for ID, most recent first."
  (let ((directory (gptel-canvas--history-directory id)))
    (when (file-directory-p directory)
      (sort (mapcar #'string-to-number
                    (directory-files directory nil "\\`[1-9][0-9]*\\.json\\'"))
            #'>))))

(defun gptel-canvas--version-file (id number)
  "Return the saved file for ID at version NUMBER."
  (unless (and (integerp number) (> number 0)) (user-error "Invalid canvas version"))
  (expand-file-name (format "%d.json" number) (gptel-canvas--history-directory id)))

(defun gptel-canvas--checkpoint (id data)
  "Preserve DATA as a new immutable version of ID if it changed."
  (let ((latest (car (gptel-canvas-versions id))))
    (unless (and latest (equal data (gptel-canvas--read id latest)))
      (gptel-canvas--write (gptel-canvas--version-file id (1+ (or latest 0))) data))))

(defun gptel-canvas--stamp (file)
  "Identify the last atomic publication of FILE."
  (when (file-symlink-p file) (user-error "Invalid canvas file"))
  (when-let* ((attrs (file-attributes file)))
    (list (file-attribute-inode-number attrs) (file-attribute-modification-time attrs)
          (file-attribute-size attrs))))

(defun gptel-canvas--persist (app html state &optional checkpoint)
  "Commit HTML and STATE for APP.  CHECKPOINT records a recoverable version.
For a source replacement or rollback, also preserve the last working state."
  (let* ((id (gptel-canvas-id app))
         (file (or (gptel-canvas-saved-file app) (gptel-canvas--file id)))
         (gptel-canvas-directory (file-name-directory file))
         (data (list (cons 'title (gptel-canvas-title app))
                     (cons 'html html) (cons 'state state))))
    (unless (equal (gptel-canvas-saved-stamp app) (gptel-canvas--stamp file))
      (user-error "Canvas changed on disk.  Reopen the saved app before editing"))
    (when (eq checkpoint 'replace)
      (gptel-canvas--checkpoint id (gptel-canvas--read id)))
    (when checkpoint (gptel-canvas--checkpoint id data))
    (gptel-canvas--write file data t)
    (setf (gptel-canvas-saved-file app) file
          (gptel-canvas-saved-stamp app) (gptel-canvas--stamp file))))

;;;###autoload
(defun gptel-canvas-save (app)
  "Save APP, checkpoint its source and state, and return its stable ID.
Further state changes update the working copy.  Extra grants, temporary
browser credentials and chat content are never part of a checkpoint."
  (interactive (list (gptel-canvas--choose
                      (lambda (app) (gptel-canvas--save-id-p (gptel-canvas-id app))))))
  (gptel-canvas--check app)
  (gptel-canvas--persist app (gptel-canvas-html app) (gptel-canvas-state app) t)
  (run-hook-with-args 'gptel-canvas-save-hook app)
  (when (called-interactively-p 'interactive)
    (message "Saved %s. Changes now save automatically" (gptel-canvas-title app)))
  (gptel-canvas-id app))

(defun gptel-canvas--read (id &optional number)
  "Read saved data for ID or its historical version NUMBER."
  (let ((file (if number (gptel-canvas--version-file id number)
                (gptel-canvas--file id))))
    (unless (and (file-regular-p file) (not (file-symlink-p file)))
      (user-error "No such saved canvas"))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents file))
      (let ((data (json-parse-buffer :object-type 'alist)))
        (unless (and (stringp (alist-get 'title data))
                     (<= 1 (length (alist-get 'title data)) 160)
                     (not (string-blank-p (alist-get 'title data)))
                     (assq 'state data) (gptel-canvas--object-p (alist-get 'state data))
                     (<= (string-bytes (json-serialize (alist-get 'state data)))
                         gptel-canvas--max-bytes))
          (user-error "Invalid canvas document"))
        (gptel-canvas--validate-html (alist-get 'html data))
        data))))

(defun gptel-canvas-saved ()
  "Return an alist of saved canvas IDs and their titles."
  (when (and (not (file-remote-p gptel-canvas-directory))
             (file-directory-p gptel-canvas-directory))
    (delq nil
          (mapcar (lambda (file)
                    (let ((id (file-name-base file)))
                      (ignore-errors
                        (cons id (alist-get 'title (gptel-canvas--read id))))))
                  (directory-files gptel-canvas-directory nil "\\.json\\'")))))

(defun gptel-canvas-restore (id owner actions)
  "Restore ID for OWNER with freshly authorized ACTIONS."
  (let* ((file (gptel-canvas--file id))
         (stamp (gptel-canvas--stamp file))
         (data (gptel-canvas--read id))
         (app (gptel-canvas-create :id id :owner owner :actions actions
                                   :title (alist-get 'title data)
                                   :html (alist-get 'html data))))
    ;; Replaying the whole snapshot as a patch reverses key order, creating
    ;; spurious checkpoints even if the user saves without editing.
    (setf (gptel-canvas-state app) (alist-get 'state data)
          (gptel-canvas-revision app) (if (gptel-canvas-state app) 1 0)
          (gptel-canvas-saved-file app) file
          (gptel-canvas-saved-stamp app) stamp)
    (run-hook-with-args 'gptel-canvas-save-hook app)
    app))

(defun gptel-canvas--choose-saved (&optional attached)
  "Read a saved ID, marking ATTACHED session references."
  (let ((choices
         (mapcar (lambda (entry)
                   (let ((id (car entry)))
                     (cons (format "%s%s  [%s]%s"
                                   (if (member id attached) "This chat · " "")
                                   (cdr entry) id (if (gptel-canvas-get id) " · live" ""))
                           id)))
                 (gptel-canvas-saved))))
    (unless choices (user-error "No saved canvases"))
    (cdr (assoc (completing-read "Saved canvas: " choices nil t) choices))))

(defun gptel-canvas--saved-app (id)
  "Find live app ID, rejecting collisions with a different library or app."
  (let ((app (gptel-canvas-get id)))
    (when (and app (not (equal (gptel-canvas--file id) (gptel-canvas-saved-file app))))
      (user-error "A different live canvas uses that ID"))
    app))

;;;###autoload
(defun gptel-canvas-open-saved (id)
  "Run a saved canvas by ID without starting a chat.
If already active, show the existing live app."
  (interactive (list (gptel-canvas--choose-saved)))
  (gptel-canvas-open (or (gptel-canvas--saved-app id) (gptel-canvas-restore id nil nil))))

(defun gptel-canvas--choose-version (id prompt)
  "Read a saved version of ID by date and size using PROMPT."
  (let ((choices
          (mapcar (lambda (number)
                    (let ((attrs (file-attributes (gptel-canvas--version-file id number))))
                      (cons (format "v%d · %s · %s" number
                                    (format-time-string "%F %T" (file-attribute-modification-time attrs))
                                    (file-size-human-readable (file-attribute-size attrs)))
                            number)))
                  (gptel-canvas-versions id))))
    (unless choices (user-error "No versions yet.  Use gptel-canvas-save first"))
    (cdr (assoc (completing-read prompt choices nil t) choices))))

;;;###autoload
(defun gptel-canvas-history (id number)
  "Inspect saved canvas ID at version NUMBER without executing its code."
  (interactive
   (let ((id (gptel-canvas--choose-saved)))
     (list id (gptel-canvas--choose-version id "Inspect version: "))))
  (let* ((data (gptel-canvas--read id number))
         (buffer (get-buffer-create (format "*Canvas %s v%d*" id number))))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize (format "%s · v%d" (alist-get 'title data) number) 'face 'bold)
                "\nUse M-x gptel-canvas-revert on the open app to restore this version.\n\n"
                (propertize "Shared data\n" 'face 'bold))
        (json-insert (alist-get 'state data))
        (insert (propertize "\n\nSource\n" 'face 'bold)
                (alist-get 'html data))
        (goto-char (point-min))
        (set-buffer-modified-p nil)))
    (pop-to-buffer buffer)))

;;;###autoload
(defun gptel-canvas-revert (app number)
  "Restore APP's source and state from version NUMBER, preserving current work."
  (interactive
   (let* ((app (gptel-canvas--choose #'gptel-canvas-saved-file))
          (gptel-canvas-directory (file-name-directory (gptel-canvas-saved-file app))))
     (list app (gptel-canvas--choose-version (gptel-canvas-id app) "Restore version: "))))
  (gptel-canvas--check app)
  (unless (gptel-canvas-saved-file app) (user-error "Save this canvas first"))
  (let* ((gptel-canvas-directory (file-name-directory (gptel-canvas-saved-file app)))
         (data (gptel-canvas--read (gptel-canvas-id app) number))
         (html (alist-get 'html data))
         (state (alist-get 'state data)))
    (gptel-canvas--persist app html state 'replace)
    (setf (gptel-canvas-html app) html (gptel-canvas-state app) state)
    (cl-incf (gptel-canvas-revision app))
    (cl-incf (gptel-canvas-version app))
    (gptel-canvas--reset app)
    (message "Restored %s v%d. Previous work retained" (gptel-canvas-title app) number)))

(provide 'gptel-canvas)
;;; gptel-canvas.el ends here
