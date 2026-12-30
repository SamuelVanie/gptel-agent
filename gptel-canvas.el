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

(defgroup gptel-canvas nil
  "Browser applications backed by Emacs."
  :group 'applications)

(defcustom gptel-canvas-directory (locate-user-emacs-file "gptel-canvas/")
  "Local directory for explicitly saved canvas documents and state."
  :type 'directory)

(defcustom gptel-canvas-display 'browser
  "Open apps in the default browser or in an Emacs WebKit buffer."
  :type '(choice (const browser) (const xwidget)))

(defconst gptel-canvas--host-file
  (expand-file-name "canvas/host.html"
                    (file-name-directory (or load-file-name buffer-file-name))))

(cl-defstruct (gptel-canvas (:constructor gptel-canvas--make))
  id title html owner actions extra secret state
  (revision 0) (version 1) browser-actions last-seen client errors requests)

(cl-defstruct (gptel-canvas--request (:constructor gptel-canvas--request-create))
  id action args callback delivered timer)

(defvar gptel-canvas--apps (make-hash-table :test #'equal))
(defvar gptel-canvas--sequence 0)
(defvar gptel-canvas--calling nil)
(defconst gptel-canvas--max-bytes (* 1024 1024))

(defun gptel-canvas-available-p ()
  "Check for the browser host and secure local session key support."
  (and (fboundp 'gnutls-hash-digest) (file-readable-p gptel-canvas--host-file)))

(defun gptel-canvas-get (id)
  "Return the active app with ID, or nil."
  (gethash id gptel-canvas--apps))

(defun gptel-canvas-list ()
  "Return all live apps in this Emacs session."
  (hash-table-values gptel-canvas--apps))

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

(cl-defun gptel-canvas-create (&key id title html owner actions state)
  "Create an independent app named TITLE with HTML, OWNER, ACTIONS and STATE.
ID defaults to a new opaque identifier.  ACTIONS maps string names to
trusted functions of (APP ARGS).  ARGS and STATE use JSON symbol alists."
  (unless (gptel-canvas-available-p)
    (user-error "Browser apps require GnuTLS and the bundled canvas/host.html"))
  (unless (and (stringp title) (not (string-blank-p title))
               (<= (length title) 160))
    (user-error "Provide a canvas title of 1–160 characters"))
  (gptel-canvas--validate-html html)
  (setq id (or id (substring (gptel-canvas-http-key) 0 24)))
  (unless (string-match-p "\\`[a-zA-Z0-9_-]\\{1,64\\}\\'" id)
    (user-error "Invalid canvas ID"))
  (when (gptel-canvas-get id)
    (user-error "Canvas %s is already open" id))
  (let ((app (gptel-canvas--make :id id :title title :owner owner
                                 :actions actions :html html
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
            (run-at-time 45 nil #'gptel-canvas--finish app request nil
                         "Browser timed out. Check state before retrying")))))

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
  (setf (gptel-canvas-extra app) nil
        (gptel-canvas-browser-actions app) nil
        (gptel-canvas-errors app) nil
        (gptel-canvas-client app) nil
        (gptel-canvas-last-seen app) nil)
  (dolist (req (copy-sequence (gptel-canvas-requests app)))
    (gptel-canvas--finish app req nil "Canvas closed or replaced")))

(defun gptel-canvas-update (app html)
  "Replace APP's HTML, preserving data but revoking added capabilities."
  (gptel-canvas--check app)
  (gptel-canvas--validate-html html)
  (setf (gptel-canvas-html app) html)
  (cl-incf (gptel-canvas-version app))
  (gptel-canvas--reset app)
  (gptel-canvas-describe app))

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

(defun gptel-canvas--choose ()
  "Read a live app using completion."
  (let ((items (mapcar (lambda (app)
                         (cons (format "%s  [%s]" (gptel-canvas-title app)
                                       (gptel-canvas-id app)) app))
                       (gptel-canvas-list))))
    (unless items (user-error "No open canvases"))
    (cdr (assoc (completing-read "Canvas: " items nil t) items))))

(defun gptel-canvas-url (app)
  "Start the listener if necessary and return APP's private browser URL."
  (gptel-canvas--check app)
  (format "%s/#%s.%s"
          (gptel-canvas-http-start gptel-canvas--host-file #'gptel-canvas--api)
          (gptel-canvas-id app) (gptel-canvas-secret app)))

;;;###autoload
(defun gptel-canvas-open (app)
  "Open APP in the user's browser."
  (interactive (list (gptel-canvas--choose)))
  (if (eq gptel-canvas-display 'xwidget)
      (progn
        (unless (and (display-graphic-p) (featurep 'xwidget-internal)
                     (require 'xwidget nil t))
          (user-error "WebKit unavailable here. Set gptel-canvas-display to browser"))
        (xwidget-webkit-browse-url (gptel-canvas-url app) t))
    (browse-url-default-browser (gptel-canvas-url app) t))
  (gptel-canvas-id app))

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
  "Close one app and revoke its browser connection."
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
      (setf (gptel-canvas-state app) state)
      (cl-incf (gptel-canvas-revision app)))
    (gptel-canvas--snapshot app)))

(defun gptel-canvas--online-p (app)
  "Check whether a browser has recently polled APP."
  (and (gptel-canvas-last-seen app)
       (< (- (float-time) (gptel-canvas-last-seen app)) 10)))

(defun gptel-canvas--actions (app)
  "Return all trusted Elisp actions of APP."
  (append (gptel-canvas-actions app) (gptel-canvas-extra app)))

(defun gptel-canvas-describe (app)
  "Return APP's data and callable operations without browser secrets."
  (gptel-canvas--check app)
  (append
   (list (cons 'id (gptel-canvas-id app))
         (cons 'title (gptel-canvas-title app))
         (cons 'version (gptel-canvas-version app))
         (cons 'online (or (gptel-canvas--online-p app) :false))
         (cons 'errors (vconcat (gptel-canvas-errors app)))
         (cons 'actions
               (vconcat
                (mapcar (lambda (action) (list (cons 'name (car action))
                                               '(kind . "emacs")))
                        (gptel-canvas--actions app))
                (and (gptel-canvas--online-p app) (gptel-canvas-browser-actions app)))))
   (gptel-canvas--snapshot app)))

(defun gptel-canvas--call (app name args)
  "Run the named Emacs action NAME with ARGS on APP."
  (gptel-canvas--check app)
  (let ((fn (cdr (assoc name (gptel-canvas--actions app)))))
    (unless fn (user-error "No such Emacs action: %s" name))
    (unless (gptel-canvas--object-p args) (user-error "Expected an argument object"))
    (when gptel-canvas--calling (user-error "Another canvas action is in progress"))
    (let ((gptel-canvas--calling t))
      (funcall fn app args))))

(defun gptel-canvas-invoke (app name args callback)
  "Call APP action NAME with ARGS, reporting (RESULT ERROR) to CALLBACK.
Local actions run in this Emacs.  Browser actions require an open tab.
Each browser request is dispatched at most once, even with multiple tabs."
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
                        :args args :callback callback)))
              (setf (gptel-canvas-requests app)
                    (nconc (gptel-canvas-requests app) (list req)))
              (gptel-canvas--arm app)
              (setq queued t))))
      ((error quit) (setq failure (error-message-string err))))
    (unless queued (funcall callback result failure))))

(defun gptel-canvas--poll (app data)
  "Check in a browser client for APP and return work for its DATA."
  (let ((case-fold-search nil)
        (client (alist-get 'client data))
        (actions (alist-get 'actions data)))
    (unless (and (stringp client) (<= 1 (length client) 80)
                 (vectorp actions) (<= (length actions) 128)
                 (seq-every-p
                  (lambda (item)
                    (let ((name (alist-get 'name item))
                          (description (alist-get 'description item)))
                      (and (stringp name) (<= 1 (length name) 100)
                           (not (string-match-p "\\`\\(?:runner\\|chat\\)\\." name))
                           (stringp description) (<= (length description) 1024))))
                  actions))
      (user-error "Invalid client or action descriptions"))
    (when (or (eq t (alist-get 'active data))
              (not (gptel-canvas--online-p app))
              (equal client (gptel-canvas-client app)))
      (setf (gptel-canvas-last-seen app) (float-time)
            (gptel-canvas-client app) client
            (gptel-canvas-browser-actions app) actions))
    (let ((req (car (gptel-canvas-requests app))))
      (append
       (unless (equal (alist-get 'revision data) (gptel-canvas-revision app))
         (gptel-canvas--snapshot app))
       (when (and req (not (gptel-canvas--request-delivered req))
                  (equal client (gptel-canvas-client app)))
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
      (append (gptel-canvas--snapshot app)
              (list (cons 'title (gptel-canvas-title app))
                    (cons 'html (gptel-canvas-html app))
                    (cons 'version (gptel-canvas-version app)))))
     ((not (equal (alist-get 'version data) (gptel-canvas-version app)))
      (if (equal method "poll") '((reload . t))
        (user-error "This version of the canvas has expired")))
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
        (gptel-canvas--finish app req (alist-get 'result data)
                              (alist-get 'error data))
        t))
     ((equal method "error")
      (let ((message (truncate-string-to-width (alist-get 'message data) 1000)))
        (setf (gptel-canvas-errors app)
              (seq-take (cons message (delete message (gptel-canvas-errors app))) 8))
        t))
     (t (user-error "Unknown browser operation")))))

(defun gptel-canvas--file (id)
  "Return a local save file for an opaque generated ID."
  (unless (and (stringp id) (string-match-p "\\`[a-f0-9]\\{24\\}\\'" id)
               (not (file-remote-p gptel-canvas-directory)))
    (user-error "Invalid canvas save ID or directory"))
  (expand-file-name (concat id ".json") gptel-canvas-directory))

(defun gptel-canvas-save (app)
  "Save APP's source and state only.  Return its stable save ID."
  (interactive (list (gptel-canvas--choose)))
  (gptel-canvas--check app)
  (let* ((id (gptel-canvas-id app))
         (file (gptel-canvas--file id))
         (coding-system-for-write 'utf-8-unix)
         (json (json-serialize
                (list (cons 'title (gptel-canvas-title app))
                      (cons 'html (gptel-canvas-html app))
                      (cons 'state (gptel-canvas-state app))))))
    (make-directory gptel-canvas-directory t)
    (let ((temp (make-temp-file (expand-file-name ".canvas-" gptel-canvas-directory))))
      (unwind-protect
          (progn
            (write-region json nil temp nil 'silent)
            (rename-file temp file t))
        (when (file-exists-p temp) (delete-file temp))))
    id))

(defun gptel-canvas--read (id)
  "Read explicitly saved data for ID."
  (let ((file (gptel-canvas--file id)))
    (unless (and (file-regular-p file) (not (file-symlink-p file)))
      (user-error "No such saved canvas"))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents file))
      (json-parse-buffer :object-type 'alist))))

(defun gptel-canvas-saved ()
  "Return an alist of saved canvas IDs and their titles."
  (when (file-directory-p gptel-canvas-directory)
    (delq nil
          (mapcar (lambda (file)
                    (let ((id (file-name-base file)))
                      (ignore-errors
                        (cons id (alist-get 'title (gptel-canvas--read id))))))
                  (directory-files gptel-canvas-directory nil "\\.json\\'")))))

(defun gptel-canvas-restore (id owner actions)
  "Restore ID for OWNER with freshly authorized ACTIONS."
  (let ((data (gptel-canvas--read id)))
    (gptel-canvas-create :id id :owner owner :actions actions
                         :title (alist-get 'title data)
                         :html (alist-get 'html data)
                         :state (alist-get 'state data))))

(provide 'gptel-canvas)
;;; gptel-canvas.el ends here
