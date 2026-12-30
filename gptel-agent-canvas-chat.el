;;; gptel-agent-canvas-chat.el --- Choose a chat from the Canvas host -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The trusted host remembers an opaque destination per view.  A different
;; chat can operate this app during one request without acquiring ownership,
;; access to its host actions or any tools on later turns.

;;; Code:

(require 'gptel-agent-canvas)

(declare-function gptel-agent-draft-from-canvas "gptel-agent-draft" (app args &optional guest))

(cl-defstruct (gptel-agent-canvas-chat--route (:constructor gptel-agent-canvas-chat--route))
  key version chat discussion directory)

(defun gptel-agent-canvas-chat--source-p (app)
  "Whether APP is a live chat app or a standalone Canvas document."
  (and (eq app (gptel-canvas-get (gptel-canvas-id app)))
       (if-let* ((owner (gptel-canvas-owner app)))
           (and (buffer-live-p owner)
                (assoc "chat.send" (gptel-canvas-actions app))
                (with-current-buffer owner (gptel-agent-canvas--current)))
         ;; A standalone document has no authority over Emacs.  Keep
         ;; isolated previews and native host dashboards out of this path.
         (and (not (gptel-canvas--actions app))
              (not (string-match-p "\\`\\(?:preview\\|org\\|runner\\)\\(?:-\\|\\'\\)"
                                   (gptel-canvas-id app)))))))

(defun gptel-agent-canvas-chat--eligible-p (chat)
  "Whether CHAT can accept a user-initiated Canvas request."
  (and (gptel-agent-canvas--chat-p chat)
       (with-current-buffer chat
         (and gptel-use-tools (gptel-agent--canvas-available-p)
              (not gptel-agent-session-managed-externally)
              (not (cl-find "Canvas" gptel-tools :key #'gptel-tool-name :test #'equal))))))

(defun gptel-agent-canvas-chat--valid-route-p (app route)
  "Check ROUTE for APP against the exact current discussion and source."
  (and route
       (eq (current-buffer) (gptel-agent-canvas-chat--route-chat route))
       (eq gptel-agent-discussion--self (gptel-agent-canvas-chat--route-discussion route))
       (equal default-directory (gptel-agent-canvas-chat--route-directory route))
       (= (gptel-canvas-version app) (gptel-agent-canvas-chat--route-version route))
       (eq route (and gptel-agent-canvas--routes (gethash app gptel-agent-canvas--routes)))
       (gptel-agent-canvas-chat--eligible-p (current-buffer))
       (gptel-agent-canvas-chat--source-p app)))

(defun gptel-agent-canvas-chat--live-p (grant)
  "Recheck the user-selected route of a one-turn GRANT."
  (gptel-agent-canvas-chat--valid-route-p
   (gptel-agent-canvas--grant-guest grant) (gptel-agent-canvas--grant-route grant)))

(defun gptel-agent-canvas-chat--destination (app chat)
  "Return a host-only label and destination key for APP in CHAT."
  (with-current-buffer chat
    (let ((key "owner"))
      (unless (eq chat (gptel-canvas-owner app))
        (unless gptel-agent-canvas--routes
          (setq gptel-agent-canvas--routes (make-hash-table :test #'eq :weakness 'key))
          (add-hook 'gptel-mode-hook #'gptel-agent-canvas--mode-changed nil t))
        (let ((route (gethash app gptel-agent-canvas--routes)))
          (unless (gptel-agent-canvas-chat--valid-route-p app route)
            (setq route (gptel-agent-canvas-chat--route
                         :key (gptel-canvas-http-key) :version (gptel-canvas-version app)
                         :chat chat :discussion gptel-agent-discussion--self
                         :directory (copy-sequence default-directory)))
            (puthash app route gptel-agent-canvas--routes))
          (setq key (gptel-agent-canvas-chat--route-key route))))
      `((target . ,key) (label . ,(substring-no-properties (buffer-name)))))))

(defun gptel-agent-canvas-chat--choose (app)
  "Let the user choose a live chat for APP without enumerating chats in HTML."
  (when (active-minibuffer-window) (user-error "Finish the minibuffer first"))
  (let* ((version (gptel-canvas-version app))
         (choices (cl-loop for chat in (buffer-list)
                           when (gptel-agent-canvas-chat--eligible-p chat)
                           collect (cons (buffer-name chat) chat)))
         (owner (gptel-canvas-owner app)))
    (unless choices (user-error "Open a gptel chat with tools and Canvas enabled first"))
    (let* ((name (completing-read "Use this canvas for requests in chat: " choices nil t
                                  nil nil (car (rassq owner choices))))
           (chat (cdr (assoc name choices))))
      (gptel-canvas--check-version app version)
      (unless (and (gptel-agent-canvas-chat--source-p app)
                   (gptel-agent-canvas-chat--eligible-p chat))
        (user-error "Canvas or chat changed, choose again"))
      (gptel-agent-canvas-chat--destination app chat))))

(defun gptel-agent-canvas-chat--guest (app target)
  "Mint a fresh request grant for APP using a previously chosen TARGET."
  (or (and (stringp target)
           (cl-loop for buffer in (buffer-list)
                    for routes = (buffer-local-value 'gptel-agent-canvas--routes buffer)
                    for route = (and routes (gethash app routes))
                    when (and route (equal target (gptel-agent-canvas-chat--route-key route))
                              (with-current-buffer buffer
                                (gptel-agent-canvas-chat--valid-route-p app route)))
                    return (gptel-agent-canvas--make
                            :owner buffer :guest app :route route
                            :discussion (gptel-agent-canvas-chat--route-discussion route)
                            :directory (gptel-agent-canvas-chat--route-directory route))))
      (user-error "Canvas destination expired. Choose a chat again")))

(defun gptel-agent-canvas--host-chat (app method data)
  "Handle a trusted host METHOD with DATA for APP, outside the sandbox."
  (let ((owner (gptel-canvas-owner app)))
    (if (not (and (or owner gptel-agent-canvas-enabled)
                  (gptel-agent-canvas-chat--source-p app)))
        (unless (equal method "load") (user-error "Chat unavailable for this app"))
      (pcase method
        ("load" (if owner (gptel-agent-canvas-chat--destination app owner)
                  (make-hash-table :test #'equal)))
        ("chooseChat" (gptel-agent-canvas-chat--choose app))
        ("chat"
         (let ((target (alist-get 'target data)) (name (alist-get 'name data))
               (args (alist-get 'args data)))
           (unless (and (member name '("chat.send" "chat.draft"))
                        (gptel-canvas--object-p args))
             (user-error "Invalid Canvas chat request"))
           (if (equal target "owner")
               (let ((handler (and owner (cdr (assoc name (gptel-canvas-actions app))))))
                 (unless handler (user-error "Choose a chat first"))
                 (funcall handler app args))
             (let ((grant (gptel-agent-canvas-chat--guest app target)))
               (with-current-buffer (gptel-agent-canvas--grant-owner grant)
                 (if (equal name "chat.send")
                     (gptel-agent-canvas--send grant app args)
                   (gptel-agent-draft-from-canvas app args grant)))))))))))

(provide 'gptel-agent-canvas-chat)
;;; gptel-agent-canvas-chat.el ends here
