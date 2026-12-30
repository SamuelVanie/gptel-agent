;;; gptel-canvas-edit.el --- Edit live Canvas documents in HTML mode -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The draft belongs to this editor, not to the app or a visiting file.
;; Preview runs an independent short-lived app.  Only Apply publishes HTML.

;;; Code:

(require 'gptel-canvas)
(require 'diff)
(require 'sgml-mode)

(defvar-local gptel-canvas-edit--app nil)
(defvar-local gptel-canvas-edit--version nil)
(defvar-local gptel-canvas-edit--base nil)
(defvar-local gptel-canvas-edit--preview nil)

(defun gptel-canvas-edit--editable-p (app)
  "Whether APP is a user document, excluding host dashboards and previews."
  (gptel-canvas--save-id-p (gptel-canvas-id app)))

(defun gptel-canvas-edit--current ()
  "Return this editor's live app or fail without discarding the draft."
  (unless gptel-canvas-edit--app (user-error "Use M-x gptel-canvas-edit-source"))
  (gptel-canvas--check gptel-canvas-edit--app)
  gptel-canvas-edit--app)

(defun gptel-canvas-edit--text ()
  "Read all draft HTML, even when narrowed."
  (save-restriction
    (widen)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun gptel-canvas-edit--close-preview ()
  "Revoke this editor's preview, if any."
  (when gptel-canvas-edit--preview
    (gptel-canvas-close gptel-canvas-edit--preview)
    (setq gptel-canvas-edit--preview nil)))

(defun gptel-canvas-edit-preview ()
  "Run the draft in a fresh Canvas with no data, actions or chat owner."
  (interactive)
  (let* ((app (gptel-canvas-edit--current))
         (title (gptel-canvas-title app))
         (preview (gptel-canvas-create
                   :id (concat "preview-" (substring (gptel-canvas-http-key) 0 24))
                   :title (concat "Preview · " (substring title 0 (min 140 (length title))))
                   :html (gptel-canvas-edit--text)))
         opened)
    (unwind-protect
        (progn
          (save-current-buffer (gptel-canvas-open preview))
          (gptel-canvas-edit--close-preview)
          (setq gptel-canvas-edit--preview preview
                opened (gptel-canvas-id preview)))
      (unless opened (gptel-canvas-close preview)))))

(defun gptel-canvas-edit-diff ()
  "Show the difference between the current live HTML and this draft."
  (interactive)
  (let* ((app (gptel-canvas-edit--current))
         (draft (current-buffer))
         (diff-entire-buffers t)
         (default-directory temporary-file-directory)
         (result (generate-new-buffer "*Canvas source diff*")))
    (with-temp-buffer
      (rename-buffer (format "Live Canvas v%d" (gptel-canvas-version app)) t)
      (insert (gptel-canvas-html app))
      (diff-no-select (current-buffer) draft '("-u") t result))
    (with-current-buffer result
      (setq-local revert-buffer-function nil)
      (goto-char (point-min)))
    (display-buffer result)
    result))

(defun gptel-canvas-edit--checkpoint (app)
  "Mark the editor as up to date with APP."
  (setq gptel-canvas-edit--version (gptel-canvas-version app)
        gptel-canvas-edit--base (gptel-canvas-html app)
        header-line-format
        (format " Canvas v%d    C-c C-d Diff    C-c C-p Preview    C-c C-c Apply    C-c C-r Revert"
                gptel-canvas-edit--version))
  (set-buffer-modified-p nil)
  (gptel-canvas-edit--close-preview))

(defun gptel-canvas-edit-apply ()
  "Publish this draft if the live app still has its original version.
Preserve current app data.  A source replacement revokes extra grants."
  (interactive)
  (let ((app (gptel-canvas-edit--current))
        (editor (current-buffer))
        (version gptel-canvas-edit--version)
        (html (gptel-canvas-edit--text)))
    (unless (= (gptel-canvas-version app) version)
      (user-error "Canvas source changed.  Diff with C-c C-d or reload with C-c C-r"))
    (unless (equal html (gptel-canvas-html app))
      (save-current-buffer
        (if (equal 2 (cdr (func-arity #'gptel-canvas-update)))
            ;; Earlier hosts accept two arguments.  The guard above still applies.
            (gptel-canvas-update app html)
          (gptel-canvas-update app html version)))
      ;; Resetting pending browser requests runs their callbacks synchronously.
      ;; Only acknowledge our exact publication in the original editor.
      (unless (and (eq editor (current-buffer))
                   (eq app (gptel-canvas-edit--current))
                   (equal version gptel-canvas-edit--version)
                   (= (1+ version) (gptel-canvas-version app))
                   (equal html (gptel-canvas-html app))
                   (equal html (gptel-canvas-edit--text)))
        (user-error "Canvas or draft changed during Apply.  Compare with C-c C-d")))
    (gptel-canvas-edit--checkpoint app)
    (message "Canvas v%d is up to date" gptel-canvas-edit--version)))

(defun gptel-canvas-edit-revert (&optional _ignore-auto no-confirm)
  "Reload the latest live HTML, preserving the local draft in undo.
Ask before replacing edits unless NO-CONFIRM is non-nil."
  (interactive)
  (let ((app (gptel-canvas-edit--current))
        (text (gptel-canvas-edit--text)))
    (unless (or no-confirm (equal text gptel-canvas-edit--base)
                (yes-or-no-p "Replace local edits with live Canvas source? "))
      (user-error "Kept local edits"))
    (unless (equal text (gptel-canvas-edit--text))
      (user-error "Draft changed during confirmation"))
    (gptel-canvas--check app)
    (widen)
    (unless (equal text (gptel-canvas-html app))
      (let ((pos (point)))
        (atomic-change-group
          (delete-region (point-min) (point-max))
          (insert (substring-no-properties (gptel-canvas-html app)))
          (goto-char pos))))
    (gptel-canvas-edit--checkpoint app)))

(defvar-keymap gptel-canvas-edit-mode-map
  :doc "Commands for a Canvas HTML draft."
  "C-c C-d" #'gptel-canvas-edit-diff
  "C-c C-p" #'gptel-canvas-edit-preview
  "C-c C-c" #'gptel-canvas-edit-apply
  "C-c C-r" #'gptel-canvas-edit-revert)

(define-minor-mode gptel-canvas-edit-mode
  "Local commands for the draft created by `gptel-canvas-edit-source'."
  :lighter " Canvas")

(defun gptel-canvas-edit--query-kill ()
  "Confirm discarding unpublished source edits."
  (or noninteractive (equal (gptel-canvas-edit--text) gptel-canvas-edit--base)
      (yes-or-no-p "Discard unpublished Canvas source edits? ")))

;;;###autoload
(defun gptel-canvas-edit-source (app)
  "Edit live document APP in an HTML buffer, reusing any existing draft.
Use C-c C-d for a diff, C-c C-p to preview, C-c C-c to apply, and
C-c C-r to discard edits and load the latest live source."
  (interactive (list (gptel-canvas--choose #'gptel-canvas-edit--editable-p)))
  (gptel-canvas--check app)
  (unless (gptel-canvas-edit--editable-p app)
    (user-error "Choose a generated app or whiteboard"))
  (let ((buffer
         (seq-find (lambda (buf)
                     (eq app (buffer-local-value 'gptel-canvas-edit--app buf)))
                   (buffer-list))))
    (unless buffer
      (setq buffer (generate-new-buffer (format "*Edit canvas · %s*" (gptel-canvas-title app))))
      (with-current-buffer buffer
        (html-mode)
        (insert (substring-no-properties (gptel-canvas-html app)))
        (goto-char (point-min))
        (setq-local gptel-canvas-edit--app app
                    revert-buffer-function #'gptel-canvas-edit-revert
                    buffer-undo-list nil)
        (gptel-canvas-edit--checkpoint app)
        (add-hook 'kill-buffer-query-functions #'gptel-canvas-edit--query-kill nil t)
        (add-hook 'kill-buffer-hook #'gptel-canvas-edit--close-preview nil t)
        (add-hook 'change-major-mode-hook #'gptel-canvas-edit--close-preview nil t)
        (gptel-canvas-edit-mode 1)))
    (pop-to-buffer buffer)
    buffer))

(provide 'gptel-canvas-edit)
;;; gptel-canvas-edit.el ends here
