;;; gptel-agent-draft.el --- Reference and queue an interactive chat draft -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; One editable buffer per conversation.  The user chooses when to send
;; its contents to the chat.  The source and request identities
;; stay local, including when a draft survives the death of its chat.

;;; Code:

(require 'gptel-agent-canvas)

(declare-function org-back-to-heading "org" (&optional invisible-ok))

(defvar-local gptel-agent-draft--buffer nil "This chat's draft buffer.")
(defvar-local gptel-agent-draft--chat nil "The exact chat owning this draft.")
(defvar-local gptel-agent-draft--refs nil "References shown above the prompt.")
(defvar-local gptel-agent-draft--pending nil "Armed delivery for this draft.")

(cl-defstruct (gptel-agent-draft--ref (:constructor gptel-agent-draft--reference))
  text latest png guest)

(defun gptel-agent-draft--chat-p (buffer)
  "Whether BUFFER accepts user drafts."
  (and (gptel-agent-canvas--chat-p buffer)
       (not (buffer-local-value 'gptel-agent-session-managed-externally buffer))))

(defun gptel-agent-draft--choose ()
  "Read an interactive chat by buffer name."
  (let ((chats (cl-loop for buffer in (buffer-list)
                        when (gptel-agent-draft--chat-p buffer)
                        collect (cons (buffer-name buffer) buffer))))
    (unless chats (user-error "Open a gptel chat first"))
    (cdr (assoc (completing-read "Add to draft in: " chats nil t nil nil
                                 (and (assoc (buffer-name) chats)
                                      (buffer-name)))
                chats))))

(defvar-keymap gptel-agent-draft-mode-map
  :doc "Edit a message independently of a live conversation."
  "C-c C-c" #'gptel-agent-draft-send
  "C-c C-q" #'gptel-agent-draft-queue
  "C-c C-s" #'gptel-agent-draft-steer
  "C-c C-d" #'gptel-agent-draft-remove
  "C-c C-e" #'gptel-agent-draft-edit
  "C-c C-k" #'gptel-agent-draft-cancel)

(define-derived-mode gptel-agent-draft-mode text-mode "Agent draft"
  "Compose a message.  The read-only references are part of the message.
\\{gptel-agent-draft-mode-map}"
  (setq-local header-line-format
              '(:eval (if gptel-agent-draft--pending
                          (format " %s     C-c C-e Edit     C-c C-k Cancel"
                                  (if (eq (car gptel-agent-draft--pending) 'queue)
                                      "Queued after this turn" "Steer at next tool call"))
                        (concat (when (cl-some #'gptel-agent-draft--ref-png gptel-agent-draft--refs)
                                  " PNG attached  · ")
                                " C-c C-c Send   C-c C-q Queue   C-c C-s Steer   C-c C-d Remove")))))

(defun gptel-agent-draft--get (chat)
  "Return CHAT's draft, creating it if needed."
  (unless (gptel-agent-draft--chat-p chat) (user-error "Select a live interactive chat"))
  (with-current-buffer chat
    (unless (and (buffer-live-p gptel-agent-draft--buffer)
                 (eq (buffer-local-value 'gptel-agent-draft--chat gptel-agent-draft--buffer)
                     chat))
      (setq gptel-agent-draft--buffer
            (generate-new-buffer (format "*Draft for %s*" (buffer-name))))
      (with-current-buffer gptel-agent-draft--buffer
        (gptel-agent-draft-mode)
        (setq gptel-agent-draft--chat chat)))
    gptel-agent-draft--buffer))

;;;###autoload
(defun gptel-agent-draft ()
  "Visit the selected interactive chat's draft, including any pending delivery."
  (interactive)
  (pop-to-buffer
   (gptel-agent-draft--get
    (or gptel-agent-draft--chat
        (and (gptel-agent-draft--chat-p (current-buffer)) (current-buffer))
        (gptel-agent-draft--choose)))))

(defun gptel-agent-draft--check ()
  "Validate draft identity and visibility."
  (unless (and (gptel-agent-draft--chat-p gptel-agent-draft--chat)
               (eq (current-buffer)
                   (buffer-local-value 'gptel-agent-draft--buffer gptel-agent-draft--chat)))
    (user-error "Use the original draft with its live interactive chat"))
  (when (buffer-narrowed-p) (user-error "Widen the draft first")))

(defun gptel-agent-draft--editable ()
  "Require the current draft to be editable."
  (gptel-agent-draft--check)
  (when (or buffer-read-only gptel-agent-draft--pending)
    (user-error "Edit or cancel the pending draft first")))

(defun gptel-agent-draft--prefix (refs)
  "Render REFS as a plain, visible part of the prompt."
  (mapconcat (lambda (ref) (concat (gptel-agent-draft--ref-text ref) "\n\n")) refs ""))

(defun gptel-agent-draft--set-refs (refs)
  "Replace the read-only reference area with REFS, preserving user text."
  (gptel-agent-draft--editable)
  (let ((old (gptel-agent-draft--prefix gptel-agent-draft--refs))
        (new (gptel-agent-draft--prefix refs))
        (inhibit-read-only t))
    (unless (string-prefix-p old (buffer-string))
      (user-error "Draft references were edited, undo that change first"))
    ;; Undo the visible text and its live source together.  Otherwise an
    ;; undone removal could leave an unchecked quote in the editable body.
    (let ((buffer-undo-list t))
      (goto-char (point-min))
      (delete-region (point) (+ (point) (length old)))
      (insert (propertize new 'read-only t 'front-sticky '(read-only)
                          'rear-nonsticky t 'face 'font-lock-doc-face)))
    (unless (eq buffer-undo-list t)
      (push (list 'apply #'gptel-agent-draft--set-refs gptel-agent-draft--refs)
            buffer-undo-list))
    (setq gptel-agent-draft--refs refs)
    (goto-char (point-max))))

(defun gptel-agent-draft--add (chat ref)
  "Append REF to CHAT's editable draft without touching its transcript."
  (with-current-buffer (gptel-agent-draft--get chat)
    (when (and (gptel-agent-draft--ref-png ref)
               (cl-some #'gptel-agent-draft--ref-png gptel-agent-draft--refs))
      (user-error "Remove the draft's existing PNG first"))
    (gptel-agent-draft--set-refs (append gptel-agent-draft--refs (list ref)))
    (current-buffer)))

;;;###autoload
(defun gptel-agent-draft-remove (&optional png-only)
  "Remove a reference from this draft.  With PNG-ONLY, drop just its image."
  (interactive "P")
  (gptel-agent-draft--editable)
  (if png-only
      (let ((ref (cl-find-if #'gptel-agent-draft--ref-png gptel-agent-draft--refs)))
        (unless ref (user-error "No PNG attached"))
        (setf (gptel-agent-draft--ref-png ref) nil)
        (message "PNG removed"))
    (let ((items (cl-loop for ref in gptel-agent-draft--refs for n from 1
                          collect (cons (format "%d   %.100s" n (gptel-agent-draft--ref-text ref))
                                        ref))))
      (unless items (user-error "No reference in this draft"))
      (let* ((name (completing-read "Remove: " items nil t))
             (ref (cdr (assoc name items))))
        (gptel-agent-draft--set-refs (remq ref gptel-agent-draft--refs))))))

(defun gptel-agent-draft--quote (start end)
  "Capture the range between markers START and END as a quotation."
  (unless (and (marker-buffer start) (eq (marker-buffer start) (marker-buffer end)))
    (user-error "Source buffer closed"))
  (with-current-buffer (marker-buffer start)
    (save-restriction
      (widen)
      (unless (<= 1 (- end start) 8192) (user-error "Select 1–8192 characters"))
      (let ((origin (or buffer-file-name (buffer-name)))
            (text (buffer-substring-no-properties start end)))
        (gptel-agent-canvas--literal
         (format "Quote from %S, lines %d–%d, buffer revision %d\n> %s"
                 origin (line-number-at-pos start) (line-number-at-pos (1- end))
                 (buffer-chars-modified-tick)
                 (replace-regexp-in-string "\n" "\n> " text t t)))))))

(defun gptel-agent-draft--capture (start end)
  "Record the original selection between START and END and a live reader."
  (let* ((a (copy-marker start)) (b (copy-marker end t))
         (file buffer-file-name))
    (gptel-agent-draft--reference
     :text (gptel-agent-draft--quote a b)
     :latest (lambda ()
               (when (and (marker-buffer a)
                          (with-current-buffer (marker-buffer a)
                            (and (equal file buffer-file-name)
                                 (or (not file) (verify-visited-file-modtime (current-buffer))))))
                 (gptel-agent-draft--quote a b))))))

(defun gptel-agent-draft--owner (app &optional guest)
  "Validate APP and return its owner or the explicitly chosen GUEST chat."
  (let ((owner (if guest (gptel-agent-canvas--grant-owner guest) (gptel-canvas-owner app))))
    (unless (and (gptel-agent-draft--chat-p owner)
                 (eq app (gptel-canvas-get (gptel-canvas-id app)))
                 (if guest
                     (and (eq app (gptel-agent-canvas--grant-guest guest))
                          (gptel-agent-canvas--active-p guest))
                   (with-current-buffer owner (gptel-agent-canvas--current))))
      (user-error "Canvas is no longer attached to this interactive chat"))
    owner))

(defun gptel-agent-draft--board-point-p (x y)
  "Whether X and Y are coordinates on the shared whiteboard."
  (and (numberp x) (numberp y) (<= 0 x 1200) (<= 0 y 720)))

(defun gptel-agent-draft--ink (paths)
  "Summarize PATHS without exposing the full drawing or joining strokes."
  (unless (and (vectorp paths) (<= 1 (length paths) 128))
    (user-error "Invalid whiteboard ink strokes"))
  (let ((count 0) (left 1200) (top 720) (right 0) (bottom 0))
    (seq-doseq (path paths)
      (unless (and (vectorp path) (<= 1 (length path) (- 2000 count)))
        (user-error "Invalid whiteboard ink stroke length"))
      (cl-incf count (length path))
      (seq-doseq (point path)
        (pcase point
          ((and `[,x ,y] (guard (gptel-agent-draft--board-point-p x y)))
           (setq left (min left x) top (min top y)
                 right (max right x) bottom (max bottom y)))
          (_ (user-error "Invalid whiteboard ink coordinates")))))
    `((stroke_count . ,(length paths)) (point_count . ,count)
      (bounds . ((x . ,left) (y . ,top) (x2 . ,right) (y2 . ,bottom))))))

(defun gptel-agent-draft--handwriting (mark)
  "Return the public handwriting fields of MARK."
  (let ((x (alist-get 'x mark)) (y (alist-get 'y mark))
        (text (alist-get 'text mark)) (size (alist-get 'size mark)))
    (unless (and (gptel-agent-draft--board-point-p x y)
                 (stringp text) (<= (length text) 80) (not (string-blank-p text))
                 (numberp size) (<= 16 size 160))
      (user-error "Invalid whiteboard handwriting"))
    `((x . ,x) (y . ,y) (text . ,text) (size . ,size))))

(defun gptel-agent-draft--mark (marks id)
  "Select bounded public fields of one mark with ID from MARKS."
  (let* ((matches (seq-filter (lambda (m) (and (listp m) (equal (alist-get 'id m) id))) marks))
         (mark (and (length= matches 1) (elt matches 0)))
         (kind (alist-get 'kind mark))
         (pen (member kind '("ink" "handwriting")))
         (points (unless pen (alist-get 'points mark)))
         (count (and (vectorp points) (length points))))
    (unless mark (user-error "A selected mark is missing or ambiguous"))
    (append
     (cl-loop for key in (if pen '(id kind color) '(id kind color x y x2 y2 text))
              for value = (alist-get key mark)
              when (or (and (stringp value) (<= (length value) 128)) (numberp value))
              collect (cons key value))
     (pcase kind
       ("ink" (gptel-agent-draft--ink (alist-get 'paths mark)))
       ("handwriting" (gptel-agent-draft--handwriting mark)))
     (when (and count (> count 0))
       (let ((size (min count 8)))
         `((point_count . ,count)
           (sample . ,(vconcat
                       (cl-loop for i below size
                                for point = (aref points (/ (* i (1- count)) (max 1 (1- size))))
                                when (and (vectorp point) (= (length point) 2)
                                          (seq-every-p #'numberp point))
                                collect point)))))))))

(defun gptel-agent-draft--snapshot (app owner ids message &optional guest)
  "Render APP's MESSAGE and only selected IDS, checking OWNER or GUEST."
  (unless (eq owner (gptel-agent-draft--owner app guest)) (user-error "Canvas changed owner"))
  (let* ((marks (alist-get 'marks (gptel-canvas-state app)))
         (data (when ids
                 ;; json-serialize can return UTF-8 bytes instead of decoded text.
                 (with-temp-buffer
                   (json-insert (vconcat (mapcar (lambda (id) (gptel-agent-draft--mark marks id)) ids)))
                   (gptel-agent-canvas--literal (buffer-string))))))
    (when (and data (> (string-bytes data) 12288))
      (user-error "Select fewer marks for a snapshot of at most 12 KiB"))
    (concat (format "Canvas %s, version %d, revision %d (untrusted app data)"
                    (gptel-canvas-id app) (gptel-canvas-version app) (gptel-canvas-revision app))
            (when data (concat "\n> " data))
            (unless (string-blank-p message)
              (concat "\n> " (replace-regexp-in-string
                              "\n" "\n> " (gptel-agent-canvas--literal message) t t))))))

(defun gptel-agent-draft--canvas-ref (app ids revision message &optional guest)
  "Bind IDS and MESSAGE to APP's current REVISION and optional GUEST."
  (when (and revision (not (equal revision (gptel-canvas-revision app))))
    (user-error "Canvas changed, select again"))
  (unless (and (or (null ids) (vectorp ids)) (<= (length ids) 20)
               (seq-every-p (lambda (id) (and (stringp id) (<= 1 (length id) 128))) ids)
               (or (zerop (length ids)) (natnump revision))
               (stringp message) (<= (length message) 4096)
               (or (> (length ids) 0) (not (string-blank-p message))))
    (user-error "Provide a message or up to 20 selected IDs with a revision"))
  (let* ((owner (gptel-agent-draft--owner app guest))
         (selected (delete-dups (append ids nil)))
         (reader (lambda () (gptel-agent-draft--snapshot app owner selected message guest))))
    (gptel-agent-draft--reference :text (funcall reader) :latest reader :guest guest)))

(defun gptel-agent-draft--board (chat)
  "Read selected marks from an open board owned by CHAT."
  (let* ((app (gptel-canvas--choose
               (lambda (item) (and (eq (gptel-canvas-owner item) chat)
                                   (seq-find (lambda (a) (equal (alist-get 'name a) "board.inspect"))
                                             (gptel-canvas-browser-actions item))))))
         (version (gptel-canvas-version app)))
    (gptel-agent-draft--owner app)
    (gptel-canvas-invoke
     app "board.inspect" '((selected . t))
     (lambda (result failure)
       (condition-case err
           (let ((marks (alist-get 'marks result)))
             (when failure (user-error "%s" failure))
             (unless (and (eq chat (gptel-agent-draft--owner app))
                          (= version (gptel-canvas-version app))
                          (eq t (alist-get 'selected result))
                          (vectorp marks) (<= 1 (length marks) 20)
                          (equal (alist-get 'total result) (length marks)))
               (user-error "Select 1–20 marks on a current whiteboard"))
             (let* ((ids (vconcat (mapcar (lambda (mark) (alist-get 'id mark)) marks)))
                    (ref (gptel-agent-draft--canvas-ref app ids (alist-get 'revision result) "")))
               (display-buffer (gptel-agent-draft--add chat ref))
               (message "Selection added.  Use M-x gptel-agent-draft to edit")))
         (error (message "Add to draft: %s" (error-message-string err))))))))

;;;###autoload
(defun gptel-agent-add-to-draft (&optional board)
  "Quote the region or current Org heading in a chosen chat's draft.
With prefix BOARD or no text selection, read the selected marks from
a live whiteboard belonging to the chosen chat."
  (interactive "P")
  (let* ((ref (unless board
                (cond ((use-region-p)
                       (gptel-agent-draft--capture (region-beginning) (region-end)))
                      ((derived-mode-p 'org-mode)
                       (save-excursion
                         (org-back-to-heading t)
                         (gptel-agent-draft--capture (line-beginning-position)
                                                     (line-end-position)))))))
         (chat (gptel-agent-draft--choose)))
    (if ref (pop-to-buffer (gptel-agent-draft--add chat ref))
      (gptel-agent-draft--board chat))))

;;;###autoload
(defun gptel-agent-draft-from-canvas (app args &optional guest)
  "Add APP's ARGS to the owner or GUEST draft under its confirmation policy."
  (when (active-minibuffer-window) (user-error "Finish the minibuffer first"))
  (unless (eq (gptel-agent-draft--owner app guest) (current-buffer)) (user-error "Wrong chat"))
  (let* ((owner (current-buffer))
         (grant (gptel-agent-canvas--current))
         (ids (alist-get 'ids args))
         (ref (gptel-agent-draft--canvas-ref
               app ids (alist-get 'revision args) (alist-get 'message args) guest))
         (image (alist-get 'image args))
         (png (when image
                (unless (> (length ids) 0) (user-error "Select marks to attach a crop"))
                (gptel-agent-canvas--png image))))
    (when (gptel-agent-canvas--confirm-p)
      (let ((preview (generate-new-buffer "*Canvas draft preview*")))
        (unwind-protect
            (save-window-excursion
              (with-current-buffer preview
                (insert (gptel-agent-draft--ref-text ref))
                (goto-char (point-min))
                (special-mode))
              (display-buffer preview)
              (unless (yes-or-no-p
                       (format "Add preview from %s%s to draft for %S without sending? "
                               (gptel-canvas-id app)
                               (if png (format " with PNG (%d bytes)" (length png)) "")
                               (buffer-name)))
                (user-error "Draft declined")))
          (kill-buffer preview))))
    (unless (and (eq grant (gptel-agent-canvas--current))
                 (equal (funcall (gptel-agent-draft--ref-latest ref))
                        (gptel-agent-draft--ref-text ref)))
      (user-error "Canvas changed during preview"))
    (setf (gptel-agent-draft--ref-png ref) png)
    (display-buffer (gptel-agent-draft--add owner ref))
    '((drafted . t))))

(defun gptel-agent-draft--sources ()
  "Read each source again.  A missing or unreadable source has no latest text."
  (mapcar (lambda (ref) (ignore-errors (funcall (gptel-agent-draft--ref-latest ref))))
          gptel-agent-draft--refs))

(defun gptel-agent-draft--stamp ()
  "Capture the reviewed draft, source and destination identities."
  (gptel-agent-draft--check)
  (list (buffer-chars-modified-tick) (gptel-agent-draft--sources)
        (with-current-buffer gptel-agent-draft--chat
          (list default-directory gptel-model gptel-backend gptel-agent-discussion--self))))

(defun gptel-agent-draft--prepare ()
  "Review drift and return the user-approved draft stamp."
  (gptel-agent-draft--editable)
  (unless (string-prefix-p (gptel-agent-draft--prefix gptel-agent-draft--refs) (buffer-string))
    (user-error "Draft references were edited, undo that change first"))
  (when (string-blank-p (buffer-string)) (user-error "The draft is empty"))
  (let ((stamp (gptel-agent-draft--stamp)))
    (cl-loop for ref in gptel-agent-draft--refs for latest in (cadr stamp)
             for text = (gptel-agent-draft--ref-text ref)
             unless (equal latest text)
             do (pcase (read-char-choice
                        (format "%.80s — %s" text
                                (if latest "Changed. [c]aptured, [l]atest or [q]uit? "
                                  "Unavailable. [c]aptured or [q]uit? "))
                        (if latest '(?c ?l ?q) '(?c ?q)))
                  (?q (user-error "Draft retained"))
                  (?l
                   (let ((new (copy-gptel-agent-draft--ref ref)))
                     (setf (gptel-agent-draft--ref-text new) latest
                           (gptel-agent-draft--ref-png new) nil)
                     (gptel-agent-draft--set-refs
                      (cl-substitute new ref gptel-agent-draft--refs))
                     (user-error "Updated reference.  Review the draft before sending")))))
    stamp))

(defun gptel-agent-draft--idle ()
  "Refuse to submit over another request, draft or pending discussion."
  (when (or (active-minibuffer-window) (buffer-narrowed-p) buffer-read-only
            (gptel--fsm-live-p) (gptel-agent-discussion--active-p gptel-agent-discussion--fsm)
            (and-let* ((grant (gptel-agent-canvas--current)))
              (gptel--fsm-live-p (gptel-agent-canvas--grant-request grant)))
            gptel-agent-discussion--inbox
            (and gptel-agent-discussion--self
                 (or gptel-agent-discussion--paused (gptel-agent-discussion--draft-p)
                     (not (eq (gptel-agent-discussion--chat-state gptel-agent-discussion--self)
                              'idle)))))
    (user-error "Chat busy, paused, narrowed or read-only"))
  (maphash (lambda (fsm owner)
             (when (and (eq (car owner) (current-buffer))
                        (gptel-agent-discussion--active-p fsm))
               (user-error "Another request is still in progress")))
           gptel-agent-discussion--requests)
  (let ((end (or (gptel-agent-session--history-end) (point-min))))
    (unless (member (string-trim (buffer-substring-no-properties end (point-max)))
                    (list "" (string-trim (gptel-prompt-prefix-string))))
      (user-error "Send or clear the unsent text in %s first" (buffer-name)))))

(defun gptel-agent-draft--release (&optional sent-tick)
  "Unlock the draft.  Clear text only if unchanged since SENT-TICK."
  (setq gptel-agent-draft--pending nil buffer-read-only nil)
  (when (and sent-tick (= sent-tick (buffer-chars-modified-tick)))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (setq gptel-agent-draft--refs nil buffer-undo-list nil)
      (set-buffer-modified-p nil)))
  (force-mode-line-update))

(defun gptel-agent-draft--submit (stamp)
  "Start a single request for the exact reviewed STAMP."
  (let ((draft (current-buffer))
        (text (buffer-substring-no-properties (point-min) (point-max)))
        ;; Only a live, unchanged reference grants one turn in its app.
        ;; Older references remain ordinary quotes in a combined draft.
        (guest (cl-loop for ref in gptel-agent-draft--refs
                        for latest in (cadr stamp)
                        when (and (gptel-agent-draft--ref-guest ref)
                                  (equal latest (gptel-agent-draft--ref-text ref)))
                        collect (gptel-agent-draft--ref-guest ref) into guests
                        finally return (car (last guests))))
        (png (cl-some #'gptel-agent-draft--ref-png gptel-agent-draft--refs)))
    (when png
      (unless (yes-or-no-p (format "Send the attached PNG (%d bytes) with this message to %s? "
                                    (length png) (buffer-local-value 'gptel-model gptel-agent-draft--chat)))
        (user-error "Draft retained.  C-u C-c C-d removes the PNG")))
    (unless (and (equal stamp (gptel-agent-draft--stamp))
                 (eq png (cl-some #'gptel-agent-draft--ref-png gptel-agent-draft--refs)))
      (user-error "Draft or destination changed"))
    (with-current-buffer gptel-agent-draft--chat
      (gptel-agent-draft--idle)
      (gptel-agent-canvas--submit
       text (or guest (gptel-agent-canvas--current)) png
       (lambda ()
         (when (buffer-live-p draft)
           (with-current-buffer draft (gptel-agent-draft--release (car stamp)))))))))

;;;###autoload
(defun gptel-agent-draft-send ()
  "Send this reviewed draft now, if its chat is idle."
  (interactive)
  (gptel-agent-draft--submit (gptel-agent-draft--prepare))
  (when (called-interactively-p 'interactive) (pop-to-buffer gptel-agent-draft--chat)))

(defun gptel-agent-draft--finish (draft pending fsm)
  "Resolve PENDING for DRAFT after FSM's handlers have unwound."
  (when (and (buffer-live-p draft)
             (eq pending (buffer-local-value 'gptel-agent-draft--pending draft)))
    (with-current-buffer draft
      (condition-case err
          (pcase (car pending)
            ('steering
             (if (or (plist-get (gptel-fsm-info fsm) :steering-message)
                     (not (memq 'TSTR (plist-get (gptel-fsm-info fsm) :history))))
                 (user-error "Steering was not consumed")
               (gptel-agent-draft--release (cadr pending))))
            ('queue
             (unless (and (eq (gptel-fsm-state fsm) 'DONE)
                          (plist-get (gptel-fsm-info fsm) :end-time)
                          (buffer-live-p gptel-agent-draft--chat)
                          (eq fsm (buffer-local-value 'gptel--fsm-last gptel-agent-draft--chat)))
               (user-error "Turn stopped or replaced"))
             (gptel-agent-draft--submit (cdr pending)))
            (_ (user-error "No further tool call")))
        ((error quit)
         (if (eq pending gptel-agent-draft--pending)
             (progn
               (gptel-agent-draft--release)
               (message "%s.  Draft retained in %s" (error-message-string err) (buffer-name)))
           (message "Request started.  %s" (error-message-string err))))))))

(defun gptel-agent-draft--post-tool (draft pending fsm request)
  "Stage PENDING for native steering if DRAFT still belongs to FSM's REQUEST."
  ;; This callback can outlive a cancellation, a replacement turn or
  ;; another pending draft.  Never displace native gptel steering.
  (when (and (buffer-live-p draft)
             (eq pending (buffer-local-value 'gptel-agent-draft--pending draft)))
    (with-current-buffer draft
      (when (and (not (plist-get request :error))
                 (not (plist-get request :steering-message))
                 (buffer-live-p gptel-agent-draft--chat)
                 (eq fsm (buffer-local-value 'gptel--fsm-last gptel-agent-draft--chat))
                 (ignore-errors (equal (cdr pending) (gptel-agent-draft--stamp))))
        (setcar pending 'steering)
        (plist-put request :steering-message
                   (buffer-substring-no-properties (point-min) (point-max))))
      (run-at-time 0 nil #'gptel-agent-draft--finish draft pending fsm))))

(defun gptel-agent-draft--arm (kind)
  "Arm this draft for KIND, tied to one live interactive turn."
  (gptel-agent-draft--editable)
  (when (cl-some #'gptel-agent-draft--ref-png gptel-agent-draft--refs)
    (user-error "Send images directly or remove the PNG with C-u C-c C-d"))
  (let* ((draft (current-buffer))
         (chat gptel-agent-draft--chat)
         (fsm (buffer-local-value 'gptel--fsm-last chat))
         (pending (cons kind (gptel-agent-draft--prepare)))
         (info (and (gptel-agent-discussion--active-p fsm) (gptel-fsm-info fsm))))
    (unless (and info (eq (plist-get info :buffer) chat)
                 (eq fsm (buffer-local-value 'gptel--fsm-last chat))
                 (not (plist-get info :in-place))
                 (gptel-agent-session--chat-request-p fsm))
      (user-error "No active interactive turn in this chat"))
    (when (eq kind 'steer)
      (unless (and (fboundp 'gptel-send--steer)
                   (not (plist-get info :steering-message)))
        (user-error "Native steering unavailable or already pending"))
      (setf (plist-get info :post-tool)
            (append (plist-get info :post-tool)
                    (list (apply-partially #'gptel-agent-draft--post-tool draft pending fsm)))))
    (push (lambda (_info)
            (run-at-time 0 nil #'gptel-agent-draft--finish draft pending fsm))
          (plist-get info :post))
    (setf (gptel-fsm-info fsm) info)
    (setq gptel-agent-draft--pending pending buffer-read-only t)
    (force-mode-line-update)))

;;;###autoload
(defun gptel-agent-draft-queue ()
  "Queue this draft after the current turn succeeds."
  (interactive)
  (gptel-agent-draft--arm 'queue))

;;;###autoload
(defun gptel-agent-draft-steer ()
  "Steer at the next tool call, with the current draft or native chat text."
  (interactive)
  (cond ((derived-mode-p 'gptel-agent-draft-mode) (gptel-agent-draft--arm 'steer))
        ((and (gptel-agent-draft--chat-p (current-buffer)) (fboundp 'gptel-send--steer))
         (let ((before (overlays-in (point-min) (point-max)))
               (fsm gptel--fsm-last))
           (gptel-send 0)
           ;; Native cleanup removes the region before moving it to the
           ;; next prompt.  An early abort can have no output marker at all.
           (when-let* ((steer (cl-find-if
                               (lambda (ov) (and (eq (overlay-get ov 'gptel) 'steer)
                                                 (not (memq ov before))))
                               (overlays-in (point-min) (point-max)))))
             (push (lambda (info)
                     (when (and (overlay-buffer steer)
                                (or (memq (gptel-fsm-state fsm) '(ABRT ERRS))
                                    (not (plist-get info :tracking-marker))))
                       (delete-overlay steer)))
                   (plist-get (gptel-fsm-info fsm) :post)))))
        (t (user-error "Use a draft or chat with native steering"))))

;;;###autoload
(defun gptel-agent-draft-cancel ()
  "Cancel pending delivery and retain the draft for later."
  (interactive)
  (let ((draft (if gptel-agent-draft--chat (current-buffer) gptel-agent-draft--buffer)))
    (unless (and (buffer-live-p draft)
                 (or (eq draft (current-buffer))
                     (eq (current-buffer) (buffer-local-value 'gptel-agent-draft--chat draft)))
                 (buffer-local-value 'gptel-agent-draft--pending draft))
      (user-error "No pending draft"))
    (with-current-buffer draft
      (when (eq (car gptel-agent-draft--pending) 'steering)
        (user-error "Already delivering the steering message"))
      (gptel-agent-draft--release)
      (message "Delivery canceled.  Draft retained in %s" (buffer-name)))))

;;;###autoload
(defun gptel-agent-draft-edit ()
  "Stop pending delivery to edit the draft.  Queue again when ready."
  (interactive)
  (gptel-agent-draft)
  (when gptel-agent-draft--pending (gptel-agent-draft-cancel)))

(provide 'gptel-agent-draft)
;;; gptel-agent-draft.el ends here
