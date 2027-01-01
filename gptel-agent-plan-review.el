;;; gptel-agent-plan-review.el --- Review a plan in its chat -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The marked response is authoritative.  One private view per buffer
;; holds an immutable projection plus review marks.  Only digests and
;; reviewed IDs enter that conversation's normal session checkpoint.

;;; Code:

(require 'gptel-agent-draft)
(require 'gptel-agent-plan-parse)
(require 'gptel-agent-plan-source)
(require 'project)

(defconst gptel-agent-plan--file
  (expand-file-name "canvas/plan-review.html"
                    (file-name-directory (or load-file-name buffer-file-name))))

(cl-defstruct gptel-agent-plan--view
  buffer discussion directory root start end region digest refs app)

(defvar-local gptel-agent-plan--active nil)

(defconst gptel-agent-plan--close-hooks
  '(kill-buffer-hook change-major-mode-hook gptel-mode-hook
    clone-buffer-hook clone-indirect-buffer-hook))

(defun gptel-agent-plan--root ()
  "Return a verified local project root, or nil for a text-only review."
  (ignore-errors
    (when-let* (((not (file-remote-p default-directory)))
                (project (project-current nil default-directory))
                (root (project-root project))
                ((not (file-remote-p root)))
                (dir (file-name-as-directory (file-truename root)))
                ((not (member dir (list "/" (file-truename "~/")))))
                ((string-prefix-p dir (file-truename default-directory))))
      dir)))

(defun gptel-agent-plan--unfinished-p (start end)
  "Whether START to END overlaps a pending, failed or interrupted reply."
  (or (and gptel-agent-discussion--interrupted
           (markerp gptel-agent-session--sent-end)
           (marker-buffer gptel-agent-session--sent-end)
           (>= end gptel-agent-session--sent-end))
      (cl-loop for fsm in (list gptel-agent-discussion--fsm gptel--fsm-last)
               thereis
               (and (gptel-fsm-p fsm) (not (eq (gptel-fsm-state fsm) 'DONE))
                    (let* ((info (gptel-fsm-info fsm))
                           (pos (plist-get info :position))
                           (last (plist-get info :tracking-marker)))
                      (and (eq (current-buffer) (if (markerp pos) (marker-buffer pos)
                                                  (plist-get info :buffer)))
                           (or (null pos) (< pos end))
                           (or (null last) (and (markerp last) (not (marker-buffer last)))
                               (< start last))))))))

(defun gptel-agent-plan--response ()
  "Return the response at point, otherwise the most recent finished plan."
  (let (fallback found)
    (catch 'selected
      (dolist (bounds (reverse (alist-get 'response (gptel--get-buffer-bounds))))
        (pcase-let ((`(,start ,end) bounds))
          ;; gptel can also tag the inside of a reasoning block as a response.
          (unless (string-match-p
                   (rx (or "#+begin_reasoning" "``` reasoning") (+ whitespace) string-end)
                   (buffer-substring-no-properties (max (point-min) (- start 48)) start))
            (cond
             ((gptel-agent-plan--unfinished-p start end)
              (when (<= start (point) end) (user-error "This response did not finish")))
             ((<= start (point) end) (setq found bounds) (throw 'selected t))
             ((and (not fallback)
                   (save-excursion
                     (goto-char start)
                     (re-search-forward
                      "^[ \t]*[#*]+[ \t]+[*]*\\(?:\\(?:Draft \\)?Plan[ \t]*:\\|S[0-9]+\\b\\)"
                      end t))
                   (> (length (alist-get 'steps (gptel-agent-plan-parse
                                                 (buffer-substring-no-properties start end)))) 0))
              (setq fallback bounds)))))))
    (or found fallback (user-error "Select plan text or move to a completed response"))))

(defun gptel-agent-plan--text (view)
  "Read VIEW's unchanged selection in the originating chat, or fail."
  (let ((start (gptel-agent-plan--view-start view))
        (end (gptel-agent-plan--view-end view)))
    (unless (and (eq (current-buffer) (gptel-agent-plan--view-buffer view))
                 (eq gptel-agent-discussion--self (gptel-agent-plan--view-discussion view))
                 (gptel-agent-draft--chat-p (current-buffer))
                 (equal default-directory (gptel-agent-plan--view-directory view))
                 (equal (gptel-agent-plan--root) (gptel-agent-plan--view-root view))
                 (< start end)
                 (or (gptel-agent-plan--view-region view)
                     (and (not (gptel-agent-plan--unfinished-p start end))
                          (not (text-property-not-all start end 'gptel 'response))
                          (or (= start (point-min))
                              (not (eq (get-text-property (1- start) 'gptel) 'response)))
                          (not (eq (get-text-property end 'gptel) 'response)))))
      (user-error "Plan location changed"))
    (let ((text (buffer-substring-no-properties start end)))
      (unless (equal (secure-hash 'sha256 text) (gptel-agent-plan--view-digest view))
        (user-error "Plan text changed"))
      text)))

(defun gptel-agent-plan--refs (view step)
  "Look up only the references registered for STEP in VIEW."
  (let ((refs (gptel-agent-plan--view-refs view)))
    (mapcar (lambda (item) (gethash (alist-get 'id item) refs))
            (append (alist-get 'todayRefs step) (alist-get 'relatedRefs step) nil))))

(defun gptel-agent-plan--stamp (refs)
  "Fingerprint REFS so changed files invalidate marks on reopening."
  (let ((print-length nil) (print-level nil))
    (secure-hash 'sha256 (prin1-to-string refs))))

(defun gptel-agent-plan--state (view text)
  "Prepare a bounded projection of TEXT with opaque source IDs for VIEW."
  (let* ((plan (gptel-agent-plan-parse text))
         (root (gptel-agent-plan--view-root view))
         (refs (gptel-agent-plan--view-refs view))
         (marks (cdr (assoc (gptel-agent-plan--view-digest view)
                            gptel-agent-session--plan-reviews)))
         (budget 512) reviewed ids)
    (seq-doseq (step (alist-get 'steps plan))
      (dolist (key '(todayRefs relatedRefs))
        (setf (alist-get key step)
              (vconcat
               (cl-loop for candidate across (alist-get key step)
                        for ref = (and root (>= (cl-decf budget) 0)
                                       (gptel-agent-plan-source-capture
                                        root (alist-get 'path candidate) (alist-get 'line candidate)))
                        when ref collect
                        (let ((id (format "r%d" (hash-table-count refs))))
                          (puthash id ref refs)
                          (cons (cons 'id id) candidate))))))
      (let* ((id (alist-get 'id step)) (mark (cdr (assoc id marks))))
        (push id ids)
        (when mark
          (let ((sources (gptel-agent-plan--refs view step)))
            (when (and (equal mark (gptel-agent-plan--stamp sources))
                       (seq-every-p #'gptel-agent-plan-source-current-p sources))
              (push id reviewed))))))
    (when (< budget 0)
      (setf (alist-get 'warning plan) "Showing source links for the first 512 citations."))
    ;; Allow for marking every step.  Larger plans still have the full
    ;; text reader, served incrementally outside the shared state.
    (setf (alist-get 'reviewed plan) (vconcat ids))
    (if (> (string-bytes (json-serialize plan)) gptel-canvas--max-bytes)
        (progn
          (clrhash refs)
          '((title . "Plan") (status . "Text view") (steps . []) (reviewed . [])
            (warning . "This plan exceeds the interactive view size limit.")))
      (setf (alist-get 'reviewed plan) (vconcat (nreverse reviewed)))
      plan)))

(defun gptel-agent-plan--review (view id refs reviewed)
  "Set REVIEWED for step ID with REFS in VIEW and this chat's checkpoint."
  (unless (memq reviewed '(t :false)) (user-error "Expected a review flag"))
  (let* ((digest (gptel-agent-plan--view-digest view))
         (app (gptel-agent-plan--view-app view))
         (visible (alist-get 'reviewed (gptel-canvas-state app)))
         (marks (cl-loop for mark in (cdr (assoc digest gptel-agent-session--plan-reviews))
                         when (and (not (equal id (car mark)))
                                   (seq-contains-p visible (car mark)))
                         collect mark)))
    (when (eq reviewed t)
      (push (cons id (gptel-agent-plan--stamp refs)) marks))
    (gptel-canvas-patch app `((reviewed . ,(vconcat (mapcar #'car marks)))))
    (gptel-agent-session--record-review digest marks)
    '((ok . t))))

(defun gptel-agent-plan--feedback (step message)
  "Append MESSAGE about STEP to this chat's editable draft without sending."
  (unless (and (stringp message) (<= 1 (length message) 4000) (not (string-blank-p message)))
    (user-error "Invalid feedback"))
  (let ((draft (gptel-agent-draft--get (current-buffer)))
        (text (format "Plan feedback on %s — %.160s\n%s"
                      (alist-get 'id step) (alist-get 'title step) message)))
    (with-current-buffer draft
      (gptel-agent-draft--editable)
      (goto-char (point-max))
      (atomic-change-group
        (unless (bobp) (insert "\n\n"))
        (insert (gptel-agent-canvas--literal text))))
    (display-buffer draft)
    '((ok . t))))

(defun gptel-agent-plan--dispatch (view kind app args text)
  "Serve KIND on APP using only validated VIEW data, ARGS and original TEXT."
  (let* ((id (alist-get 'id args))
         (ref (gethash id (gptel-agent-plan--view-refs view)))
         (step (seq-find (lambda (s) (equal (alist-get 'id s) id))
                         (alist-get 'steps (gptel-canvas-state app))))
         (keys (pcase kind
                 ('original (and args '(offset))) ('review '(id reviewed))
                 ('feedback '(id message)) (_ '(id)))))
    (unless (and (= (length keys) (length args)) (seq-every-p (lambda (k) (assq k args)) keys))
      (user-error "Unexpected argument"))
    (pcase kind
      ('original
       (let* ((start (or (alist-get 'offset args) 0))
              (end (min (length text) (+ start 131072))))
         (unless (and (natnump start) (< start end)) (user-error "Invalid offset"))
         `((text . ,(substring text start end))
           ,@(when (< end (length text)) `((next . ,end))))))
      ((or 'open 'excerpt)
       (unless ref (user-error "Unknown source"))
       (if (eq kind 'excerpt) (gptel-agent-plan-source-excerpt ref)
         (gptel-agent-plan-source-open ref)
         '((ok . t))))
      ((or 'review 'feedback)
       (unless step (user-error "Unknown step"))
       (let ((sources (gptel-agent-plan--refs view step)))
         (cond
          ((not (seq-every-p #'gptel-agent-plan-source-current-p sources))
           '((error . "Source changed. Check the file and reopen the review.")))
          ((eq kind 'review) (gptel-agent-plan--review view id sources (alist-get 'reviewed args)))
          (t (gptel-agent-plan--feedback step (alist-get 'message args)))))))))

(defun gptel-agent-plan--action (view kind app args)
  "Revalidate the originating chat and VIEW before KIND on APP with ARGS."
  (condition-case err
      (with-current-buffer (gptel-agent-plan--view-buffer view)
        (save-restriction
          (widen)
          (gptel-canvas--check app)
          (unless (and (eq view gptel-agent-plan--active)
                       (eq app (gptel-agent-plan--view-app view)))
            (user-error "Review expired"))
          (gptel-agent-plan--dispatch view kind app args (gptel-agent-plan--text view))))
    ((error quit)
     (message "Plan review: %s" (error-message-string err))
     '((error . "Cannot complete this action. Check the plan and draft in Emacs.")))))

(defun gptel-agent-plan--close ()
  "Revoke this chat's live review, leaving saved review marks alone."
  ;; A clone inherits local hooks and the handle.  Drop the copy without
  ;; disconnecting the original chat's view.
  (when (and gptel-agent-plan--active
             (eq (current-buffer) (gptel-agent-plan--view-buffer gptel-agent-plan--active)))
    (gptel-canvas-close (gptel-agent-plan--view-app gptel-agent-plan--active)))
  (setq gptel-agent-plan--active nil)
  (dolist (hook gptel-agent-plan--close-hooks)
    (remove-hook hook #'gptel-agent-plan--close t)))

;;;###autoload
(defun gptel-agent-plan-review-close ()
  "Disconnect this chat's private plan review without losing review marks."
  (interactive)
  (unless (and gptel-agent-plan--active
               (eq (current-buffer) (gptel-agent-plan--view-buffer gptel-agent-plan--active)))
    (user-error "No plan review is open in this chat"))
  (gptel-agent-plan--close)
  (message "Plan review disconnected"))

;;;###autoload
(defun gptel-agent-plan-review (&optional external)
  "Review a completed plan in this chat, using a browser with prefix EXTERNAL.
Use the active region, the response at point or the last finished plan.
Prefer WebKit when available.  Reselecting a plan revokes the previous
view for this chat.  Feedback goes to the draft without starting a request."
  (interactive "P")
  (unless (gptel-agent-draft--chat-p (current-buffer))
    (user-error "Review a plan from its interactive gptel chat"))
  (save-restriction
    (let ((region (use-region-p)))
      (widen)
      (pcase-let* ((`(,start ,end) (if region (list (region-beginning) (region-end))
                                     (gptel-agent-plan--response)))
                   (text (buffer-substring-no-properties start end))
                   (view (make-gptel-agent-plan--view
                          :buffer (current-buffer) :discussion gptel-agent-discussion--self
                          :directory default-directory :root (gptel-agent-plan--root)
                          :start (copy-marker start t) :end (copy-marker end)
                          :region region :digest (secure-hash 'sha256 text)
                          :refs (make-hash-table :test #'equal)))
                   (display (if (or external (not (gptel-canvas--webkit-p))) 'browser 'xwidget))
                   (html (with-temp-buffer (insert-file-contents gptel-agent-plan--file)
                                           (buffer-string)))
                   (app (gptel-canvas-create :private t :title "Plan review" :html html
                                             :state (gptel-agent-plan--state view text)))
                   (opened nil))
        (unwind-protect
            (progn
              (setf (gptel-agent-plan--view-app view) app)
              (gptel-canvas-add-actions
               app (mapcar (lambda (kind)
                             (cons (format "plan.%s" kind)
                                   (apply-partially #'gptel-agent-plan--action view kind)))
                           '(original excerpt open review feedback)))
              (save-current-buffer (gptel-canvas-open app display))
              (gptel-agent-plan--text view)
              (gptel-agent-plan--close)
              (setq gptel-agent-plan--active view)
              (dolist (hook gptel-agent-plan--close-hooks)
                (add-hook hook #'gptel-agent-plan--close nil t))
              (setq opened app))
          (unless opened (gptel-canvas-close app)))))))

(provide 'gptel-agent-plan-review)
;;; gptel-agent-plan-review.el ends here
