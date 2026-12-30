;;; gptel-agent-session-visit.el --- Visit saved messages and apps -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Only explicit navigation reads conversation payloads. Search does not
;; run chat modes or persist a second copy of the user's message history.

;;; Code:

(require 'gptel-agent-session)

(declare-function gptel-agent-canvas-reference "gptel-agent-canvas" (id))
(declare-function gptel-agent-canvas-visit "gptel-agent-canvas" (id &optional display))

(defun gptel-agent-session--message-hits (query header)
  "Find the first literal QUERY in each sent message of this chat with HEADER."
  (save-excursion
    (save-restriction
      (widen)
      (let ((limit (or (gptel-agent-session--history-end) (point-min)))
            (id (plist-get header :id)) (case-fold-search t) hits)
        (goto-char (point-min))
        (while (< (point) limit)
          (let ((start (point))
                (end (next-single-property-change (point) 'gptel nil limit))
                (role (get-text-property (point) 'gptel)))
            (when (and (memq role '(nil response)) (search-forward query end t))
              (let* ((position (match-beginning 0))
                     (beg (max start (- position 32)))
                     (sample (buffer-substring-no-properties beg (min end (+ position 88)))))
                (push (list (format "%s · %s · %s  [%s:%d]"
                                    (plist-get header :name) (if role "Assistant" "User")
                                    (string-clean-whitespace sample) (substring id 0 12) position)
                            id position role beg sample)
                      hits)))
            (goto-char end)))
        (nreverse hits)))))

(defun gptel-agent-session--search-chat (query header)
  "Search QUERY in HEADER's live chat or read its committed text on demand."
  (let* ((id (plist-get header :id))
         (live (gethash id gptel-agent-session--buffers)))
    (if (buffer-live-p live)
        (with-current-buffer live (gptel-agent-session--message-hits query header))
      (let ((record (gptel-agent-session--read id)))
        (with-temp-buffer
          (insert (substring-no-properties (plist-get record :text)))
          (gptel--restore-props (plist-get record :bounds))
          (when-let* ((position (plist-get record :sent-end))
                      ((integerp position)) ((<= (point-min) position (point-max))))
            (setq gptel-agent-session--sent-end (copy-marker position)))
          (gptel-agent-session--message-hits query header))))))

(defun gptel-agent-session--visit-hit (hit)
  "Recheck the original message before jumping to HIT in its owning chat."
  (pcase-let ((`(,_ ,id ,position ,role ,beg ,sample) hit))
    (gptel-agent-session-restore id)
    (let ((buffer (gethash id gptel-agent-session--buffers)))
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (let ((end (+ beg (length sample))))
            (unless (and (<= end (point-max))
                         (eq role (get-text-property position 'gptel))
                         (equal sample (buffer-substring-no-properties beg end)))
              (user-error "This message changed. Search again")))))
      (pop-to-buffer buffer)
      (unless (<= (point-min) position (+ beg (length sample)) (point-max)) (widen))
      (goto-char position))))

;;;###autoload
(defun gptel-agent-session-search (query &optional project)
  "Find literal QUERY in sent messages of saved families and visit a hit.
Use the list's current filter, or choose PROJECT with a prefix. Search
open chats in place, skipping drafts, tool calls and reasoning. Restore
only the selected family, widening its target chat if needed."
  (interactive (list (let ((history-add-new-input nil)) (read-string "Message text: "))
                     (if current-prefix-arg (gptel-agent-session--read-project)
                       gptel-agent-session--list-project)))
  (when (string-blank-p query) (user-error "Enter message text to find"))
  (let ((history-add-new-input nil) hits)
    (dolist (summary (gptel-agent-session--summaries project))
      (dolist (header (plist-get summary :members))
        (condition-case err
            (dolist (hit (gptel-agent-session--search-chat query header)) (push hit hits))
          (error (display-warning 'gptel-agent-session
                                  (format "Skipping %s: %s" (plist-get header :name)
                                          (error-message-string err)))))))
    (unless hits (user-error "No matching messages"))
    (setq hits (nreverse hits))
    (gptel-agent-session--visit-hit
     (or (assoc (completing-read "Visit message: " hits nil t) hits)
         (user-error "No matching message selected")))))

(defun gptel-agent-session--app-chats (id)
  "Return the current chat, or restore family ID and return its chats."
  (if (not id) (list (current-buffer))
    (let* ((root (gptel-agent-session-restore id))
           (key (buffer-local-value 'gptel-agent-session--id root)))
      (mapcar (lambda (entry) (gethash (plist-get entry :id) gptel-agent-session--buffers))
              (gptel-agent-session-store--family gptel-agent-session-directory key)))))

;;;###autoload
(defun gptel-agent-session-open-app (&optional id display)
  "Choose an app recorded in this chat or saved family ID.
In the session list, restore the selected family and include its children.
Recheck access on selection. A closed saved app opens standalone. This
does not enable Canvas or grant agent access. With a prefix, use the
external browser for DISPLAY."
  (interactive (list (cond ((derived-mode-p 'gptel-agent-sessions-mode)
                            (gptel-agent-session--selected-id))
                           ((not gptel-mode) (gptel-agent-session--choose)))
                     (and current-prefix-arg 'browser)))
  (unless (require 'gptel-agent-canvas nil t) (user-error "Canvas is unavailable"))
  (let (choices)
    (dolist (buffer (gptel-agent-session--app-chats id))
      (with-current-buffer buffer
        (dolist (app gptel-agent-session--canvases)
          (when-let* ((ref (gptel-agent-canvas-reference app)))
            (push (list (format "%s · %s · %s [%s]" (plist-get ref :title)
                                (plist-get ref :status) (buffer-name) app)
                        buffer app)
                  choices)))))
    (unless choices (user-error "No saved app references here"))
    (pcase-let ((`(,_ ,buffer ,app)
                 (or (assoc (completing-read "Open app: " choices nil t) choices)
                     (user-error "No app selected"))))
      (unless (and (buffer-live-p buffer)
                   (member app (buffer-local-value 'gptel-agent-session--canvases buffer)))
        (user-error "This app is no longer recorded in that chat"))
      (unless (eq buffer (current-buffer)) (pop-to-buffer buffer))
      (gptel-agent-canvas-visit app display))))

(provide 'gptel-agent-session-visit)
;;; gptel-agent-session-visit.el ends here
