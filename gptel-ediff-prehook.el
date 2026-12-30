;;; gptel-ediff-prehook.el --- Review gptel file edits with Ediff -*- lexical-binding: t; -*-

;;; Commentary:
;; Loaded automatically by gptel-agent-tools.  File tools stage proposals in
;; a nonblocking review queue.  Ediff runs only when the user opens a proposal.
;; The original side stays fixed while the proposed side updates in place.
;; H submits comments immediately; R refuses this file, C cancels all files.
;; A asks questions in an independent chat, without making a review decision.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ediff)
(require 'seq)
(require 'gptel-agent-review)
(require 'gptel-agent-tool-identity)

(declare-function lsp-mode "lsp-mode")
(declare-function gptel-agent--supervision-auto-approve-tools-p "gptel-agent-tools" (fsm))
(defvar gptel-confirm-tool-calls)
(defvar gptel-agent-instructions--request)

(defvar smv/gptel-ediff-tool-names '("Edit" "Write" "Insert")
  "File tools previewed via Ediff; Edit also supports mixed operation batches.")

(defvar smv/gptel-ediff-reject-key "R"
  "Key bound in the ediff control buffer to reject the proposed change.")

(defvar smv/gptel-ediff-comment-key "H"
  "Key bound in Ediff review buffers to send a region-specific comment.")

(defvar smv/gptel-ediff-ask-key "A"
  "Key bound in Ediff review buffers to ask about changes in an aside.")

(defvar-local smv/gptel-ediff-review-mode nil
  "Buffer-local flag enabling temporary gptel ediff review bindings.")

(defvar-local smv/gptel-ediff--keymaps nil
  "Emulation keymaps giving temporary review keys priority over modal editors.")


(defvar smv/gptel-ediff-inhibit-lsp nil
  "Non-nil while configuring temporary gptel Ediff preview buffers.")

(defun smv/gptel-ediff--inhibit-lsp-advice (original &rest args)
  "Skip ORIGINAL LSP startup while creating gptel preview buffers."
  (unless smv/gptel-ediff-inhibit-lsp
    (apply original args)))

(with-eval-after-load 'lsp-mode
  (advice-add 'lsp
              :around #'smv/gptel-ediff--inhibit-lsp-advice)
  (advice-add 'lsp-deferred
              :around #'smv/gptel-ediff--inhibit-lsp-advice))


(defun smv/gptel-ediff--set-mode-for (buffer path)
  "Set BUFFER's major mode based on PATH without retaining an LSP workspace."
  (when (and buffer path (buffer-live-p buffer))
    (with-current-buffer buffer
      (let ((bfn buffer-file-name)
            (smv/gptel-ediff-inhibit-lsp t))
        (setq buffer-file-name path)
        (unwind-protect
            (progn
              (ignore-errors
                (set-auto-mode t))
              (when (bound-and-true-p lsp-mode)
                (lsp-mode -1)))
          (setq buffer-file-name bfn))))))

(defun smv/gptel-ediff--select-main-window ()
  "Select a non-side, non-dedicated window in the current frame.
If none exists, split one off the frame root."
  (let ((current (selected-window)))
    (when (or (window-parameter current 'window-side)
              (window-dedicated-p current))
      (let ((target (seq-find (lambda (w)
                                (and (not (window-parameter w 'window-side))
                                     (not (window-dedicated-p w))))
                              (window-list nil 'no-mini))))
        (if target
            (select-window target)
          (select-window (split-window (frame-root-window) nil 'below)))))))

(defun smv/gptel-ediff--line-range (beg end)
  "Return a human-readable line or line range for BEG and END in current buffer."
  (let ((start (line-number-at-pos beg t))
        (finish (line-number-at-pos end t)))
    (if (= start finish)
        (format "line %d" start)
      (format "lines %d-%d" start finish))))

(defun smv/gptel-ediff--buffer-local-set-key (key command)
  "Bind KEY to COMMAND in the current buffer without changing shared mode maps."
  (setq-local smv/gptel-ediff-review-mode t)
  ;; Meow and other modal editors use emulation maps, which take precedence
  ;; over minor-mode-overriding-map-alist.  Promote only this buffer's review
  ;; keys; leave all other keys and buffers under their usual editing modes.
  (setq-local emulation-mode-map-alists
              (cons 'smv/gptel-ediff--keymaps
                    (remq 'smv/gptel-ediff--keymaps emulation-mode-map-alists)))
  (let ((map (or (cdr (assq 'smv/gptel-ediff-review-mode
                            smv/gptel-ediff--keymaps))
                 (let ((new-map (make-sparse-keymap)))
                   (push (cons 'smv/gptel-ediff-review-mode new-map)
                         smv/gptel-ediff--keymaps)
                   new-map))))
    (define-key map (kbd key) command)))


(cl-defstruct (smv/gptel-ediff--view (:constructor smv/gptel-ediff--make-view))
  queue file original proposed control revision before after config closing updating
  navigation-notice)

(defun smv/gptel-ediff--fill (buffer content)
  "Display snapshot CONTENT in preview BUFFER, retaining its line position."
  (with-current-buffer buffer
    (let ((line (line-number-at-pos)) (column (current-column)) (inhibit-read-only t))
      (save-restriction
        (widen)
        ;; Preserve window starts, marks and unchanged regions while updating.
        (replace-region-contents (point-min) (point-max)
                                 (lambda () (or (gptel-agent-edit--display-content content) "")))
        (goto-char (point-min))
        (forward-line (1- line))
        (move-to-column column))
      (set-buffer-modified-p nil))))

(defun smv/gptel-ediff--validate-view (view)
  "Verify VIEW still contains the displayed snapshots, not manual edits."
  (dolist (pair (list (cons (smv/gptel-ediff--view-original view) (smv/gptel-ediff--view-before view))
                      (cons (smv/gptel-ediff--view-proposed view) (smv/gptel-ediff--view-after view))))
    (unless (and (buffer-live-p (car pair))
                 (equal (with-current-buffer (car pair)
                          (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))
                        (or (gptel-agent-edit--display-content (cdr pair)) "")))
      (user-error "Preview buffers were edited. Close with q and reopen the file"))))

(defun smv/gptel-ediff-validate (queue)
  "Ensure QUEUE's open view shows the current revision without manual edits."
  (gptel-agent-review--check-current queue)
  (when-let* ((view (gptel-agent-review--queue-view queue)))
    (smv/gptel-ediff--validate-view view)
    (unless (= (smv/gptel-ediff--view-revision view)
               (plist-get (smv/gptel-ediff--view-file view) :revision))
      (user-error "The file has newer changes; refresh or reopen its review"))))

(defun smv/gptel-ediff--headers (view)
  "Display the file position, navigation notice and revision throughout VIEW."
  (let* ((file (smv/gptel-ediff--view-file view))
         (files (gptel-agent-review--queue-files (smv/gptel-ediff--view-queue view)))
         (notice (smv/gptel-ediff--view-navigation-notice view))
         (header (concat
                  (propertize (format "File %d of %d" (1+ (cl-position file files)) (length files))
                              'face 'bold)
                  (when notice (propertize (concat " — " notice) 'face 'warning))
                  " — " (gptel-agent-review--disk-label (smv/gptel-ediff--view-queue view))
                  (format " — %s — revision %d — %s%s%s"
                          (plist-get file :path) (plist-get file :revision) (plist-get file :status)
                          (gptel-agent-edit--change-label (plist-get file :before) (plist-get file :after))
                          (if (plist-get file :external) " [includes external changes]" "")))))
    (dolist (buffer (list (smv/gptel-ediff--view-control view)
                          (smv/gptel-ediff--view-original view) (smv/gptel-ediff--view-proposed view)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (setq-local header-line-format header))))))

(defun smv/gptel-ediff-refresh (queue)
  "Refresh QUEUE's active Ediff when the file's cumulative revision changes."
  (when-let* ((view (gptel-agent-review--queue-view queue))
              (control (smv/gptel-ediff--view-control view))
              ((buffer-live-p control))
              ((not (smv/gptel-ediff--view-updating view))))
    (let ((file (smv/gptel-ediff--view-file view)))
      (setf (smv/gptel-ediff--view-updating view) t)
      (unwind-protect
          ;; Diff subprocesses can run callbacks that enqueue another revision.
          ;; Finish each snapshot before recomputing the most recent one.
          (while (/= (smv/gptel-ediff--view-revision view) (plist-get file :revision))
            (smv/gptel-ediff--validate-view view)
            (let ((revision (plist-get file :revision))
                  (before (plist-get file :before)) (after (plist-get file :after))
                  (recenter (symbol-function 'ediff-recenter)))
              (save-selected-window
                (unless (equal before (smv/gptel-ediff--view-before view))
                  (smv/gptel-ediff--fill (smv/gptel-ediff--view-original view) before))
                (smv/gptel-ediff--fill (smv/gptel-ediff--view-proposed view) after)
                ;; Recompute overlays without Ediff rebuilding the window layout.
                (cl-letf (((symbol-function 'ediff-recenter)
                           (lambda (&rest args)
                             (unless (eq (current-buffer) control)
                               (apply recenter args)))))
                  (with-current-buffer control
                    (let ((ediff-diff-options "")) (ediff-update-diffs)))))
              (setf (smv/gptel-ediff--view-revision view) revision
                    (smv/gptel-ediff--view-before view) before
                    (smv/gptel-ediff--view-after view) after)))
        (setf (smv/gptel-ediff--view-updating view) nil))
      (smv/gptel-ediff--headers view))))

(defun smv/gptel-ediff--destroy (view)
  "Release VIEW's temporary buffers and restore its window configuration."
  (let ((queue (smv/gptel-ediff--view-queue view)))
    (when (eq view (gptel-agent-review--queue-view queue))
      (setf (gptel-agent-review--queue-view queue) nil)
      (dolist (buffer (list (smv/gptel-ediff--view-original view) (smv/gptel-ediff--view-proposed view)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer)))
      (set-window-configuration (smv/gptel-ediff--view-config view)))))

(defun smv/gptel-ediff-close (queue)
  "Close QUEUE's active Ediff without deciding or applying its changes."
  (when-let* ((view (gptel-agent-review--queue-view queue))
              ((not (smv/gptel-ediff--view-closing view))))
    (setf (smv/gptel-ediff--view-closing view) t)
    (let ((control (smv/gptel-ediff--view-control view)))
      (when (buffer-live-p control)
        (with-current-buffer control
          (setf (plist-get (smv/gptel-ediff--view-file view) :hunk) ediff-current-difference)
          (condition-case err (ediff-really-quit nil)
            (error (message "Closing file review: %s" (error-message-string err)))))
        (when (buffer-live-p control) (kill-buffer control))))
    (smv/gptel-ediff--destroy view)))

(defun smv/gptel-ediff--navigate (view offset)
  "Switch from VIEW by OFFSET files, announcing wraps in the live review list."
  (let* ((queue (smv/gptel-ediff--view-queue view))
         (files (gptel-agent-review--queue-files queue))
         (count (length files))
         (index (+ (cl-position (smv/gptel-ediff--view-file view) files) offset))
         (notice (cond ((>= index count) "Wrapped to first file")
                       ((< index 0) "Wrapped to last file"))))
    (if (= count 1)
        (message "Only file in review")
      (smv/gptel-ediff-open queue (nth (mod index count) files) notice)
      (when notice (message "%s" notice)))))

(defun smv/gptel-ediff--comment (view source)
  "Submit immediate feedback on the selected region of VIEW's SOURCE buffer."
  (let* ((file (smv/gptel-ediff--view-file view))
         (revision (smv/gptel-ediff--view-revision view))
         (has-region (use-region-p))
         (beg (if has-region (region-beginning) (line-beginning-position)))
         (end (if has-region (region-end) (line-end-position)))
         (range (smv/gptel-ediff--line-range beg (if has-region (max beg (1- end)) end)))
         ;; Capture context before read-string: network callbacks can refresh
         ;; the preview while the user is still composing the comment.
         (context (format " (%s), %s:\n%s" source range (buffer-substring-no-properties beg end)))
         (comment (read-string (format "Comment for %s, %s: " (plist-get file :path) range))))
    (gptel-agent-review--comment (smv/gptel-ediff--view-queue view) file comment context revision)))

(defun smv/gptel-ediff--ask (view &optional source)
  "Ask about VIEW without deciding it; SOURCE identifies a selected side."
  (let ((file (copy-sequence (smv/gptel-ediff--view-file view))) context)
    (setf (plist-get file :revision) (smv/gptel-ediff--view-revision view)
          (plist-get file :before) (smv/gptel-ediff--view-before view)
          (plist-get file :after) (smv/gptel-ediff--view-after view))
    (when source
      (let* ((region (use-region-p))
             (beg (if region (region-beginning) (line-beginning-position)))
             (end (if region (region-end) (line-end-position))))
        (setq context (format " (%s), %s:\n%s" source
                              (smv/gptel-ediff--line-range beg (if region (max beg (1- end)) end))
                              (buffer-substring-no-properties beg end)))))
    (gptel-agent-review--ask (smv/gptel-ediff--view-queue view) file context)))

(defun smv/gptel-ediff-open (queue file &optional navigation-notice)
  "Open FILE's cumulative diff from QUEUE and return immediately.
Show NAVIGATION-NOTICE in the headers until another file is opened.
Updates reuse the same buffers and control window; no recursive edit is used."
  (when (gptel-agent-review--sync queue (list file))
    (gptel-agent-review--refresh queue))
  (smv/gptel-ediff-close queue)
  (let* ((path (plist-get file :path))
         (view (smv/gptel-ediff--make-view
                :queue queue :file file :config (current-window-configuration)
                :navigation-notice navigation-notice
                :original (generate-new-buffer (format "*gptel-original: %s*" path))
                :proposed (generate-new-buffer (format "*gptel-proposed: %s*" path))
                :revision (plist-get file :revision)
                :before (plist-get file :before) :after (plist-get file :after)))
         (ediff-diff-options "") ready)
    (setf (gptel-agent-review--queue-view queue) view)
    (unwind-protect
        (progn
          (dolist (pair (list (cons (smv/gptel-ediff--view-original view) (smv/gptel-ediff--view-before view))
                              (cons (smv/gptel-ediff--view-proposed view) (smv/gptel-ediff--view-after view))))
            (smv/gptel-ediff--fill (car pair) (cdr pair))
            ;; Link payloads are directory metadata.  Do not run file
            ;; mode hooks on them or on the absent side of an unlink.
            (when (or (stringp (cdr pair))
                      (not (or (consp (plist-get file :before)) (consp (plist-get file :after)))))
              (smv/gptel-ediff--set-mode-for (car pair) path))
            (with-current-buffer (car pair) (setq buffer-read-only t)))
          (smv/gptel-ediff--select-main-window)
          (setf (smv/gptel-ediff--view-control view)
                (ediff-buffers (smv/gptel-ediff--view-original view) (smv/gptel-ediff--view-proposed view)))
          (with-current-buffer (smv/gptel-ediff--view-control view)
            (setq-local ediff-keep-variants t)
            (setq-local ediff-ignore-similar-regions nil)
            (setq-local ediff-brief-help-message-function
                        (lambda () " n/p: change   N/P: file   f: choose file\n a: accept file   q/Q: hide   R: refuse file   C: cancel all\n A: ask aside   H: submit comment (also in A/B)   ?: help"))
            (add-hook 'ediff-after-quit-hook-internal (lambda () (smv/gptel-ediff--destroy view)) nil t)
            (smv/gptel-ediff--buffer-local-set-key
             "a" (lambda ()
                   (interactive)
                   (smv/gptel-ediff-validate queue)
                   (when (eq (plist-get file :status) 'feedback)
                     (user-error "Feedback submitted. Wait for a revision or use q to leave review"))
                   (when (eq (plist-get file :status) 'pending)
                     (setf (plist-get file :status) 'accepted))
                   (smv/gptel-ediff-close queue)
                   (gptel-agent-review--refresh queue)))
            (dolist (key '("q" "Q"))
              (smv/gptel-ediff--buffer-local-set-key key (lambda () (interactive) (smv/gptel-ediff-close queue))))
            (smv/gptel-ediff--buffer-local-set-key
             smv/gptel-ediff-reject-key
             (lambda () (interactive)
               (gptel-agent-review--cancel queue file (read-string "Refusal feedback (optional): "))))
            (smv/gptel-ediff--buffer-local-set-key
             "C" (lambda () (interactive)
                   (with-current-buffer (gptel-agent-review--queue-owner queue) (gptel-agent-review-cancel-all))))
            (smv/gptel-ediff--buffer-local-set-key
             "C-]" (lambda () (interactive)
                     (gptel-agent-review--cancel queue file "Review cancelled by user.")
                     (smv/gptel-ediff-close queue)))
            (smv/gptel-ediff--buffer-local-set-key "N" (lambda () (interactive) (smv/gptel-ediff--navigate view 1)))
            (smv/gptel-ediff--buffer-local-set-key "P" (lambda () (interactive) (smv/gptel-ediff--navigate view -1)))
            (smv/gptel-ediff--buffer-local-set-key
             "f" (lambda () (interactive)
                   (let* ((files (gptel-agent-review--queue-files queue))
                          (paths (mapcar (lambda (f) (cons (plist-get f :path) f)) files)))
                     (smv/gptel-ediff-open queue (cdr (assoc (completing-read "Review file: " paths nil t) paths))))))
            (smv/gptel-ediff--buffer-local-set-key
             smv/gptel-ediff-ask-key (lambda () (interactive) (smv/gptel-ediff--ask view)))
            (smv/gptel-ediff--buffer-local-set-key
             smv/gptel-ediff-comment-key
             (lambda () (interactive)
               (let ((revision (smv/gptel-ediff--view-revision view)))
                 (gptel-agent-review--comment queue file (read-string "Review comment: ") nil revision))))
            (when (> ediff-number-of-differences 0)
              (ediff-jump-to-difference (1+ (max 0 (min (plist-get file :hunk) (1- ediff-number-of-differences)))))))
          (dolist (pair (list (cons (smv/gptel-ediff--view-original view) "original file")
                              (cons (smv/gptel-ediff--view-proposed view) "proposed changes")))
            (let ((source (cdr pair)))
              (with-current-buffer (car pair)
                (smv/gptel-ediff--buffer-local-set-key
                 smv/gptel-ediff-ask-key (lambda () (interactive) (smv/gptel-ediff--ask view source)))
                (smv/gptel-ediff--buffer-local-set-key
                 smv/gptel-ediff-comment-key (lambda () (interactive) (smv/gptel-ediff--comment view source))))))
          (smv/gptel-ediff--headers view)
          (smv/gptel-ediff-refresh queue)
          (setq ready t))
      (unless ready (smv/gptel-ediff-close queue)))
    (smv/gptel-ediff--view-control view)))

(defun smv/gptel-ediff-tool-call (plist)
  "Prepare file tool PLIST without waiting for review, or read staged content.
Return an immediate :result so gptel can continue with more proposals."
  (let* ((fsm (bound-and-true-p gptel-agent-instructions--request))
         (name (if fsm
                   (gptel-agent--builtin-tool-name
                    (gptel-agent--find-builtin-tool (plist-get plist :name) (plist-get (gptel-fsm-info fsm) :tools)))
                 (plist-get plist :name)))
         (owner (gptel-agent-review--owner (plist-get plist :buffer)))
         (queue (buffer-local-value 'gptel-agent-review--queue owner)))
    (condition-case err
        (cond
         ((equal name "Read")
          (gptel-agent-review-read (plist-get plist :args) owner))
         ((and (member name smv/gptel-ediff-tool-names)
               (or queue
                   (and gptel-confirm-tool-calls
                        (not (and fsm (fboundp 'gptel-agent--supervision-auto-approve-tools-p)
                                  (gptel-agent--supervision-auto-approve-tools-p fsm))))))
          (list :confirm nil :result
                (gptel-agent-review-enqueue name (plist-get plist :args) (plist-get plist :buffer)))))
      (quit (list :block "Proposal preparation cancelled. No changes were applied."))
      (error
       (let ((reason (concat "File review could not prepare proposal: " (error-message-string err))))
         (message "%s" reason)
         (list :block reason))))))

(add-hook 'gptel-pre-tool-call-functions #'smv/gptel-ediff-tool-call)

(defun smv/gptel-ediff--preflight (original fsm)
  "Resolve pre-tool checks against FSM's pending review when its hook is active."
  (let (gptel-agent-edit--preflight-changes gptel-agent-edit--preflight-disk-hooks)
    (when-let* (((eq (gptel-fsm-state fsm) 'TPRE))
                (source (plist-get (gptel-fsm-info fsm) :buffer))
                ((buffer-live-p source))
                (queue (buffer-local-value 'gptel-agent-review--queue (gptel-agent-review--owner source)))
                ((not (gptel-agent-review--queue-applied queue))))
      (let ((hooks (cl-loop for hook in (buffer-local-value 'gptel-pre-tool-call-functions source)
                            if (eq hook t) append (default-value 'gptel-pre-tool-call-functions)
                            else collect hook)))
        (when (memq #'smv/gptel-ediff-tool-call hooks)
          (setq gptel-agent-edit--preflight-changes (gptel-agent-review--staged queue)
                gptel-agent-edit--preflight-disk-hooks
                (cl-set-difference hooks '(smv/gptel-ediff-tool-call gptel-agent--detect-repetition))))))
    (funcall original fsm)))

;; The request policy and outside-access adapters both preflight before
;; upstream invokes the hook.  A call that falls through to TOOL is checked
;; afresh against disk, including when the review hook is disabled.
(advice-add 'gptel--handle-pre-tool :around #'smv/gptel-ediff--preflight '((depth . -99)))
(advice-add 'gptel--handle-tool-use :around #'smv/gptel-ediff--preflight '((depth . -99)))

(provide 'gptel-ediff-prehook)
;;; gptel-ediff-prehook.el ends here
