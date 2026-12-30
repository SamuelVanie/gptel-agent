;;; gptel-canvas-org.el --- Review dependencies between selected Org headings -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The browser sees a projection of the selected headings.  Only the live
;; buffer owns their markers and the complete dependency lists.  Never
;; resolve a browser argument by searching Org files or the global ID index.

;;; Code:

(require 'gptel-canvas)
(require 'org)
(require 'org-id)
(require 'diff-mode)

(defconst gptel-canvas-org--file
  (expand-file-name "canvas/org-graph.html"
                    (file-name-directory (or load-file-name buffer-file-name))))

(cl-defstruct gptel-canvas-org--entry marker headline id title todo depends xy)
(cl-defstruct gptel-canvas-org--graph source app entries (generation 1))

(defvar-local gptel-canvas-org--active nil
  "Current graph for this buffer.  Reselecting headings revokes the old one.")

(defun gptel-canvas-org--read (marker)
  "Read one real, unambiguous heading at MARKER in the current Org buffer."
  (unless (and (derived-mode-p 'org-mode)
               (eq (marker-buffer marker) (current-buffer))
               (goto-char marker) (bolp) (org-at-heading-p t)
               (eq (org-element-type (org-element-at-point)) 'headline))
    (user-error "Org heading changed.  Select headings again"))
  (let* ((props nil)
         (case-fold-search t)
         (range (org-get-property-block))
         (title (org-link-display-format (org-get-heading t t t t))))
    (unless range
      (save-excursion
        (forward-line)
        (when (looking-at-p org-planning-line-re) (forward-line))
        (when (looking-at-p "^[ \t]*:PROPERTIES:")
          (user-error "Repair the malformed Org property drawer first"))))
    ;; These three properties must be local and single-valued.  In
    ;; particular, writing a base value over a PROP+ extension loses data.
    (when range
      (save-excursion
        (goto-char (car range))
        (while (re-search-forward org-property-re (cdr range) t)
          (let ((key (upcase (match-string-no-properties 2)))
                (value (match-string-no-properties 3)))
            (when (member (string-remove-suffix "+" key)
                          '("ID" "GPTEL_DEPENDS_ON" "GPTEL_CANVAS_XY"))
              (when (or (assoc key props) (string-suffix-p "+" key))
                (user-error "Resolve repeated or extended graph properties first"))
              (push (cons key value) props))))))
    (let* ((id (cdr (assoc "ID" props)))
           (deps (split-string (or (cdr (assoc "GPTEL_DEPENDS_ON" props)) "")))
           (xy (cdr (assoc "GPTEL_CANVAS_XY" props))))
      (unless (and (<= (length title) 512)
                   (cl-every (lambda (key)
                               (and (<= 1 (length key) 128)
                                    (string-match-p "\\`[[:alnum:]_.@:+~-]+\\'" key)))
                             (if id (cons id deps) deps)))
        (user-error "Use short Org headings and simple single-word IDs"))
      (when xy
        (unless (and (string-match-p "\\`[0-9]+[ \t]+[0-9]+\\'" xy)
                     (cl-every (lambda (n) (<= (string-to-number n) 10000))
                               (split-string xy)))
          (user-error "Invalid GPTEL_CANVAS_XY position")))
      (make-gptel-canvas-org--entry
       :marker marker :headline (buffer-substring-no-properties (point) (line-end-position))
       :id id :title (substring-no-properties title) :todo (or (org-get-todo-state) "")
       :depends deps :xy (and xy (mapcar #'string-to-number (split-string xy)))))))

(defun gptel-canvas-org--selection (beg end)
  "Collect visible, complete heading lines explicitly selected from BEG to END."
  (unless (and (derived-mode-p 'org-mode) (<= (point-min) beg) (< beg end)
               (<= end (point-max)))
    (user-error "Select a region in one Org buffer"))
  (org-with-wide-buffer
   (goto-char beg)
   (let (entries)
     (while (re-search-forward org-heading-regexp end t)
       (beginning-of-line)
       (when (and (<= (line-end-position) end) (not (org-invisible-p)))
         (push (gptel-canvas-org--read (copy-marker (point) t)) entries)
         (when (> (length entries) 80) (user-error "Select up to 80 Org headings")))
       (end-of-line))
     (unless (cdr entries) (user-error "Select at least two complete, visible Org headings"))
     (nreverse entries))))

(defun gptel-canvas-org--verify (entries)
  "Revalidate ENTRIES at their captured markers and check ID uniqueness."
  (let ((ids (make-hash-table :test #'equal))
        (case-fold-search t))
    (dolist (entry entries)
      (unless (equal entry (gptel-canvas-org--read (gptel-canvas-org--entry-marker entry)))
        (user-error "Org heading changed.  Select headings again"))
      (when-let* ((id (gptel-canvas-org--entry-id entry)))
        (puthash id 0 ids)))
    ;; Count local ID properties only.  Never follow a duplicate ID to
    ;; another heading, including one outside the original selection.
    (goto-char (point-min))
    (while (re-search-forward "^[ \t]*:ID:[ \t]+\\([^ \t\n]+\\)[ \t]*$" nil t)
      (let ((id (match-string-no-properties 1)))
        (when (and (gethash id ids) (org-at-property-p))
          (cl-incf (gethash id ids)))))
    (maphash (lambda (_ count)
               (unless (= count 1) (user-error "Org IDs must be unique in this buffer")))
             ids)))

(defun gptel-canvas-org--state (entries generation)
  "Project ENTRIES at GENERATION without any unselected dependency IDs."
  (let ((ids (mapcar #'gptel-canvas-org--entry-id entries)))
    `((generation . ,generation)
      (nodes . ,(vconcat
                 (mapcar
                  (lambda (e)
                    (let ((xy (gptel-canvas-org--entry-xy e)))
                      `((id . ,(gptel-canvas-org--entry-id e))
                        (title . ,(gptel-canvas-org--entry-title e))
                        (todo . ,(gptel-canvas-org--entry-todo e))
                        (depends . ,(vconcat (seq-intersection
                                             (gptel-canvas-org--entry-depends e) ids)))
                        ,@(when xy `((x . ,(car xy)) (y . ,(cadr xy)))))))
                  entries))))))

(defun gptel-canvas-org--check-writable (entry)
  "Check read-only protection on ENTRY even when Org would inhibit it."
  (goto-char (gptel-canvas-org--entry-marker entry))
  (let* ((range (org-get-property-block))
         (end (if range (cdr range) (line-end-position 2))))
    (when (or buffer-read-only (text-property-not-all (point) end 'read-only nil)
              (seq-some (lambda (overlay) (overlay-get overlay 'read-only))
                        (overlays-in (point) end)))
      (user-error "Org entry is read-only"))))

(defun gptel-canvas-org--write (entry property value)
  "Set PROPERTY on ENTRY to VALUE, or remove it for nil."
  (gptel-canvas-org--check-writable entry)
  (if value (org-entry-put nil property value)
    (org-entry-delete nil property)))

(defun gptel-canvas-org--identify (entries)
  "Insert previously approved missing IDs in ENTRIES and verify the result."
  (dolist (e entries)
    (unless (gptel-canvas-org--entry-id e)
      (let ((id (org-id-uuid)))
        (gptel-canvas-org--write e "ID" id)
        (setf (gptel-canvas-org--entry-id e) id))))
  (gptel-canvas-org--verify entries))

(defun gptel-canvas-org--review (entry property old new target)
  "Show the OLD to NEW property diff for ENTRY and ask for approval.
PROPERTY names the changed field.  TARGET is the optional prerequisite."
  (let ((source (buffer-name))
        (line (line-number-at-pos (gptel-canvas-org--entry-marker entry))))
    (save-window-excursion
      (with-temp-buffer
        (rename-buffer "*Org graph proposal*" t)
        (insert (format "--- %s (current)\n+++ %s (proposed)\n" source source)
                (format "@@ -%d,%d +%d,%d @@ %s\n" line (if old 2 1) line (if new 2 1)
                        (gptel-canvas-org--entry-headline entry))
                (format " :ID: %s\n" (gptel-canvas-org--entry-id entry)))
        (when old (insert "-" old "\n"))
        (when new (insert (format "+:%s: %s\n" property new)))
        (when target
          (insert (format "\nPrerequisite  %s  [%s]\n"
                          (gptel-canvas-org--entry-title target)
                          (gptel-canvas-org--entry-id target))))
        (diff-mode)
        (goto-char (point-min))
        (setq buffer-read-only t)
        (pop-to-buffer (current-buffer))
        (yes-or-no-p (format "Apply this property change to %s without saving? " source))))))

(defun gptel-canvas-org--check (graph app generation)
  "Check the GRAPH, live APP, and GENERATION before and after review."
  (gptel-canvas--check app)
  (unless (and (eq graph gptel-canvas-org--active)
               (eq app (gptel-canvas-org--graph-app graph))
               (= 1 (gptel-canvas-version app))
               (equal generation (gptel-canvas-org--graph-generation graph))
               (equal generation (gptel-canvas-revision app)))
    (user-error "Stale Org graph"))
  (save-excursion (gptel-canvas-org--verify (gptel-canvas-org--graph-entries graph))))

(defun gptel-canvas-org--line (entry property)
  "Return the exact PROPERTY line of ENTRY, including any user formatting."
  (save-excursion
    (goto-char (gptel-canvas-org--entry-marker entry))
    (let ((range (org-get-property-block)) (case-fold-search t))
      (goto-char (car range))
      (when (re-search-forward (org-re-property property nil t) (cdr range) t)
        (match-string-no-properties 0)))))

(defun gptel-canvas-org--propose (graph kind app args)
  "Propose KIND with ARGS from APP against the trusted GRAPH."
  (let* ((generation (alist-get 'generation args))
         (entries (gptel-canvas-org--graph-entries graph))
         (dependency (eq kind 'dependency))
         (keys (if dependency '(from to generation) '(id x y generation)))
         (lookup (lambda (key)
                   (or (seq-find (lambda (e) (equal (gptel-canvas-org--entry-id e)
                                                    (alist-get key args)))
                                 entries)
                       (user-error "Unknown Org graph ID"))))
         (entry (funcall lookup (if dependency 'from 'id)))
         (target (and dependency (funcall lookup 'to)))
         (replacement (copy-gptel-canvas-org--entry entry))
         property old new)
    (unless (and (= (length args) (length keys)) (seq-every-p (lambda (k) (assq k args)) keys)
                 (not (eq entry target)))
      (user-error "Invalid Org proposal"))
    (gptel-canvas-org--check graph app generation)
    (if dependency
        (let* ((id (gptel-canvas-org--entry-id target))
               (deps (gptel-canvas-org--entry-depends entry))
               (updated (if (member id deps) (remove id deps) (append deps (list id)))))
          (setq property "GPTEL_DEPENDS_ON" new (and updated (string-join updated " ")))
          (setf (gptel-canvas-org--entry-depends replacement) updated))
      (let ((x (alist-get 'x args)) (y (alist-get 'y args)))
        (unless (and (integerp x) (integerp y) (<= 0 x 10000) (<= 0 y 10000))
          (user-error "Invalid position"))
        (setq property "GPTEL_CANVAS_XY" new (format "%d %d" x y))
        (setf (gptel-canvas-org--entry-xy replacement) (list x y))))
    (setq old (gptel-canvas-org--line entry property))
    (save-excursion (gptel-canvas-org--check-writable entry))
    (if (or (equal entry replacement)
            (not (gptel-canvas-org--review entry property old new target)))
        '((applied . :false))
      (gptel-canvas-org--check graph app generation)
      (unless (equal old (gptel-canvas-org--line entry property))
        (user-error "Org property changed during review"))
      (let ((updated (mapcar (lambda (e) (if (eq e entry) replacement e)) entries)))
        (undo-boundary)
        (atomic-change-group
          (gptel-canvas-org--write entry property new)
          (gptel-canvas-org--verify updated)
          (gptel-canvas-patch app (gptel-canvas-org--state updated (1+ generation)) generation))
        (undo-boundary)
        (setf (gptel-canvas-org--graph-entries graph) updated
              (gptel-canvas-org--graph-generation graph) (1+ generation)))
      '((applied . t)))))

(defun gptel-canvas-org--action (graph kind app args)
  "Handle a KIND request with ARGS in the source of GRAPH for APP.
Keep Org errors, which may contain private text or filenames, in Emacs."
  (condition-case err
      (with-current-buffer (gptel-canvas-org--graph-source graph)
        (org-with-wide-buffer (gptel-canvas-org--propose graph kind app args)))
    (quit '((applied . :false)))
    (error
     (message "Org graph: %s" (error-message-string err))
     (user-error "Cannot apply proposal.  Check Org in Emacs and select headings again"))))

(defun gptel-canvas-org--close ()
  "Revoke this buffer's graph and its restricted browser operations."
  (when (and gptel-canvas-org--active
             (eq (current-buffer) (gptel-canvas-org--graph-source gptel-canvas-org--active)))
    (gptel-canvas-close (gptel-canvas-org--graph-app gptel-canvas-org--active))
    (setq gptel-canvas-org--active nil)))

;;;###autoload
(defun gptel-canvas-org-graph (beg end)
  "Graph complete, visible Org headings in the selected region BEG to END.
Ask to add missing IDs.  Review each dependency or layout edit in Emacs.
Changes stay in the Org buffer for normal undo and saving.  A new
selection disconnects any previous graph for this buffer."
  (interactive (if (use-region-p) (list (region-beginning) (region-end))
                 (user-error "Select at least two Org headings first")))
  (let* ((tick (buffer-chars-modified-tick))
         (entries (gptel-canvas-org--selection beg end))
         (missing (seq-remove #'gptel-canvas-org--entry-id entries))
         (html (with-temp-buffer (insert-file-contents gptel-canvas-org--file) (buffer-string)))
         (graph (make-gptel-canvas-org--graph :source (current-buffer) :entries entries))
         app opened)
    (org-with-wide-buffer
     (gptel-canvas-org--verify entries)
     (mapc #'gptel-canvas-org--check-writable missing))
    (when (and missing
               (not (yes-or-no-p (format "Add IDs to %d selected headings in %s without saving? "
                                         (length missing) (buffer-name)))))
      (user-error "No IDs added"))
    ;; Before IDs exist, two identically titled headings are indistinguishable
    ;; if a deletion collapses a selected marker onto the next line.
    ;; Narrowing or hiding a heading during consent leaves the tick unchanged.
    (unless (and (= tick (buffer-chars-modified-tick))
                 (<= (point-min) beg end (point-max))
                 (seq-every-p (lambda (entry)
                                (not (org-invisible-p (gptel-canvas-org--entry-marker entry))))
                              entries))
      (user-error "Org changed.  Select headings again"))
    (unwind-protect
        (progn
          ;; Launch empty.  A failed launch must leave the Org buffer alone,
          ;; and user edits during launch must not enter our undo group.
          (setq app (gptel-canvas-create
                     :id (concat "org-" (substring (gptel-canvas-http-key) 0 24))
                     :title "Org dependencies" :html html))
          (setf (gptel-canvas-org--graph-app graph) app)
          (save-current-buffer (gptel-canvas-open app))
          (unless (and (= tick (buffer-chars-modified-tick))
                       (<= (point-min) beg end (point-max))
                       (= 1 (gptel-canvas-version app)))
            (user-error "Graph changed during launch.  Select headings again"))
          (org-with-wide-buffer
           (gptel-canvas-org--verify entries)
           (atomic-change-group
             (when missing (gptel-canvas-org--identify entries))
             (gptel-canvas-patch app (gptel-canvas-org--state entries 1) 0)
             ;; No chat owner, no save ID.  Source replacement automatically
             ;; revokes these two operations even if invoked from Lisp.
             (gptel-canvas-add-actions
              app (list (cons "org.dependency" (apply-partially #'gptel-canvas-org--action
                                                               graph 'dependency))
                        (cons "org.position" (apply-partially #'gptel-canvas-org--action
                                                             graph 'position))))))
          (gptel-canvas-org--close)
          (setq gptel-canvas-org--active graph)
          (add-hook 'kill-buffer-hook #'gptel-canvas-org--close nil t)
          (add-hook 'change-major-mode-hook #'gptel-canvas-org--close nil t)
          (setq opened app))
      (when (and app (not opened)) (gptel-canvas-close app)))))

(provide 'gptel-canvas-org)
;;; gptel-canvas-org.el ends here
