;;; gptel-agent-plan-parse.el --- Read a text plan for review -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Extract a projection, never rewrite the handoff.  File references here
;; are untrusted candidates.  Reading a plan does no filesystem I/O.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst gptel-agent-plan--heading
  (rx string-start (* blank) (group (or (+ "#") (+ "*"))) (+ blank)
      (group (+ nonl)) string-end))

(defconst gptel-agent-plan--step
  (rx string-start (or "S" (seq "Step" (+ blank) (opt "S"))) (group (+ digit)) (* "*")
      (or string-end (seq (or blank (any ":.)—–-")) (* (any " \t:.)—–-"))))
      (group (* nonl)) string-end))

(defconst gptel-agent-plan--label
  (rx string-start (* blank) (opt (any "*+-") (+ blank)) (* (any "*_"))
      (group (or "After" "Today" "Proposed" "Related" "Check" "Checks"
                 "Risk" "Risks" "Gap" "Gaps" "Status"))
      (* (any "*_")) (* blank) ":" (* (any "*_")) (* blank)
      (group (* nonl)) string-end))

(defun gptel-agent-plan--fence (line)
  "Return the closing pattern if LINE starts a Markdown or Org block."
  (cond
   ((string-match (rx string-start (* blank)
                      (group (or (>= 3 "`") (>= 3 "~")))) line)
    (let ((mark (match-string 1 line)))
      (concat "^[ \t]*" mark (substring mark 0 1) "*[ \t]*$")))
   ((string-match (rx string-start (* blank) "#+begin_"
                      (group (+ (any alnum "_-"))) (or blank string-end)) line)
    (concat "^[ \t]*#\\+end_" (match-string 1 line) "[ \t]*$"))))

(defconst gptel-agent-plan--citation
  ;; Match a whole quoted token even if it is not a valid reference.
  ;; Never reinterpret its suffix as a separate relative filename.
  (rx (or string-start blank (any "([<"))
      (or (seq (group (or (seq "`" (* (not (any "`"))) (or "`" string-end))
                          (seq "=" (* (not (any "="))) (or "=" string-end))
                          (seq "~" (* (not (any "~"))) (or "~" string-end))))
               (opt ":" (group (repeat 1 9 digit))))
          (seq (group (+ (any alnum "_+@./-"))) ":" (group (repeat 1 9 digit))
               (or string-end blank (any ",.;:)>]—–-"))))))

(defun gptel-agent-plan--citations (line)
  "Return file and line candidates from one non-code LINE."
  (let ((pos 0) refs)
    (while (string-match gptel-agent-plan--citation line pos)
      (let ((token (match-string 1 line))
            (path (match-string 3 line))
            (number (or (match-string 2 line) (match-string 4 line))))
        (setq pos (or (match-end 4) (match-end 0)))
        (when (and token (> (length token) 2)
                   (= (aref token 0) (aref token (1- (length token)))))
          (let ((value (substring token 1 -1)))
            (cond
             (number (setq path value))
             ((string-match (rx string-start (group (+ (not (any ":")))) ":"
                                (group (repeat 1 9 digit))
                                (opt (any ":—–-") (+ digit)) string-end)
                            value)
              (setq path (match-string 1 value) number (match-string 2 value))))))
        (when (and path number (> (string-to-number number) 0))
          (push `((path . ,path) (line . ,(string-to-number number))) refs))))
    (nreverse refs)))

(defun gptel-agent-plan--join (lines)
  "Combine reversed LINES, trimming only outer whitespace."
  (string-trim (string-join (nreverse lines) "\n")))

(defun gptel-agent-plan--finish (step)
  "Convert STEP's reversed fields to strings and arrays for the viewer."
  (dolist (key '(note today proposed related check risk))
    (setf (alist-get key step) (gptel-agent-plan--join (alist-get key step))))
  (dolist (key '(after todayRefs relatedRefs))
    (setf (alist-get key step) (vconcat (delete-dups (nreverse (alist-get key step))))))
  step)

(defun gptel-agent-plan--field (label)
  "Map a recognized LABEL to its step field."
  (pcase (downcase label)
    ("after" 'after) ("today" 'today) ("proposed" 'proposed)
    ("related" 'related) ((or "check" "checks") 'check)
    ("status" 'note) (_ 'risk)))

(defun gptel-agent-plan-parse (text)
  "Parse Markdown or Org plan TEXT into a JSON-ready symbol alist.
Return an empty steps vector for an unstructured handoff.  Callers
retain the original text, including any unrecognized or partial fields."
  (let ((case-fold-search t)
        (seen (make-hash-table :test #'equal))
        title status overview footer step depth field steps fence warning)
    (dolist (line (split-string (substring-no-properties text) "\r?\n"))
      (let* ((heading (and (not fence) (not (string-match-p gptel-agent-plan--label line))
                           (string-match gptel-agent-plan--heading line)
                           (match-string 2 line)))
             (level (and heading (length (match-string 1 line))))
             (name (and heading (string-trim heading "[* \t]+" "[*# \t]+"))))
        (cond
         ((and name (string-match gptel-agent-plan--step name))
          (let* ((id (concat "S" (match-string 1 name)))
                 (label (match-string 2 name))
                 (count (1+ (gethash id seen 0))))
            (when step (push (gptel-agent-plan--finish step) steps))
            (puthash id count seen)
            (when (> count 1)
              (setq warning "Steps share an ID. Check the original plan."
                    id (format "%s-%d" id count)))
            (setq step `((id . ,id) (title . ,label)) depth level field 'note)))
         (t
          (when (and step level (<= level depth))
            (push (gptel-agent-plan--finish step) steps)
            (setq step nil))
          (cond
           ((not step)
            (cond
             (steps (push line footer))
             ((and name (not title)
                   (string-match (rx string-start (opt (group "Draft") (+ blank))
                                     "Plan" (* blank) ":" (* blank) (group (* nonl))) name))
              (setq title (match-string 2 name)
                    status (or status (match-string 1 name))))
             (t
              (when (and (not fence) (string-match gptel-agent-plan--label line)
                         (equal "status" (downcase (match-string 1 line))))
                (setq status (match-string 2 line)))
              (push line overview))))
           (t
            (when (and (not fence) (string-match gptel-agent-plan--label line))
              (setq field (gptel-agent-plan--field (match-string 1 line))
                    line (match-string 2 line)))
            (if (eq field 'after)
                (unless fence
                  (let ((pos 0))
                    (while (string-match "\\bS[0-9]+\\b" line pos)
                      (push (upcase (match-string 0 line)) (alist-get 'after step))
                      (setq pos (match-end 0)))))
              (push line (alist-get field step)))
            (when (and (not fence) (memq field '(today related)))
              (dolist (ref (gptel-agent-plan--citations line))
                (push ref (alist-get (if (eq field 'today) 'todayRefs 'relatedRefs) step))))))
          (setq fence (if fence (unless (string-match-p fence line) fence)
                        (gptel-agent-plan--fence line)))))))
    (when step (push (gptel-agent-plan--finish step) steps))
    `((title . ,(if (string-blank-p (or title "")) "Plan" title))
      (status . ,(or status "For review"))
      (overview . ,(gptel-agent-plan--join overview))
      (footer . ,(gptel-agent-plan--join footer))
      (steps . ,(vconcat (nreverse steps)))
      (warning . ,(or warning (and fence "Unclosed code block. Check the original plan.") "")))))

(provide 'gptel-agent-plan-parse)
;;; gptel-agent-plan-parse.el ends here
