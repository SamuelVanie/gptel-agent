;;; gptel-agent-plan-source.el --- Project source anchors for plan review -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; References live only in Emacs.  Capture metadata when the review opens,
;; read a bounded excerpt on demand, and never send unsaved edits to Canvas.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst gptel-agent-plan-source--max-bytes (* 4 1024 1024))

(cl-defstruct gptel-agent-plan-source--ref root path line file stamp)

(defun gptel-agent-plan-source--resolve (root path)
  "Resolve PATH only if its spelling and real destination lie under ROOT."
  ;; A symlink target can itself look like a TRAMP name.
  (let (file-name-handler-alist)
    (when (and (stringp root) (file-name-absolute-p root)
               (string-suffix-p "/" root) (not (equal root "/"))
               (stringp path) (<= 1 (length path) 4096)
               (not (string-match-p
                     (rx (or (seq bos "~") "//" (any ":\\") control
                             (seq (or bos "/") ".." (or "/" eos))))
                     path)))
      (let* ((name (expand-file-name path root))
             (file (and (string-prefix-p root name) (file-truename name))))
        (and file (string-prefix-p root file) file)))))

(defun gptel-agent-plan-source-capture (root path line)
  "Capture an anchor at LINE of PATH under canonical checkout ROOT.
Return nil for unsafe or unavailable references.  No file content is read."
  (ignore-errors
    (when-let* (((and (integerp line) (> line 0)))
                (file (gptel-agent-plan-source--resolve root path))
                ((not (find-file-name-handler file 'insert-file-contents)))
                (attrs (let (file-name-handler-alist)
                         (and (file-regular-p file) (file-readable-p file)
                              (file-attributes file 'integer))))
                ((null (file-attribute-type attrs)))
                ((<= line (file-attribute-size attrs) gptel-agent-plan-source--max-bytes)))
      (make-gptel-agent-plan-source--ref
       :root root :path path :line line :file file
       :stamp (list (file-attribute-file-identifier attrs)
                    (file-attribute-size attrs)
                    (file-attribute-modification-time attrs)
                    (file-attribute-status-change-time attrs))))))

(defun gptel-agent-plan-source--refresh (ref)
  "Recheck REF against the original checkout and path."
  (gptel-agent-plan-source-capture
   (gptel-agent-plan-source--ref-root ref)
   (gptel-agent-plan-source--ref-path ref)
   (gptel-agent-plan-source--ref-line ref)))

(defun gptel-agent-plan-source--clean-p (file)
  "Whether any visiting buffer for FILE still agrees with disk."
  (let (file-name-handler-alist)
    (if-let* ((buffer (find-buffer-visiting file)))
        (and (not (buffer-modified-p buffer))
             (verify-visited-file-modtime buffer))
      t)))

(defun gptel-agent-plan-source-current-p (ref)
  "Whether REF still points to the same unchanged local source."
  (and (gptel-agent-plan-source--ref-p ref)
       (equal ref (gptel-agent-plan-source--refresh ref))
       (gptel-agent-plan-source--clean-p (gptel-agent-plan-source--ref-file ref))))

(defun gptel-agent-plan-source--lines (file start end)
  "Read lines START to END from FILE as plain UTF-8 without running handlers."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8)
          file-name-handler-alist format-alist after-insert-file-functions)
      (insert-file-contents file nil 0 (1+ gptel-agent-plan-source--max-bytes)))
    (unless (re-search-forward "[^\x01-\uD7FF\uE000-\U0010FFFF]" nil t)
      (goto-char (point-min))
      (forward-line (1- start))
      (cl-loop repeat (1+ (- end start))
               until (eobp)
               collect (let ((limit (+ (point) 2048)) (end (line-end-position)))
                         (if (> end limit)
                             (concat (buffer-substring-no-properties (point) limit) "…")
                           (buffer-substring-no-properties (point) end)))
               do (forward-line 1)))))

(defun gptel-agent-plan-source-excerpt (ref)
  "Read a few lines around REF, flagging changed source.
Return a JSON object with no private paths, including on failure."
  (or (ignore-errors
        (when-let* ((before (gptel-agent-plan-source--refresh ref))
                    (file (gptel-agent-plan-source--ref-file ref))
                    ((equal file (gptel-agent-plan-source--ref-file before)))
                    (line (gptel-agent-plan-source--ref-line ref))
                    (start (max 1 (- line 4)))
                    (lines (gptel-agent-plan-source--lines file start (+ line 4)))
                    ((> (length lines) (- line start)))
                    ((equal before (gptel-agent-plan-source--refresh ref))))
          `((start . ,start) (lines . ,(vconcat lines))
            (stale . ,(if (and (equal before ref) (gptel-agent-plan-source--clean-p file))
                          :false t)))))
      '((error . "Source unavailable or line missing. Check the plan in Emacs."))))

(defun gptel-agent-plan-source-open (ref)
  "Visit the verified line of REF in Emacs without evaluating local variables."
  (unless (eq (alist-get 'stale (gptel-agent-plan-source-excerpt ref)) :false)
    (user-error "Source unavailable or changed. Check the file and reopen the review"))
  (let* ((file (gptel-agent-plan-source--ref-file ref))
         ;; A local binding in the chat would not protect a newly visited
         ;; file.  Bind the defaults from a fresh buffer.
         (buffer (with-temp-buffer
                   (let ((coding-system-for-read 'utf-8)
                         file-name-handler-alist format-alist enable-local-eval
                         enable-local-variables enable-dir-local-variables)
                     (or (find-buffer-visiting file) (find-file-noselect file t))))))
    (unless (gptel-agent-plan-source-current-p ref)
      (user-error "Source changed during navigation"))
    (pop-to-buffer buffer)
    (widen)
    (goto-char (point-min))
    (forward-line (1- (gptel-agent-plan-source--ref-line ref)))))

(provide 'gptel-agent-plan-source)
;;; gptel-agent-plan-source.el ends here
