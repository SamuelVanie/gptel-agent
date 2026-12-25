;;; gptel-agent-tool-identity.el --- Identify package-owned tools -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
(require 'gptel-request)

(defun gptel-agent--builtin-tool-name (tool)
  "Return TOOL's exposed name when it belongs to a gptel-agent category.
Request-local copies retain their category.  Other packages may register
the same exposed name with an entirely different argument schema."
  (when (and tool (member (gptel-tool-category tool)
                          '("gptel-agent" "gptel-agent-result-explorer")))
    (gptel-tool-name tool)))

(defun gptel-agent--find-builtin-tool (name tools)
  "Return NAME's effective tool in TOOLS when it belongs to gptel-agent.
Use gptel's first matching name even when an ambiguous preset contains
another tool with the same name later in the list."
  (let ((tool (cl-find name tools :key #'gptel-tool-name :test #'equal)))
    (and (gptel-agent--builtin-tool-name tool) tool)))

(defun gptel-agent--registered-builtin-tool (name)
  "Return the registered gptel-agent tool named NAME."
  (cl-loop for (_ . entries) in gptel--known-tools
           for tool = (cdr (assoc name entries))
           when (gptel-agent--builtin-tool-name tool) return tool
           finally (error "No registered gptel-agent tool named %s" name)))

(defun gptel-agent--tool-argument-signature (value)
  "Return VALUE with JSON object fields ordered for exact comparison.
gptel decodes JSON objects as keyword plists and arrays as vectors.
Preserve every field and value, including array order, without modifying VALUE."
  (cond
   ((consp value)
    (sort (cl-loop for (key val) on value by #'cddr
                   collect (cons key (gptel-agent--tool-argument-signature val)))
          (lambda (a b) (string< (symbol-name (car a))
                                (symbol-name (car b))))))
   ((vectorp value)
    (vconcat (mapcar #'gptel-agent--tool-argument-signature value)))
   (t value)))

(defun gptel-agent--tool-signature (name args)
  "Return a signature containing NAME and every argument in ARGS.
Only JSON object field order is ignored; argument values remain exact."
  (cons name (gptel-agent--tool-argument-signature args)))

(provide 'gptel-agent-tool-identity)
;;; gptel-agent-tool-identity.el ends here
