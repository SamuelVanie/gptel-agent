;;; gptel-agent-subprocess.el --- Isolated search and web helpers -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(defconst gptel-agent-subprocess--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this installation's worker libraries.")

(defun gptel-agent-subprocess-command (library form &optional executable)
  "Return a clean batch Emacs command loading LIBRARY and evaluating FORM.
Use EXECUTABLE if supplied, otherwise the running Emacs.  Resolve LIBRARY
in this package, whether installed as source or bytecode only."
  ;; The search worker can start in a C locale.  Keep the form ASCII and
  ;; independent of any print limits in the requesting buffer.
  (let ((print-escape-multibyte t) (print-escape-nonascii t)
        (print-level nil) (print-length nil))
    (list (or executable (expand-file-name invocation-name invocation-directory))
          "-Q" "--batch" "-L" gptel-agent-subprocess--directory
          "--eval" "(setq load-prefer-newer t)"
          "-l" (expand-file-name library gptel-agent-subprocess--directory)
          "--eval" (prin1-to-string
                    `(let ((coding-system-for-write 'utf-8-unix)) ,form)))))

(defun gptel-agent-subprocess-stop (process)
  "Detach and stop a directly owned worker PROCESS or pipe, if present."
  (when (processp process)
    (set-process-filter process #'ignore)
    (set-process-sentinel process #'ignore)
    (when (process-live-p process) (delete-process process))))

(provide 'gptel-agent-subprocess)
;;; gptel-agent-subprocess.el ends here
