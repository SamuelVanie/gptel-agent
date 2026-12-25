;;; gptel-agent-test-results.el --- Saved result fixtures -*- lexical-binding: t; -*-

(require 'gptel-agent)

(defun gptel-agent-test--create-result (owner text &optional query tool limit)
  "Create a real result for OWNER containing TEXT, optionally capped at LIMIT.
Supply QUERY to publish it for TOOL.  Otherwise leave the spool active."
  (let* ((tool (or tool "test"))
         (result (gptel-agent--create-tool-result tool))
         (file (car result))
         (identity (cdr result))
         saved)
    (unwind-protect
        (progn
          (gptel-agent--result-register file identity (gptel-agent--tool-result-owner owner) limit)
          (when text (gptel-agent--result-append file text))
          (when query
            (gptel-agent--result-publish file query tool (length text) (1+ (cl-count ?\n text))))
          (setq saved file))
      (unless saved
        (if (gptel-agent--result-resource file)
            (gptel-agent--result-forget file)
          (gptel-agent--delete-tool-result file identity))))))

(provide 'gptel-agent-test-results)
;;; gptel-agent-test-results.el ends here
