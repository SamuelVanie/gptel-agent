;;; gptel-agent-transport.el --- Agent network attempts -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The owner brackets a single gptel send with start/attach, and calls
;; stop before handling its outcome.  Only the private response buffer is
;; observed.  No global gptel filters, sentinels or timeouts are changed.

;;; Code:

(require 'cl-lib)
(require 'gptel-request)
(require 'parse-time)
(require 'subr-x)

(defvar url-callback-function)

(defcustom gptel-agent-network-timeout 120
  "Seconds without incoming data before an Agent model request times out.
The timer covers the network transfer only.  It never limits time for
approval, tool execution, waiting for workers or retry backoff.  Set
to nil to disable inactivity detection."
  :type '(choice (number :tag "Seconds") (const :tag "Disabled" nil))
  :group 'gptel-agent)

(defcustom gptel-agent-retry-delay 1.0
  "Initial backoff in seconds for a transient Agent request failure.
Successive retries double this value up to `gptel-agent-max-retry-delay'.
Each delay is randomized over the upper half of the backoff interval."
  :type 'number
  :group 'gptel-agent)

(defcustom gptel-agent-max-retry-delay 60
  "Upper bound in seconds for Agent's exponential backoff.
A provider's Retry-After minimum can extend the wait beyond this limit."
  :type 'number
  :group 'gptel-agent)

(defun gptel-agent-transport-delay (info retry)
  "Return the delay for one-based RETRY of request INFO.
Use equal jitter over the upper half of the capped exponential delay.
Apply the provider minimum last so jitter can never shorten it."
  (let ((cap (min (max 0 gptel-agent-max-retry-delay)
                  (* (max 0 gptel-agent-retry-delay)
                     (expt 2 (min 1023 (1- retry)))))))
    (max (or (plist-get info :agent-retry-after) 0)
         (* cap (+ 0.5 (/ (random 1000001) 2000000.0))))))

(defun gptel-agent-transport--seconds (value)
  "Parse a Retry-After VALUE in delta seconds or HTTP date form."
  (cond
   ((string-match-p "\\`[0-9]+\\'" value) (string-to-number value))
   ((string-match-p "[0-9][0-9]:[0-9][0-9]:[0-9][0-9]" value)
    (ignore-errors
      (max 0 (ceiling (float-time (time-subtract (date-to-time value) nil))))))))

(defun gptel-agent-transport--retry-after (buffer)
  "Read Retry-After from BUFFER's final HTTP headers before gptel discards it."
  (with-current-buffer buffer
    (save-excursion
      (save-match-data
        (goto-char (point-min))
        (let ((case-fold-search t))
          ;; Skip preliminary, proxy or redirect headers only.  Never
          ;; search the response body for a provider-supplied minimum.
          (while (and (looking-at-p
                       "HTTP/[.0-9]+ +\\(?:[13][0-9][0-9]\\|200 Connection established\\)")
                      (re-search-forward "\r?\n\r?\n" nil t)))
          (when-let* (((looking-at-p "HTTP/[.0-9]+ +[0-9][0-9][0-9]"))
                      (end (save-excursion (re-search-forward "\r?\n\r?\n" nil t)))
                      ((re-search-forward "^Retry-After:[ \t]*\\([^\r\n]+\\)" end t)))
            (gptel-agent-transport--seconds
             (string-trim (match-string-no-properties 1)))))))))

(cl-defstruct gptel-agent-transport--watch
  previous entry timeout timer activity hook)

(defun gptel-agent-transport--entry (fsm watch)
  "Find FSM's registration belonging to WATCH, excluding earlier transfers."
  (or (gptel-agent-transport--watch-entry watch)
      (cl-find-if (lambda (entry)
                    (and (eq (cadr entry) fsm)
                         (not (memq entry (gptel-agent-transport--watch-previous watch)))))
                  gptel--request-alist)))

(defun gptel-agent-transport--buffer (entry)
  "Return the response buffer of gptel registration ENTRY."
  (let ((device (car entry)))
    (if (processp device) (process-buffer device) device)))

(defun gptel-agent-transport-start (fsm)
  "Mark the start of an Agent-owned network attempt for FSM."
  (gptel-agent-transport-stop fsm)
  ;; A synchronous tool can start the next send before the old sentinel
  ;; removes its own entry.  Match by registration identity, not buffer.
  (let ((watch (make-gptel-agent-transport--watch
                :previous (cl-remove-if-not (lambda (entry) (eq (cadr entry) fsm))
                                            gptel--request-alist)
                :timeout gptel-agent-network-timeout)))
    (setf (gptel-fsm-info fsm)
          (plist-put (plist-put (gptel-fsm-info fsm) :agent-retry-after nil)
                     :agent-transport watch))))

(defun gptel-agent-transport-attach (fsm)
  "Observe only the transfer just registered by FSM."
  (when-let* ((watch (plist-get (gptel-fsm-info fsm) :agent-transport))
              ((not (gptel-agent-transport--watch-entry watch)))
              (entry (gptel-agent-transport--entry fsm watch))
              (buffer (gptel-agent-transport--buffer entry))
              ((buffer-live-p buffer)))
    (setf (gptel-agent-transport--watch-entry watch) entry
          (gptel-agent-transport--watch-previous watch) nil)
    (with-current-buffer buffer
      ;; url-retrieve closes over the original FSM and callback.  Even a
      ;; redirect that outlives its response buffer must respect retirement.
      (when (and (bufferp (car entry)) (local-variable-p 'url-callback-function))
        (let ((callback url-callback-function))
          (setq-local url-callback-function
                      (lambda (&rest args)
                        (when (eq watch (plist-get (gptel-fsm-info fsm) :agent-transport))
                          (apply callback args))))))
      (when-let* ((timeout (gptel-agent-transport--watch-timeout watch))
                  ((> timeout 0)))
        (setf (gptel-agent-transport--watch-activity watch) (float-time)
              (gptel-agent-transport--watch-hook watch)
              (lambda (beg end _old)
                (when (< beg end)
                  (setf (gptel-agent-transport--watch-activity watch) (float-time))))
              (gptel-agent-transport--watch-timer watch)
              (run-at-time timeout nil #'gptel-agent-transport--check fsm watch))
        (add-hook 'after-change-functions
                  (gptel-agent-transport--watch-hook watch) nil t)))))

(defun gptel-agent-transport-stop (fsm)
  "Disarm FSM's network timer and keep any provider retry minimum."
  (when-let* ((info (gptel-fsm-info fsm))
              (watch (plist-get info :agent-transport)))
    (plist-put info :agent-transport nil)
    (when-let* ((timer (gptel-agent-transport--watch-timer watch)))
      (cancel-timer timer))
    (when-let* ((entry (gptel-agent-transport--entry fsm watch))
                (buffer (gptel-agent-transport--buffer entry))
                ((buffer-live-p buffer)))
      (when-let* ((hook (gptel-agent-transport--watch-hook watch)))
        (with-current-buffer buffer (remove-hook 'after-change-functions hook t)))
      (plist-put info :agent-retry-after (gptel-agent-transport--retry-after buffer)))))

(defun gptel-agent-transport--check (fsm watch)
  "Expire WATCH only if FSM is still receiving this exact attempt."
  (when (eq watch (plist-get (gptel-fsm-info fsm) :agent-transport))
    (let* ((entry (gptel-agent-transport--watch-entry watch))
           (timeout (gptel-agent-transport--watch-timeout watch))
           (remaining (- (+ (gptel-agent-transport--watch-activity watch) timeout)
                         (float-time))))
      (cond
       ((not (and (memq (gptel-fsm-state fsm) '(WAIT TYPE))
                  (memq entry gptel--request-alist) (eq (cadr entry) fsm)))
        (gptel-agent-transport-stop fsm))
       ((> remaining 0)
        ;; Only reschedule on expiry, not for each streamed token.
        (setf (gptel-agent-transport--watch-timer watch)
              (run-at-time remaining nil #'gptel-agent-transport--check fsm watch)))
       (t
        (gptel-agent-transport-stop fsm)
        (setq gptel--request-alist (delq entry gptel--request-alist))
        ;; gptel-abort looks up a whole buffer and sends ABRT.  Retire
        ;; just this registration and let the ordinary ERRS path retry.
        (let* ((info (gptel-fsm-info fsm))
               (callback (plist-get info :callback)))
          (when (processp (car entry))
            (set-process-filter (car entry) #'ignore)
            (set-process-sentinel (car entry) #'ignore))
          (with-demoted-errors "gptel-agent: transport cleanup failed: %S"
            (funcall (cddr entry)))
          ;; gptel's URL abort closure replaces the callback with ignore.
          (plist-put info :callback callback)
          (plist-put info :status "Network timeout")
          (plist-put info :error
                     (format "Network timeout after %s seconds without data" timeout))
          (gptel--fsm-transition fsm 'ERRS)))))))

(provide 'gptel-agent-transport)
;;; gptel-agent-transport.el ends here
