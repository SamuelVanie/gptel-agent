;;; gptel-agent-transport-test.el --- Agent network attempts -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'gptel)
(require 'gptel-openai)
(require 'gptel-agent-transport)

(defvar url-callback-function)
(defvar url-http-end-of-headers)
(defvar url-http-response-status)

(defun gptel-agent-transport-test--open (fsm mode)
  "Register a local pipe or URL buffer, keeping gptel's handlers for MODE."
  (gptel-agent-transport-start fsm)
  (if (eq mode 'url)
      (cl-letf (((symbol-function 'url-retrieve)
                 (lambda (_url callback &rest _)
                   (with-current-buffer (generate-new-buffer " *agent-test-url*")
                     (setq-local url-callback-function callback)
                     (current-buffer)))))
        (gptel--url-get-response fsm))
    (let* ((buffer (generate-new-buffer " *agent-test-curl*"))
           (process (make-pipe-process
                     :name "agent-test-curl" :noquery t :buffer buffer
                     :filter (and (eq mode 'stream) #'gptel-curl--stream-filter)
                     :sentinel (if (eq mode 'stream) #'gptel-curl--stream-cleanup
                                 #'gptel-curl--sentinel))))
      (plist-put (gptel-fsm-info fsm) :uuid (process-name process))
      (setf (alist-get process gptel--request-alist)
            (cons fsm (lambda ()
                        (set-process-sentinel process #'ignore)
                        (delete-process process)
                        (kill-buffer buffer))))))
  (gptel-agent-transport-attach fsm)
  (caar gptel--request-alist))

(defmacro gptel-agent-transport-test--with-attempt (mode &rest body)
  "Evaluate BODY during a mock request of MODE using real gptel handlers."
  (declare (indent 1))
  `(let* ((gptel--request-alist nil)
          (gptel-log-level nil)
          (info (list :buffer (current-buffer) :callback (lambda (_response _info))
                      :backend (gptel-make-openai "test-transport" :models '(test)
                                                  :host "example.invalid" :key "unused")
                      :model 'test :data '(:messages [])))
          (errors 0)
          (fsm (gptel-make-fsm
                :state 'WAIT :info info
                :handlers (list (list 'ERRS (lambda (request)
                                              (cl-incf errors)
                                              (gptel-agent-transport-stop request))))))
          (device (gptel-agent-transport-test--open fsm ,mode)))
     (unwind-protect
         (progn ,@body)
       (gptel-agent-transport-stop fsm)
       (dolist (entry gptel--request-alist) (funcall (cddr entry))))))

(ert-deftest gptel-agent-transport-retry-after-real-http-errors ()
  ;; Header extraction must work even with the watchdog disabled.
  (let ((gptel-agent-network-timeout nil)
        (gptel-agent-max-retry-delay 5)
        (gptel-agent-retry-delay 1))
    (dolist (mode '(stream curl url))
      (ert-info ((format "Transport %s" mode))
        (gptel-agent-transport-test--with-attempt mode
          (let ((headers "HTTP/2 429 Too Many Requests\r\nrEtRy-AfTeR: 120\r\n\r\n")
                (body "{\"error\":{\"message\":\"Please slow down\"}}"))
            (if (eq mode 'url)
                (with-current-buffer device
                  (insert headers)
                  (setq-local url-http-end-of-headers (point)
                              url-http-response-status 429)
                  (insert body)
                  (goto-char (point-min))
                  (funcall url-callback-function nil))
              (let ((sentinel (process-sentinel device)))
                (funcall (process-filter device) device (substring headers 0 25))
                (funcall (process-filter device) device
                         (format "%s%s(%s . %d)" (substring headers 25)
                                 body (process-name device) (length headers)))
                (set-process-sentinel device #'ignore)
                (delete-process device)
                (cl-letf (((symbol-function 'process-exit-status) (lambda (_) 0))
                          ((symbol-function 'process-status) (lambda (_) 'exit)))
                  (funcall sentinel device "finished\n"))))
            (should (= errors 1))
            (should (equal (plist-get info :http-status) "429"))
            (should (= 120 (gptel-agent-transport-delay info 1)))
            (should-not gptel--request-alist)
            (gptel-agent-transport-start fsm)
            (should (<= (gptel-agent-transport-delay info 1) 5))))))))

(ert-deftest gptel-agent-transport-only-final-http-headers-count ()
  (dolist (value '("invalid" "-1" "3.5" "Fri, 31 Dec 9999 23:59:59 GMT"))
    (gptel-agent-transport-test--with-attempt 'curl
      (with-current-buffer (process-buffer device)
        (insert "HTTP/1.1 100 Continue\r\nRetry-After: 500\r\n\r\n"
                "HTTP/2 503\r\nRetry-After: " value "\r\n\r\n"
                "HTTP/2 503\r\nRetry-After: 900\r\n\r\n"))
      (gptel-agent-transport-stop fsm)
      (if (string-prefix-p "Fri" value)
          (should (> (plist-get info :agent-retry-after) 900))
        (should-not (plist-get info :agent-retry-after))))))

(ert-deftest gptel-agent-transport-bounded-jitter ()
  (let ((gptel-agent-retry-delay 2)
        (gptel-agent-max-retry-delay 10))
    (dolist (case '((1 1 2) (2 2 4) (3 4 8) (4 5 10) (1000 5 10)))
      (let ((delays (cl-loop repeat 20 collect
                             (gptel-agent-transport-delay nil (car case)))))
        (should (< (apply #'min delays) (apply #'max delays)))
        (should (<= (cadr case) (apply #'min delays)
                    (apply #'max delays) (caddr case)))))))

(defun gptel-agent-transport-test--fire (timer)
  "Run TIMER once without waiting for wall time."
  (cancel-timer timer)
  (apply (timer--function timer) (timer--args timer)))

(ert-deftest gptel-agent-transport-timeout-is-request-local ()
  (dolist (mode '(stream curl url))
    (gptel-agent-transport-test--with-attempt mode
      (let* ((watch (plist-get info :agent-transport))
             (timer (gptel-agent-transport--watch-timer watch))
             (other (gptel-make-fsm :state 'WAIT :info (list :buffer (current-buffer))))
             (second (gptel-agent-transport-test--open other 'curl)))
        (unwind-protect
            (progn
              ;; Raw bytes also count before the parser has produced text.
              (setf (gptel-agent-transport--watch-activity watch) 0)
              (if (bufferp device) (with-current-buffer device (insert "HTTP/2 200\r\n\r\n"))
                (funcall (process-filter device) device "HTTP/2 200\r\n\r\n"))
              (gptel-agent-transport-test--fire timer)
              (should (= errors 0))
              (should (assq device gptel--request-alist))
              (setq timer (gptel-agent-transport--watch-timer watch))
              (setf (gptel-agent-transport--watch-activity watch) 0)
              (gptel-agent-transport-test--fire timer)
              (should (eq (gptel-fsm-state fsm) 'ERRS))
              (should (string-match-p "timeout" (plist-get info :error)))
              (should-not (assq device gptel--request-alist))
              (should-not (if (bufferp device) (buffer-live-p device)
                            (process-live-p device)))
              (should (assq second gptel--request-alist))
              (should (eq (gptel-fsm-state other) 'WAIT))
              (should-not (plist-get info :agent-transport))
              (gptel-agent-transport-test--fire timer)
              (should (= errors 1)))
          (gptel-agent-transport-stop other))))))

(ert-deftest gptel-agent-transport-retired-attempt-cannot-stop-successor ()
  (gptel-agent-transport-test--with-attempt 'stream
    (let* ((watch (plist-get info :agent-transport))
           (timer (gptel-agent-transport--watch-timer watch)))
      (setf (gptel-agent-transport--watch-activity watch) 0)
      (gptel-agent-transport-stop fsm)
      ;; Synchronous tool completion starts another request while the
      ;; previous curl sentinel still owns its registration.
      (let* ((next (gptel-agent-transport-test--open fsm 'curl))
             (new-watch (plist-get info :agent-transport)))
        (gptel-agent-transport-test--fire timer)
        (should (process-live-p next))
        (setf (gptel-agent-transport--watch-activity new-watch) 0)
        (gptel-agent-transport-test--fire (gptel-agent-transport--watch-timer new-watch))
        (should (= errors 1))
        (should-not (process-live-p next))
        (should (process-live-p device))))))

(ert-deftest gptel-agent-transport-suppresses-late-url-callbacks ()
  (gptel-agent-transport-test--with-attempt 'url
    (let* ((original (plist-get info :callback))
           (callback (buffer-local-value 'url-callback-function device))
           (watch (plist-get info :agent-transport)))
      (setf (gptel-agent-transport--watch-activity watch) 0)
      (gptel-agent-transport-test--fire (gptel-agent-transport--watch-timer watch))
      (should (= errors 1))
      (should (eq (plist-get info :callback) original))
      (setf (gptel-fsm-state fsm) 'WAIT)
      (gptel-agent-transport-test--open fsm 'url)
      ;; A redirected URL could have retained the retired callback.
      (with-temp-buffer (funcall callback nil))
      (should (eq (gptel-fsm-state fsm) 'WAIT))
      (should (= errors 1)))))

(ert-deftest gptel-agent-transport-never-expires-tool-or-approval-waits ()
  (dolist (state '(TPRE TOOL TRET TSTR AGWT ABRT))
    (gptel-agent-transport-test--with-attempt 'stream
      (let ((watch (plist-get info :agent-transport)))
        (setf (gptel-fsm-state fsm) state
              (gptel-agent-transport--watch-activity watch) 0)
        (gptel-agent-transport-test--fire (gptel-agent-transport--watch-timer watch))
        (should (eq (gptel-fsm-state fsm) state))
        (should (process-live-p device))
        (should-not (plist-get info :agent-transport))
        (should (zerop errors))))))

(provide 'gptel-agent-transport-test)
;;; gptel-agent-transport-test.el ends here
