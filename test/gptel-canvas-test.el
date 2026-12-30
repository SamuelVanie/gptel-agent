;;; gptel-canvas-test.el --- Standalone browser host tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-canvas)

(defmacro gptel-canvas-test--with-app (&rest body)
  "Run BODY with a private app and no listening socket."
  (declare (indent 0))
  `(let ((gptel-canvas--apps (make-hash-table :test #'equal)))
     (skip-unless (gptel-canvas-available-p))
     (cl-letf (((symbol-function 'gptel-canvas-http-stop) #'ignore))
       (let* ((app (gptel-canvas-create :title "Ink" :html "<p>Paper</p>"))
              (id (gptel-canvas-id app))
              (key (gptel-canvas-secret app)))
         (unwind-protect (progn ,@body) (gptel-canvas-close app))))))

(ert-deftest gptel-canvas-host-credentials-and-state ()
  (gptel-canvas-test--with-app
    (should-error (gptel-canvas--api id (gptel-canvas-http-key) "{\"method\":\"load\"}"))
    (should-error (gptel-canvas--api "another" key "{\"method\":\"load\"}"))
    (should-not (string-search key (json-serialize (gptel-canvas-describe app))))
    (let ((data (gptel-canvas--api id key
                 "{\"method\":\"patch\",\"version\":1,\"revision\":0,\"patch\":{\"tags\":[\"é\",false,null]}}")))
      (should (equal (alist-get 'tags (alist-get 'state data)) ["é" :false :null]))
      (should (= (alist-get 'revision data) 1)))
    (should-error (gptel-canvas-patch app '((tags . [])) 0))
    (should-error (gptel-canvas-patch app '((tags . [])) :null))
    (should-error (gptel-canvas-patch app [5]))
    (should (= 1 (gptel-canvas-revision app)))
    (gptel-canvas-close app)
    (should-error (gptel-canvas--api id key '((method . "load"))))))

(ert-deftest gptel-canvas-host-validates-browser-headers ()
  (let* ((gptel-canvas-http--host "127.0.0.1:1234")
         (post (concat "POST /api/ink HTTP/1.1\r\nHost: 127.0.0.1:1234\r\n"
                       "Origin: http://127.0.0.1:1234\r\nContent-Type: application/json\r\n"
                       "Content-Length: 2\r\nX-Canvas-Key: " (make-string 64 ?a))))
    (should (equal (gptel-canvas-http--headers post) (list 2 "ink" (make-string 64 ?a))))
    (should (equal '(0) (gptel-canvas-http--headers "GET / HTTP/1.1\r\nHost: 127.0.0.1:1234")))
    (dolist (pair '(("Host: 127" . "Host: 128")
                    ("Origin: http" . "Origin: https")
                    ("Origin: " . "Missing: ")
                    ("Content-Length: 2" . "Content-Length: 3000000")
                    ("application/json" . "text/plain")
                    ("X-Canvas-Key" . "Other")
                    ("/api/ink" . "/private/file")))
      (should-error (gptel-canvas-http--headers (string-replace (car pair) (cdr pair) post))))
    (should-error (gptel-canvas-http--headers (concat post "\r\nContent-Length: 2")))
    (should-error (gptel-canvas-http--headers (concat post "\r\nTransfer-Encoding: chunked")))))

(defconst gptel-canvas-test--poll
  '((method . "poll") (version . 1) (client . "one") (revision . 0)
    (actions . [((name . "draw") (description . "Draw one mark"))])))

(ert-deftest gptel-canvas-host-browser-call-queue ()
  (gptel-canvas-test--with-app
    (gptel-canvas--api id key gptel-canvas-test--poll)
    (let (results)
      (dotimes (_ 2)
        (gptel-canvas-invoke app "draw" nil (lambda (value error) (push (list value error) results))))
      (should-not (gptel-canvas--request-timer (cadr (gptel-canvas-requests app))))
      (let* ((first (alist-get 'request (gptel-canvas--api id key gptel-canvas-test--poll)))
             (reply (cons (cons 'id (alist-get 'id first))
                          '((version . 1) (method . "result") (client . "one") (result . "ok")))))
        (should (equal "draw" (alist-get 'name first)))
        (should-not (alist-get 'request (gptel-canvas--api id key gptel-canvas-test--poll)))
        (should-error (gptel-canvas--api id key (cons '(client . "two") reply)))
        (should-not results)
        (gptel-canvas--api id key reply)
        (should-error (gptel-canvas--api id key reply))
        (should (equal results '(("ok" nil))))
        (should (timerp (gptel-canvas--request-timer (car (gptel-canvas-requests app)))))
        (gptel-canvas-update app "<p>New</p>")
        (should (equal results '((nil "Canvas closed or replaced") ("ok" nil))))
        (should-not (gptel-canvas-requests app))
        (should (alist-get 'reload (gptel-canvas--api id key gptel-canvas-test--poll)))))))

(ert-deftest gptel-canvas-host-grants-are-versioned ()
  (gptel-canvas-test--with-app
    (let ((call '((method . "call") (name . "runner.test") (version . 1))))
      (should-error (gptel-canvas--api id key call))
      (gptel-canvas-add-actions app '(("runner.test" . always)))
      (should (gptel-canvas--api id key call))
      (should-error (gptel-canvas--poll app '((client . "one") (actions .
                               [((name . "runner.test") (description . "shadow"))]))))
      (gptel-canvas-update app "<p>New</p>")
      (should-error (gptel-canvas--api id key call))
      (should-error (gptel-canvas--api id key (cons '(version . 2) call)))
      (should-not (gptel-canvas-extra app)))))

(ert-deftest gptel-canvas-host-saves-only-document-and-data ()
  (gptel-canvas-test--with-app
    (let ((gptel-canvas-directory (make-temp-file "gptel-canvas-test-" t)))
      (unwind-protect
          (progn
            (gptel-canvas-patch app '((message . "déjà vu")))
            (gptel-canvas-add-actions app '(("runner.test" . always)))
            (should (equal id (gptel-canvas-save app)))
            (should-error (gptel-canvas--file "../other"))
            (should-not (string-search key (json-serialize (gptel-canvas--read id))))
            (gptel-canvas-close app)
            (let ((restored (gptel-canvas-restore id nil nil)))
              (should-not (equal key (gptel-canvas-secret restored)))
              (should (equal (gptel-canvas-state app) (gptel-canvas-state restored)))
              (should-not (gptel-canvas--actions restored))
              (should-error (gptel-canvas--api id key '((method . "load"))))
              (gptel-canvas-close restored)))
        (delete-directory gptel-canvas-directory t)))))

(provide 'gptel-canvas-test)
;;; gptel-canvas-test.el ends here
