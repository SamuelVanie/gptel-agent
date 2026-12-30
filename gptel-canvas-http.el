;;; gptel-canvas-http.el --- Loopback transport for browser canvases -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; One Emacs listener, two endpoints, one request per socket.  The
;; static host has no privileges.  Browser RPC requires a per-app key,
;; exact Host and Origin, and a non-simple request.  No file serving,
;; cookies, CORS or generic Lisp evaluation.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defvar gptel-canvas-http--server nil)
(defvar gptel-canvas-http--host nil)
(defvar gptel-canvas-http--page nil)
(defvar gptel-canvas-http--handler nil)
(defvar gptel-canvas-http--clients nil)
(defconst gptel-canvas-http--header-limit 16384)
(defconst gptel-canvas-http--body-limit (* 2 1024 1024))

(defun gptel-canvas-http-key ()
  "Generate a random key using GnuTLS's automatic IV input."
  (let ((bytes (and (fboundp 'gnutls-hash-digest)
                    (gnutls-hash-digest 'SHA256 '(iv-auto 32)))))
    (unless (and bytes (= 32 (length bytes)))
      (user-error "Browser canvases require Emacs with GnuTLS"))
    (mapconcat (lambda (octet) (format "%02x" octet)) bytes "")))

(defun gptel-canvas-http--drop (client)
  "Release the listener's reference to CLIENT."
  (setq gptel-canvas-http--clients (delq client gptel-canvas-http--clients))
  (when-let* ((timer (process-get client 'timeout)))
    (cancel-timer timer)
    (process-put client 'timeout nil))
  (when (process-live-p client) (delete-process client)))

(defun gptel-canvas-http-stop ()
  "Stop serving the current Emacs session and close pending connections."
  (when (process-live-p gptel-canvas-http--server)
    (delete-process gptel-canvas-http--server))
  (mapc #'gptel-canvas-http--drop (copy-sequence gptel-canvas-http--clients))
  (setq gptel-canvas-http--server nil
        gptel-canvas-http--handler nil
        gptel-canvas-http--page nil))

(defun gptel-canvas-http--respond (client status body &optional html)
  "Reply to CLIENT with STATUS and UTF-8 BODY, optionally of type HTML."
  (when (process-live-p client)
    (let ((payload (encode-coding-string body 'utf-8-unix)))
      (unwind-protect
          (process-send-string
           client
           (concat "HTTP/1.1 " status "\r\nConnection: close\r\n"
                   "Cache-Control: no-store\r\nReferrer-Policy: no-referrer\r\n"
                   "X-Content-Type-Options: nosniff\r\nX-Frame-Options: DENY\r\n"
                   "Cross-Origin-Opener-Policy: same-origin\r\n"
                   "Cross-Origin-Resource-Policy: same-origin\r\n"
                   "Content-Security-Policy: default-src 'none'; "
                   "script-src 'unsafe-inline'; style-src 'unsafe-inline'; "
                   "frame-src 'self'; connect-src 'self'; img-src data: blob:; "
                   "font-src data:; base-uri 'none'; form-action 'none'; "
                   "frame-ancestors 'none'\r\n"
                   "Content-Type: " (if html "text/html" "application/json")
                   "; charset=utf-8\r\nContent-Length: "
                   (number-to-string (length payload)) "\r\n\r\n" payload))
        (gptel-canvas-http--drop client)))))

(defun gptel-canvas-http--dispatch (client id key body)
  "Call the host handler with ID, KEY and BODY outside CLIENT's filter."
  (when (process-live-p client)
    (condition-case err
        (gptel-canvas-http--respond
         client "200 OK"
         (json-serialize
          (list (cons 'result
                      (funcall gptel-canvas-http--handler id key
                               (decode-coding-string body 'utf-8-unix))))))
      ((error quit)
       (gptel-canvas-http--respond
        client "400 Bad Request"
        (json-serialize (list (cons 'error (error-message-string err)))))))))

(defun gptel-canvas-http--headers (head)
  "Validate HEAD and return (LENGTH ID KEY) or (0) for the static page."
  (let* ((lines (split-string head "\r\n"))
         (request (pop lines))
         (headers nil))
    (dolist (line lines)
      (unless (string-match "^\\([A-Za-z0-9-]+\\):[ \t]*\\([^\r\n]*\\)$" line)
        (error "Malformed header"))
      (let ((key (downcase (match-string 1 line))))
        (when (assoc key headers) (error "Duplicate header"))
        (push (cons key (string-trim (match-string 2 line))) headers)))
    (cl-flet ((header (key) (cdr (assoc key headers))))
      (unless (and (equal (header "host") gptel-canvas-http--host)
                   (not (header "transfer-encoding")))
        (error "Unexpected host or transfer encoding"))
      (cond
       ((and (equal request "GET / HTTP/1.1") (not (header "content-length")))
        '(0))
       ((and (equal (header "origin") (concat "http://" gptel-canvas-http--host))
             (equal (header "content-type") "application/json")
             (string-match-p "^[0-9]\\{1,7\\}$" (or (header "content-length") ""))
             (string-match-p "^[0-9a-f]\\{64\\}$" (or (header "x-canvas-key") ""))
             (string-match "^POST /api/\\([A-Za-z0-9_-]\\{1,64\\}\\) HTTP/1\\.1$" request))
        (let ((size (string-to-number (header "content-length"))))
          (unless (<= 2 size gptel-canvas-http--body-limit) (error "Invalid size"))
          (list size (match-string 1 request) (header "x-canvas-key"))))
       (t (error "Unsupported request"))))))

(defun gptel-canvas-http--filter (client chunk)
  "Read a bounded request from CLIENT, appending binary CHUNK."
  (unless (process-get client 'done)
    (condition-case nil
        (let ((part (process-get client 'request)))
          (unless part
            (setq chunk (concat (process-get client 'head) chunk))
            (let ((end (string-match "\r\n\r\n" chunk)))
              (when (> (or end (length chunk)) gptel-canvas-http--header-limit)
                (error "Header limit"))
              (if (not end) (process-put client 'head chunk)
                (setq part (gptel-canvas-http--headers (substring chunk 0 end))
                      chunk (substring chunk (+ 4 end)))
                (process-put client 'request part)
                (process-put client 'head nil))))
          (when part
            (let ((size (+ (or (process-get client 'size) 0) (length chunk))))
              (when (> size (car part)) (error "Extra data"))
              (process-put client 'size size)
              (process-put client 'body (cons chunk (process-get client 'body)))
              (when (= size (car part))
                (process-put client 'done t)
                (cancel-timer (process-get client 'timeout))
                (process-put client 'timeout nil)
                (if (zerop size)
                    (gptel-canvas-http--respond client "200 OK" gptel-canvas-http--page t)
                  (run-at-time 0 nil #'gptel-canvas-http--dispatch
                               client (nth 1 part) (nth 2 part)
                               (mapconcat #'identity
                                          (nreverse (process-get client 'body)) "")))))))
      (error
       (gptel-canvas-http--respond client "403 Forbidden"
                                   "{\"error\":\"Invalid browser request\"}")))))

(defun gptel-canvas-http--accept (_server client _message)
  "Install request limits and cleanup on CLIENT."
  (set-process-query-on-exit-flag client nil)
  (if (>= (length gptel-canvas-http--clients) 48)
      (delete-process client)
    (push client gptel-canvas-http--clients)
    (set-process-sentinel
     client (lambda (proc _event)
              (unless (process-live-p proc) (gptel-canvas-http--drop proc))))
    (process-put client 'timeout (run-at-time 8 nil #'gptel-canvas-http--drop client))))

(defun gptel-canvas-http-start (file handler)
  "Serve static shell FILE and delegate authenticated RPC to HANDLER.
Return the base URL.  Only bind the IPv4 loopback interface."
  (unless (process-live-p gptel-canvas-http--server)
    (setq gptel-canvas-http--page
          (with-temp-buffer (insert-file-contents file) (buffer-string))
          gptel-canvas-http--handler handler
          gptel-canvas-http--server
          (make-network-process :name "gptel-canvas" :server t :service t
                                :family 'ipv4 :host "127.0.0.1" :noquery t
                                :coding 'binary :filter-multibyte nil
                                :log #'gptel-canvas-http--accept
                                :filter #'gptel-canvas-http--filter)
          gptel-canvas-http--host
          (format "127.0.0.1:%s" (process-contact gptel-canvas-http--server :service))))
  (concat "http://" gptel-canvas-http--host))

(provide 'gptel-canvas-http)
;;; gptel-canvas-http.el ends here
