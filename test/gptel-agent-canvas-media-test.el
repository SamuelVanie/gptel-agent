;;; gptel-agent-canvas-media-test.el --- Screenshot continuations -*- lexical-binding: t; -*-

(require 'gptel-agent-canvas-test)
(require 'gptel-agent-canvas-media)

(defconst gptel-agent-canvas-media-test--png
  (base64-decode-string (substring gptel-agent-canvas-test--image
                                   (length "data:image/png;base64,"))))

(ert-deftest gptel-agent-canvas-media-sends-provider-image-after-tool-results ()
  (dolist (make '(gptel-make-openai gptel-make-openai-responses
                  gptel-make-anthropic gptel-make-gemini))
    (gptel-agent-canvas-test--send
      (setq-local gptel-backend (funcall make "canvas-media" :key "unused" :host "example.invalid"
                                         :models '((canvas-media :capabilities (media tool-use)
                                                                 :mime-types ("image/png"))))
                  gptel-model 'canvas-media gptel-confirm-tool-calls nil
                  gptel-context nil gptel-use-context nil)
      (gptel-agent-canvas-enable)
      (insert "@user\nWhat is visible?")
      (gptel-send)
      (let* ((info (gptel-fsm-info fsm))
             (tool (gptel-agent--find-builtin-tool "Canvas" (plist-get info :tools)))
             (encoded (base64-encode-string gptel-agent-canvas-media-test--png t))
             (result "{\"captured\":true}")
             (encode (symbol-function 'gptel--base64-encode))
             path)
        ;; Simulate the asynchronous browser callback only.  Use the real
        ;; request's parser, tool handlers and transport boundary.
        (setf (gptel-tool-function tool)
              (lambda (done &rest _)
                (with-temp-buffer
                  (gptel-agent-canvas-media-attach
                   fsm gptel-agent-canvas-media-test--png "Canvas view" #'always result)
                  (funcall done result))))
        (cl-letf (((symbol-function 'gptel--base64-encode)
                   (lambda (file) (setq path file) (funcall encode file))))
          (gptel-agent-workers-test--tool fsm "Canvas" '(:action "screenshot" :id "demo")))
        (should path)
        (should-not (file-exists-p path))
        (should-not (plist-get info :agent-canvas-media))
        (should-not (string-search encoded (buffer-string)))
        (should-not gptel-context)
        (let* ((data (plist-get info :data))
               (messages (or (plist-get data :input) (plist-get data :contents)
                             (plist-get data :messages)))
               (last (aref messages (1- (length messages))))
               (previous (aref messages (- (length messages) 2)))
               (part (aref (or (plist-get last :content) (plist-get last :parts)) 0)))
          (should (string-search "captured" (prin1-to-string previous)))
          (should (equal "user" (plist-get last :role)))
          (should (string-search "Canvas view" (prin1-to-string last)))
          (should (equal
                   (pcase make
                     ('gptel-make-openai (map-nested-elt part '(:image_url :url)))
                     ('gptel-make-openai-responses (plist-get part :image_url))
                     ('gptel-make-anthropic (map-nested-elt part '(:source :data)))
                     ('gptel-make-gemini (map-nested-elt part '(:inline_data :data))))
                   (if (memq make '(gptel-make-openai gptel-make-openai-responses))
                       gptel-agent-canvas-test--image encoded))))
        (gptel-agent-workers-test--answer fsm "Reviewed")
        (should-not (string-search encoded (buffer-string)))))))

(ert-deftest gptel-agent-canvas-media-drops-cancelled-expired-or-redacted-images ()
  (dolist (case '(cancelled expired redacted changed-model incompatible))
    (let* ((backend (gptel-make-openai "media" :key "unused"
                                       :models '((media-model :capabilities (media)
                                                              :mime-types ("image/png")))))
           (info (list :model (if (eq case 'incompatible) 'text-only 'media-model)
                       :backend backend :buffer (current-buffer)
                       :data (list :messages []) :tool-use
                       (list (list :name "Canvas" :result (if (eq case 'redacted) "hidden" "ok")))))
           (fsm (gptel-make-fsm :state 'TOOL :info info :handlers '((WAIT) (ABRT)))))
      (cl-flet ((attach ()
                  (gptel-agent-canvas-media-attach
                   fsm gptel-agent-canvas-media-test--png "Canvas view"
                   (lambda () (not (eq case 'expired))) "ok")))
        (if (eq case 'incompatible)
            (should-error (attach) :type 'user-error)
          (attach)
          (when (eq case 'changed-model) (plist-put info :model 'text-only))
          (gptel--fsm-transition fsm (if (eq case 'cancelled) 'ABRT 'WAIT))))
      (should-not (plist-get info :agent-canvas-media))
      (should (equal (plist-get info :data) '(:messages []))))))

(provide 'gptel-agent-canvas-media-test)
;;; gptel-agent-canvas-media-test.el ends here
