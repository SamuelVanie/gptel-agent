;;; gptel-agent-draft-test.el --- Reviewed draft and steering tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-agent-draft)
(require 'gptel-agent-canvas-test)

(defmacro gptel-agent-draft-test--live (&rest body)
  "Run BODY during a normal turn with only model transport mocked."
  (declare (indent 0))
  `(save-window-excursion
     (gptel-agent-workers-test--with-chat
       (with-current-buffer parent
         (setq-local gptel-prompt-transform-functions '(gptel-agent--localize-agent-tool))
         (let ((draft (gptel-agent-draft--get parent)))
           (unwind-protect
               (progn
                 (with-current-buffer draft (insert "Review the release"))
                 ,@body)
             (when (buffer-live-p draft) (kill-buffer draft))))))))

(ert-deftest gptel-agent-draft-test-queue-after-success-only-once ()
  (gptel-agent-draft-test--live
    (let ((original (buffer-string)))
      (with-current-buffer draft
        (gptel-agent-draft-queue)
        (should buffer-read-only)
        (should-error (gptel-agent-draft-queue) :type 'user-error))
      (should (equal (buffer-string) original)))
    (let ((pending (buffer-local-value 'gptel-agent-draft--pending draft)))
      (gptel-agent-workers-test--answer fsm "Ready")
      (sleep-for 0.02)
      (gptel-agent-draft--finish draft pending fsm)
      (should (= (length requests) 2))
      (should-not (eq (caar requests) fsm))
      (should (string-search "Review the release" (gptel-agent-workers-test--data (caar requests))))
      (should (zerop (buffer-size draft)))
      (should-not (buffer-local-value 'gptel-agent-draft--pending draft)))))

(ert-deftest gptel-agent-draft-test-abort-error-and-other-draft-preserve-work ()
  (dolist (condition '(abort error unsent narrowed readonly model interrupted))
    (gptel-agent-draft-test--live
      (with-current-buffer draft (gptel-agent-draft-queue))
      (pcase condition
        ('abort (gptel--fsm-transition fsm 'ABRT))
        ('error
         (setf (plist-get (gptel-fsm-info fsm) :error) "Test failure")
         (gptel--fsm-transition fsm 'ERRS))
        (_ (gptel-agent-workers-test--answer fsm "Done")))
      (pcase condition
        ('unsent (goto-char (point-max)) (insert "Private notes"))
        ('narrowed (narrow-to-region 1 4))
        ('readonly (setq buffer-read-only t))
        ('model (setq-local gptel-model 'different))
        ('interrupted (setq gptel--fsm-last (gptel-make-fsm :state 'DONE))))
      (sleep-for 0.02)
      (should (= 1 (length requests)))
      (should-not (string-search "Review the release" (buffer-string)))
      (when (eq condition 'unsent) (should (string-suffix-p "Private notes" (buffer-string))))
      (with-current-buffer draft
        (should-not gptel-agent-draft--pending)
        (should-not buffer-read-only)
        (should (equal (buffer-string) "Review the release"))))))

(ert-deftest gptel-agent-draft-test-edit-and-cancel-invalidate-delivery ()
  (gptel-agent-draft-test--live
    (with-current-buffer draft (gptel-agent-draft-queue))
    (save-current-buffer
      (gptel-agent-draft-edit)
      (should (eq (current-buffer) draft))
      (should-not gptel-agent-draft--pending)
      (goto-char (point-max))
      (insert " again")
      (gptel-agent-draft-queue))
    (gptel-agent-draft-cancel)
    (gptel-agent-workers-test--answer fsm "Complete")
    (sleep-for 0.02)
    (should (= 1 (length requests)))
    (with-current-buffer draft (should (equal (buffer-string) "Review the release again")))))

(ert-deftest gptel-agent-draft-test-steer-after-a-real-tool-call ()
  (gptel-agent-draft-test--live
    (with-current-buffer draft (gptel-agent-draft-steer))
    (gptel-agent-workers-test--tool fsm "WorkerTestTool" nil)
    (should (= 1 (length requests)))
    (funcall tool-callback "Done")
    (sleep-for 0.02)
    (should (= 2 (length requests)))
    (should (eq (caar requests) fsm))
    (should (string-search "Review the release" (gptel-agent-workers-test--data fsm)))
    (should (zerop (buffer-size draft)))
    (gptel-agent-workers-test--answer fsm "Done")
    (sleep-for 0.02)
    (should (= 2 (length requests)))))

(ert-deftest gptel-agent-draft-test-steer-retained-without-next-tool ()
  (dolist (end '(abort no-tool cancel))
    (gptel-agent-draft-test--live
      (with-current-buffer draft (gptel-agent-draft-steer))
      (pcase end
        ('abort (gptel--fsm-transition fsm 'ABRT))
        ('no-tool (gptel-agent-workers-test--answer fsm "Ready"))
        ('cancel (gptel-agent-draft-cancel)
                 (gptel-agent-workers-test--tool fsm "WorkerTestTool" nil)
                 (funcall tool-callback "Done")))
      (sleep-for 0.02)
      (should-not (string-search "Review the release" (buffer-string)))
      (with-current-buffer draft
        (should-not gptel-agent-draft--pending)
        (should (equal (buffer-string) "Review the release"))))))

(ert-deftest gptel-agent-draft-test-source-drift-captured-latest-and-remove ()
  (gptel-agent-draft-test--live
    (gptel-agent-workers-test--answer fsm "Ready")
    (with-temp-buffer
      (insert "hidden\nquote here\nprivate")
      (let ((ref (gptel-agent-draft--capture 8 18)))
        (gptel-agent-draft--add parent ref)
        (goto-char 8) (insert "new ")
        (with-current-buffer draft
          (should (string-search "lines 2–2, buffer revision" (buffer-string)))
          (should-not (string-search "hidden" (buffer-string)))
          (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?l)))
            (should-error (gptel-agent-draft-send) :type 'user-error))
          (should (string-search "> new quote here" (buffer-string)))
          (cl-letf (((symbol-function 'completing-read) (lambda (_ items &rest _) (caar items))))
            (gptel-agent-draft-remove))
          (should (equal (buffer-string) "Review the release")))
        (gptel-agent-draft--add parent ref)))
    (with-current-buffer draft
      (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?c)))
        (gptel-agent-draft-send)))
    (should (= 2 (length requests)))
    (should (string-search "> quote here" (buffer-string)))
    (should-not (string-search "new quote" (buffer-string)))))

(ert-deftest gptel-agent-draft-test-org-heading-and-late-changes ()
  (gptel-agent-draft-test--live
    (with-temp-buffer
      (org-mode)
      (insert "* Release\nBody should stay private\n** Secret\n")
      (goto-char (point-min))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (buffer-name parent)))
                ((symbol-function 'pop-to-buffer) #'identity))
        (gptel-agent-add-to-draft))
      (with-current-buffer draft
        (should (string-search "> * Release" (buffer-string)))
        (should-not (string-search "private" (buffer-string)))
        (should-not (string-search "Secret" (buffer-string)))
        (gptel-agent-draft-queue))
      (insert "Changed")
      (gptel-agent-workers-test--answer fsm "Ready")
      (sleep-for 0.02)
      (should (= 1 (length requests)))
      (should-not (buffer-local-value 'gptel-agent-draft--pending draft)))))

(defmacro gptel-agent-draft-test--with-board (&rest body)
  "Run BODY in a main chat with an attached in-memory board."
  (declare (indent 0))
  `(save-window-excursion
     (gptel-agent-canvas-test--chat
       (gptel-agent-canvas-enable)
       (let* ((chat (current-buffer))
              (app (gptel-canvas-create :id "demo" :title "Review" :owner chat :html "<p/>"
                     :state '((marks . [((id . "a") (kind . "label") (text . "Release")
                                         (private . "hidden"))
                                        ((id . "b") (text . "unselected"))]))))
              (args '((message . "Review these") (ids . ["a"]) (revision . 1)))
              (draft (gptel-agent-draft--get chat)))
         (unwind-protect (progn ,@body)
           (when (buffer-live-p draft) (kill-buffer draft)))))))

(ert-deftest gptel-agent-draft-test-canvas-approval-during-live-chat ()
  (gptel-agent-draft-test--with-board
    (insert "User text")
    (setq-local gptel--fsm-last (gptel-make-fsm :state 'TOOL))
    (cl-letf (((symbol-function 'gptel-send) (lambda (&rest _) (ert-fail "Unexpected send")))
              ((symbol-function 'yes-or-no-p) #'ignore))
      (should-error (gptel-agent-draft-from-canvas app args) :type 'user-error)
      (should (zerop (buffer-size draft)))
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (should (alist-get 'drafted (gptel-agent-draft-from-canvas app args))))
      (should (equal (buffer-string) "User text"))
      (with-current-buffer draft
        (should (string-search "Canvas demo, version 1, revision 1" (buffer-string)))
        (should (string-search "Release" (buffer-string)))
        (should-not (string-search "hidden" (buffer-string)))
        (should-not (string-search "unselected" (buffer-string)))
        (should-error (gptel-agent-draft-send) :type 'user-error))
      (setq gptel--fsm-last nil)
      (with-current-buffer draft (should-error (gptel-agent-draft-send) :type 'user-error))
      (should (equal (buffer-string) "User text")))))

(ert-deftest gptel-agent-draft-test-canvas-reject-races-and-bad-input ()
  (gptel-agent-draft-test--with-board
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (_) (gptel-canvas-patch app '((updated . t))) t)))
      (should-error (gptel-agent-draft-from-canvas app args) :type 'user-error)
      (should-error (gptel-agent-draft-from-canvas app args) :type 'user-error))
    (dolist (ids (list ["unknown"] (make-vector 21 "a") "a" [12]))
      (should-error (gptel-agent-draft-from-canvas app `((message . "") (ids . ,ids) (revision . 2)))
                    :type 'user-error))
    (should (zerop (buffer-size draft)))))

(ert-deftest gptel-agent-draft-test-png-only-on-explicit-send ()
  (gptel-agent-draft-test--with-board
    (setq-local gptel-backend (gptel-make-openai "draft-vision" :host "example.invalid"
                                :key "unused"
                                :models '((draft-png :capabilities (media) :mime-types ("image/png"))))
                gptel-model 'draft-png gptel-use-curl t gptel-stream nil
                gptel-use-context nil gptel-context nil)
    (let ((gptel-post-request-hook nil) (gptel-post-response-functions nil) data)
      (cl-letf (((symbol-function 'gptel--update-status) #'ignore)
                ((symbol-function 'gptel-curl-get-response)
                 (lambda (request) (push (gptel-agent-workers-test--data request) data)))
                ((symbol-function 'gptel--url-get-response)
                 (lambda (_) (ert-fail "Unexpected URL transport")))
                ((symbol-function 'yes-or-no-p) #'always))
        (gptel-agent-draft-from-canvas
         app (cons (cons 'image gptel-agent-canvas-test--image) args))
        (should-not data)
        (with-current-buffer draft
          (should-not (string-search "base64" (buffer-string)))
          (should-error (gptel-agent-draft-queue) :type 'user-error)
          (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
            (should-error (gptel-agent-draft-send) :type 'user-error))
          (should-not data)
          (gptel-agent-draft-send))
        (should (= 1 (length data)))
        (should (string-search gptel-agent-canvas-test--image (car data)))
        (should-not gptel-context)
        (should-not (string-search "base64" (buffer-string)))))))

(provide 'gptel-agent-draft-test)
;;; gptel-agent-draft-test.el ends here
