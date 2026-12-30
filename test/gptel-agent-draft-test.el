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

(ert-deftest gptel-agent-draft-test-startup-error-retry ()
  (dolist (queued '(nil t))
    (gptel-agent-draft-test--live
      (when queued (with-current-buffer draft (gptel-agent-draft-queue)))
      (gptel-agent-workers-test--answer fsm "Done")
      (let ((original (buffer-string)) prompt)
        (set-buffer-modified-p nil)
        (let ((gptel-prompt-transform-functions
               (list (lambda () (setq prompt (current-buffer)) (user-error "Failed transform")))))
          (if queued (sleep-for 0.02)
            (with-current-buffer draft (should-error (gptel-agent-draft-send) :type 'user-error))))
        (should (bufferp prompt))
        (should-not (buffer-live-p prompt))
        (should-not (buffer-modified-p))
        (should (equal original (buffer-string)))
        (should (= (length requests) 1))
        (with-current-buffer draft
          (should-not buffer-read-only)
          (should (equal (buffer-string) "Review the release"))
          (gptel-agent-draft-send)
          (should (zerop (buffer-size))))
        (should (= (length requests) 2))
        (should (= 1 (gptel-agent-workers-test--count "Review the release" (buffer-string))))))))

(ert-deftest gptel-agent-draft-test-worker-transport-failure-retains-draft ()
  (gptel-agent-draft-test--live
    (gptel-agent-workers-test--answer fsm "Done")
    (let ((original (buffer-string)))
      (cl-letf (((symbol-function 'gptel-curl-get-response)
                 (lambda (_) (user-error "Transport unavailable"))))
        (with-current-buffer draft
          (should-error (gptel-agent-draft-send) :type 'user-error)
          (should (equal "Review the release" (buffer-string)))))
      (should (equal original (buffer-string)))
      (with-current-buffer draft (gptel-agent-draft-send))
      (should (= (length requests) 2)))))

(ert-deftest gptel-agent-draft-test-post-launch-error-keeps-sent-text ()
  (gptel-agent-draft-test--live
    (gptel-agent-workers-test--answer fsm "Done")
    ;; Exercise native gptel without Agent's worker error handlers.
    (setq-local gptel-prompt-transform-functions nil)
    (let ((gptel--request-alist nil)
          (gptel-post-request-hook (list (lambda () (user-error "Post-launch error")))))
      (cl-letf (((symbol-function 'gptel-curl-get-response)
                 (lambda (request)
                   (push (cons parent (cons request #'ignore)) gptel--request-alist))))
        (with-current-buffer draft
          (should-error (gptel-agent-draft-send) :type 'user-error)
          (should (zerop (buffer-size))))
        (should gptel--request-alist)
        (should (string-suffix-p "Review the release" (buffer-string)))))))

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

(ert-deftest gptel-agent-draft-test-links-stay-literal-on-next-ordinary-send ()
  (let ((gptel-agent-workers-test--mode #'org-mode)
        (quoted (make-temp-file "agent-quoted-" nil ".txt" "QUOTED-CONTENTS"))
        (ordinary (make-temp-file "agent-ordinary-" nil ".txt" "ORDINARY-CONTENTS")))
    (unwind-protect
        (gptel-agent-draft-test--live
          (gptel-agent-workers-test--answer fsm "Ready")
          (setq-local gptel-track-media t)
          (with-temp-buffer
            (insert (format "[[file:%s]] <file:%s> [example](%s)" quoted quoted quoted))
            (gptel-agent-draft--add parent (gptel-agent-draft--capture 1 (point-max)))
            (with-current-buffer draft
              (should-not (string-match-p gptel-markdown--link-regex (buffer-string)))
              (should (string-search quoted (buffer-string)))
              (gptel-agent-draft-send)))
          (should-not (string-search "QUOTED-CONTENTS" (gptel-agent-workers-test--data (caar requests))))
          (gptel-agent-workers-test--answer (caar requests) "Acknowledged")
          (goto-char (point-max))
          (insert (format "Now read [[file:%s]]" ordinary))
          (gptel-send)
          (let ((data (gptel-agent-workers-test--data (caar requests))))
            (should (string-search "ORDINARY-CONTENTS" data))
            (should (string-search quoted data))
            (should-not (string-search "QUOTED-CONTENTS" data))))
      (delete-file quoted)
      (delete-file ordinary))))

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

(ert-deftest gptel-agent-draft-test-canvas-links-in-message-and-marks ()
  (gptel-agent-draft-test--with-board
    (gptel-canvas-patch app '((marks . [((id . "a") (text . "[[file:demo.txt]]"))])))
    (cl-letf (((symbol-function 'yes-or-no-p) #'always))
      (gptel-agent-draft-from-canvas
       app '((message . "<file:demo.txt> [demo](demo.txt)") (ids . ["a"]) (revision . 2))))
    (with-current-buffer draft
      (should (string-search "[ [file:demo.txt]]" (buffer-string)))
      (should (string-search "< file:demo.txt> [demo] (demo.txt)" (buffer-string))))))

(ert-deftest gptel-agent-draft-test-canvas-ink-and-handwriting ()
  (gptel-agent-draft-test--with-board
    (let ((paths (make-vector 128 [[30 40]])))
      (aset paths 0 (make-vector 1873 [10.5 100]))
      (aset paths 127 [[1200 0]])
      (gptel-canvas-patch
       app `((marks . [((id . "a") (kind . "ink") (color . "lime") (paths . ,paths)
                        (text . "hidden") (points . [[42 43]]))
                       ((id . "b") (kind . "handwriting") (color . "blue")
                        (x . 10) (y . 20) (text . "Plan") (size . 32) (paths . ,paths))]))))
    (let* ((ref (gptel-agent-draft--canvas-ref app ["a" "b"] 2 ""))
           (text (gptel-agent-draft--ref-text ref))
           (marks (json-parse-string (cadr (split-string text "\n> ")) :object-type 'alist))
           (ink (aref marks 0))
           (writing (aref marks 1)))
      (should (< (length text) 512))
      (should (equal (alist-get 'color ink) "lime"))
      (should (= (alist-get 'stroke_count ink) 128))
      (should (= (alist-get 'point_count ink) 2000))
      (should (equal (alist-get 'bounds ink) '((x . 10.5) (y . 0) (x2 . 1200) (y2 . 100))))
      (should-not (alist-get 'text ink))
      (should-not (alist-get 'sample ink))
      (should-not (string-search "paths" text))
      (should (equal (alist-get 'text writing) "Plan"))
      (should (= (alist-get 'size writing) 32)))))

(ert-deftest gptel-agent-draft-test-canvas-reject-malformed-pen-marks ()
  (dolist (paths (list nil [] [[]] ["bad"] [["xy"]] [[[1]]] [[[1 "bad"]]] [[[1201 10]]]
                       (make-vector 129 [[1 2]]) (vector [[1 2]] (make-vector 2000 [1 2]))))
    (should-error (gptel-agent-draft--mark
                   `[((id . "a") (kind . "ink") (paths . ,paths))] "a")
                  :type 'user-error))
  (dolist (bad `((text . ,(make-string 81 ?x)) (size . 161) (size . "32") (x . -1)))
    (let ((mark (copy-alist '((id . "a") (kind . "handwriting")
                              (x . 1) (y . 2) (text . "Plan") (size . 32)))))
      (setf (alist-get (car bad) mark) (cdr bad))
      (should-error (gptel-agent-draft--mark (vector mark) "a") :type 'user-error))))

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

(ert-deftest gptel-agent-draft-test-canvas-wrong-chat-or-revoked-owner ()
  (gptel-agent-draft-test--with-board
    (with-temp-buffer
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_) (ert-fail "Prompted for an unauthorized draft"))))
        (should-error (gptel-agent-draft-from-canvas app args) :type 'user-error)))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) (gptel-agent-canvas-disable) t)))
      (should-error (gptel-agent-draft-from-canvas app args) :type 'user-error))
    (should (zerop (buffer-size draft)))))

(ert-deftest gptel-agent-draft-test-board-inspection-requires-explicit-selection ()
  (gptel-agent-draft-test--with-board
    (let (callback)
      (cl-letf (((symbol-function 'gptel-canvas--choose) (lambda (&rest _) app))
                ((symbol-function 'gptel-canvas-invoke)
                 (lambda (item name request deliver)
                   (should (eq app item))
                   (should (equal "board.inspect" name))
                   (should (eq t (alist-get 'selected request)))
                   (setq callback deliver))))
        (gptel-agent-draft--board chat)
        ;; Earlier board builds ignored {selected:true} and returned every mark.
        (funcall callback '((marks . [((id . "b"))]) (total . 1) (revision . 1)) nil)
        (should (zerop (buffer-size draft)))
        (gptel-agent-draft--board chat)
        (funcall callback '((selected . t) (marks . [((id . "a") (text . "forged"))])
                            (total . 1) (revision . 1)) nil)
        (with-current-buffer draft
          (should (string-search "Release" (buffer-string)))
          (should-not (string-search "forged" (buffer-string)))
          (should-not (string-search "unselected" (buffer-string)))
          (insert "My question"))
        (gptel-canvas-patch app '((marks . [((id . "a") (kind . "label") (text . "Plan Ω 🧩"))])))
        (with-current-buffer draft
          (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?l)))
            (should-error (gptel-agent-draft-send) :type 'user-error))
          (should (string-search "revision 2" (buffer-string)))
          (should (string-search "Plan Ω 🧩" (buffer-string)))
          (should (string-suffix-p "My question" (buffer-string))))))))

(ert-deftest gptel-agent-draft-test-active-region-and-eligibility ()
  (gptel-agent-draft-test--live
    (with-temp-buffer
      (insert "Private\n")
      (push-mark (point) t t)
      (insert "Public")
      (let ((transient-mark-mode t) (mark-active t))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (buffer-name parent)))
                  ((symbol-function 'pop-to-buffer) #'identity))
          (gptel-agent-add-to-draft))))
    (with-current-buffer draft
      (should (string-search "> Public" (buffer-string)))
      (should-not (string-search "Private" (buffer-string))))
    (let ((view (make-indirect-buffer parent " *draft-indirect*" t)))
      (unwind-protect
          (progn
            (should-error (gptel-agent-draft--get view) :type 'user-error)
            (with-current-buffer draft
              (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?c)))
                (gptel-agent-draft-queue)))
            (with-current-buffer view
              (should-error (gptel-agent-draft-cancel) :type 'user-error))
            (should (buffer-local-value 'gptel-agent-draft--pending draft)))
        (kill-buffer view)))
    (setq-local gptel-agent-session-managed-externally t)
    (should-error (gptel-agent-draft--get parent) :type 'user-error)))

(ert-deftest gptel-agent-draft-test-native-steer-abort-before-first-token ()
  (gptel-agent-draft-test--live
    (goto-char (point-max))
    (push-mark (point) t t)
    (insert "New native steering")
    (let ((transient-mark-mode t) (mark-active t))
      (gptel-agent-draft-steer))
    (should (eq (get-char-property (1- (point-max)) 'gptel) 'steer))
    (gptel--fsm-transition fsm 'ABRT)
    (should (string-suffix-p "New native steering" (buffer-string)))
    (should-not (eq (get-char-property (1- (point-max)) 'gptel) 'steer))))

(ert-deftest gptel-agent-draft-test-managed-discussion-uses-own-inbox-and-chat ()
  (save-window-excursion
    (let ((gptel-agent-canvas-enabled t)
          (gptel-canvas--apps (make-hash-table :test #'equal)))
      (cl-letf (((symbol-function 'gptel-canvas-available-p) #'always)
                ((symbol-function 'gptel-canvas-http-stop) #'ignore)
                ((symbol-function 'yes-or-no-p) #'always))
        (gptel-agent-discussion-test--with-chat
          (setq chat (gptel-agent-discussion-test--spawn fsm parent))
          (let* ((child (gptel-agent-discussion--chat-buffer chat))
                 (draft (gptel-agent-draft--get child))
                 (count (length requests)))
            (unwind-protect
                (progn
                  (with-current-buffer child
                    (gptel-agent-canvas-enable)
                    (let ((app (gptel-canvas-create :id "child" :title "Review"
                                                    :owner child :html "<p/>")))
                      (gptel-agent-draft-from-canvas app '((message . "Child prompt")))))
                  (should (= (length requests) count))
                  (gptel-agent-workers-test--answer (gptel-agent-discussion--chat-fsm chat) "Ready")
                  (with-current-buffer child
                    (let ((gptel-agent-discussion--inbox '(held)))
                      (with-current-buffer draft
                        (should-error (gptel-agent-draft-send) :type 'user-error))))
                  (with-current-buffer draft (gptel-agent-draft-send))
                  (should (= (length requests) (1+ count)))
                  (should (eq (car requests) (gptel-agent-discussion--chat-fsm chat)))
                  (should (string-search "Child prompt" (gptel-agent-workers-test--data (car requests)))))
              (kill-buffer draft))))))))

(ert-deftest gptel-agent-draft-test-undo-restores-reference-and-drift-check ()
  (gptel-agent-draft-test--live
    (let ((ref (with-temp-buffer (insert "Quoted") (gptel-agent-draft--capture 1 7))))
      (with-current-buffer draft
        (undo-boundary)
        (gptel-agent-draft--set-refs (list ref))
        (undo-boundary)
        (gptel-agent-draft--set-refs nil)
        (undo-boundary)
        (undo 1)
        (should (eq (car gptel-agent-draft--refs) ref))
        (should (string-search "Quoted" (buffer-string)))
        (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?q)))
          (should-error (gptel-agent-draft-queue) :type 'user-error))
        (should-not gptel-agent-draft--pending)
        (undo-redo 1)
        (should-not gptel-agent-draft--refs)
        (should (equal "Review the release" (buffer-string)))))))

(provide 'gptel-agent-draft-test)
;;; gptel-agent-draft-test.el ends here
