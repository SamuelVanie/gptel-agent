;;; gptel-canvas-org-test.el --- Scoped Org graph regressions -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-canvas-org)

(defconst gptel-canvas-org-test--sample
  (concat "* TODO Prepare [[file:/private/draft][notes]] :hidden_tag:\n"
          ":PROPERTIES:\n:ID: plan\n:GPTEL_DEPENDS_ON: outside\n:OTHER: private\n:END:\n"
          "A confidential paragraph.\n"
          "* Review\n:PROPERTIES:\n:ID: check\n:END:\n"
          "* Unselected\n:PROPERTIES:\n:ID: outside\n:END:\n"))

(defmacro gptel-canvas-org-test--with-buffer (text &rest body)
  "Run BODY on TEXT in Org, without opening a socket or browser."
  (declare (indent 1))
  `(let ((gptel-canvas--apps (make-hash-table :test #'equal)))
     (skip-unless (gptel-canvas-available-p))
     (cl-letf (((symbol-function 'gptel-canvas-open) #'identity)
               ((symbol-function 'gptel-canvas-http-stop) #'ignore)
               ((symbol-function 'yes-or-no-p)
                (lambda (prompt) (ert-fail (concat "Unexpected prompt " prompt)))))
       (with-temp-buffer
         (org-mode)
         (buffer-enable-undo)
         (insert ,text)
         (goto-char (point-min))
         (set-buffer-modified-p nil)
         ,@body))))

(defun gptel-canvas-org-test--graph ()
  "Select the first two headings of the sample buffer."
  (gptel-canvas-org-graph (point-min)
                          (save-excursion (goto-char (point-min))
                                          (search-forward "* Review"))))

(defun gptel-canvas-org-test--toggle (app &optional generation)
  "Request that plan depend on check in APP at GENERATION."
  (gptel-canvas--call app "org.dependency"
                      `((from . "plan") (to . "check") (generation . ,(or generation 1)))))

(ert-deftest gptel-canvas-org-requires-explicit-complete-heading-lines ()
  (gptel-canvas-org-test--with-buffer "* A\nFirst\n* B\nSecond\n"
    (should-error (call-interactively #'gptel-canvas-org-graph) :type 'user-error)
    (should-error (gptel-canvas-org-graph 2 (point-max)) :type 'user-error)
    (should-error (gptel-canvas-org-graph 1 13) :type 'user-error)
    (should-not (buffer-modified-p))
    (should-not (gptel-canvas-list)))
  (with-temp-buffer
    (insert "* A\n* B\n")
    (should-error (gptel-canvas-org-graph 1 (point-max)) :type 'user-error)))

(ert-deftest gptel-canvas-org-ids-are-explicit-local-and-stable ()
  (gptel-canvas-org-test--with-buffer "* First\n** Second\n* Last\n"
    (let ((end (save-excursion (search-forward "Second"))))
      (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
        (should-error (gptel-canvas-org-graph 1 end) :type 'user-error))
      (should-not (buffer-modified-p))
      (should-not (gptel-canvas-list))
      (let* ((app (cl-letf (((symbol-function 'yes-or-no-p) #'always))
                    (gptel-canvas-org-graph 1 end)))
             (nodes (alist-get 'nodes (gptel-canvas-state app)))
             (before (buffer-string)))
        (should (= (length nodes) 2))
        (should-not (equal (alist-get 'id (aref nodes 0)) (alist-get 'id (aref nodes 1))))
        (should (buffer-modified-p))
        (should (equal (org-entry-get nil "ID") (alist-get 'id (aref nodes 0))))
        (should (string-suffix-p "* Last\n" before))
        (let ((second (gptel-canvas-org-graph 1 (save-excursion (search-forward "Second")))))
          (should-not (gptel-canvas-get (gptel-canvas-id app)))
          (should (equal nodes (alist-get 'nodes (gptel-canvas-state second))))
          (should (equal before (buffer-string))))))))

(ert-deftest gptel-canvas-org-preserves-edits-made-during-id-approval ()
  (gptel-canvas-org-test--with-buffer "* A\n* B\n"
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (_) (goto-char (point-min)) (end-of-line) (insert " (revised)") t)))
      (should-error (gptel-canvas-org-graph 1 (point-max)) :type 'user-error))
    (should (equal (buffer-string) "* A (revised)\n* B\n"))
    (should-not (gptel-canvas-list)))
  (gptel-canvas-org-test--with-buffer "* A\n* B\n* B\nUnselected\n"
    ;; Deleting the selected B leaves its marker on the unselected twin.
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (_) (delete-region 5 9) t)))
      (should-error (gptel-canvas-org-graph 1 9) :type 'user-error))
    (should (equal (buffer-string) "* A\n* B\nUnselected\n"))
    (should-not (gptel-canvas-list))))

(ert-deftest gptel-canvas-org-launch-failure-never-creates-ids-or-undoes-user-input ()
  (dolist (fail '(t nil))
    (gptel-canvas-org-test--with-buffer "* A\n* B\n"
      (cl-letf (((symbol-function 'yes-or-no-p) #'always)
                ((symbol-function 'gptel-canvas-open)
                 (lambda (app)
                   (should-not (gptel-canvas-state app))
                   (should-not (gptel-canvas--actions app))
                   (if fail (user-error "No WebKit")
                     (goto-char (point-max))
                     (insert "User edit")))))
        (should-error (gptel-canvas-org-graph 1 (point-max)) :type 'user-error))
      (should (equal (buffer-string) (if fail "* A\n* B\n" "* A\n* B\nUser edit")))
      (should-not (gptel-canvas-list)))))

(ert-deftest gptel-canvas-org-excludes-folded-headings-and-refuses-broken-drawers ()
  (gptel-canvas-org-test--with-buffer "* First\n** Secret\n* Last\n"
    (org-fold-hide-subtree)
    (let* ((app (cl-letf (((symbol-function 'yes-or-no-p) #'always))
                  (gptel-canvas-org-graph 1 (point-max))))
           (nodes (alist-get 'nodes (gptel-canvas-state app))))
      (should (equal (mapcar (lambda (n) (alist-get 'title n)) nodes) '("First" "Last")))
      (should (string-search "** Secret\n* Last" (buffer-string)))))
  (dolist (text '("* A\n:PROPERTIES:\n:ID: original\n* B\n"
                  "* A\n:PROPERTIES:\n:ID: X\n:ID: Y\n:END:\n* B\n"
                  "* A\n:PROPERTIES:\n:GPTEL_DEPENDS_ON+: b\n:END:\n* B\n"))
    (gptel-canvas-org-test--with-buffer text
      (should-error (gptel-canvas-org-graph 1 (point-max)) :type 'user-error)
      (should (equal text (buffer-string))))))

(ert-deftest gptel-canvas-org-skips-headings-hidden-by-ordinary-emacs-overlays ()
  (gptel-canvas-org-test--with-buffer "* First\n** Secret\n* Last\n"
    (overlay-put (make-overlay 9 19) 'invisible t)
    (should (invisible-p 9))
    (let* ((app (cl-letf (((symbol-function 'yes-or-no-p) #'always))
                  (gptel-canvas-org-graph 1 (point-max))))
           (nodes (alist-get 'nodes (gptel-canvas-state app))))
      (should (equal (mapcar (lambda (n) (alist-get 'title n)) nodes) '("First" "Last")))
      (should (string-search "** Secret\n* Last" (buffer-string))))))

(ert-deftest gptel-canvas-org-rechecks-visibility-after-id-consent-and-launch ()
  (dolist (stage '(consent narrow launch))
    (gptel-canvas-org-test--with-buffer "* First\n** Secret\n* Last\n"
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_)
                   (pcase stage
                     ('consent (overlay-put (make-overlay 9 19) 'invisible t))
                     ('narrow (narrow-to-region 1 9)))
                   t))
                ((symbol-function 'gptel-canvas-open)
                 (lambda (_)
                   (should (eq stage 'launch))
                   (overlay-put (make-overlay 9 19) 'invisible t))))
        (should-error (gptel-canvas-org-graph 1 (point-max)) :type 'user-error))
      (widen)
      (should (equal (buffer-string) "* First\n** Secret\n* Last\n"))
      (should-not (gptel-canvas-list)))))

(ert-deftest gptel-canvas-org-rechecks-visibility-after-diff-approval ()
  (gptel-canvas-org-test--with-buffer gptel-canvas-org-test--sample
    (let ((app (gptel-canvas-org-test--graph)) (source (current-buffer)))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_)
                   (with-current-buffer source
                     (goto-char (point-min))
                     (search-forward "* Review")
                     (overlay-put (make-overlay (line-beginning-position) (line-end-position))
                                  'invisible t))
                   t)))
        (should-error (gptel-canvas-org-test--toggle app) :type 'user-error))
      (should (= (gptel-canvas-revision app) 1))
      (should (equal (buffer-string) gptel-canvas-org-test--sample)))))

(ert-deftest gptel-canvas-org-exposes-only-selected-data-and-named-actions ()
  (gptel-canvas-org-test--with-buffer gptel-canvas-org-test--sample
    (let* ((app (gptel-canvas-org-test--graph))
           (state (gptel-canvas-state app))
           (nodes (alist-get 'nodes state)))
      (should (equal nodes [((id . "plan") (title . "Prepare notes") (todo . "TODO") (depends . []))
                            ((id . "check") (title . "Review") (todo . "") (depends . []))]))
      (should-not (string-match-p "private\\|confidential\\|outside\\|Unselected\\|hidden_tag"
                                  (json-serialize state)))
      (should-not (gptel-canvas-owner app))
      (should-not (gptel-canvas--save-id-p (gptel-canvas-id app)))
      (should (equal (mapcar #'car (gptel-canvas--actions app))
                     '("org.dependency" "org.position")))
      (should-error (gptel-canvas--call app "chat.send" nil))
      (should-error (gptel-canvas--call app "runner.snapshot" nil))
      (gptel-canvas-update app "<p>Other code</p>")
      (should-not (gptel-canvas--actions app))
      (should-error (gptel-canvas-org-test--toggle app))
      (should-not (buffer-modified-p)))))

(ert-deftest gptel-canvas-org-dependency-diff-decline-approve-and-remove ()
  (gptel-canvas-org-test--with-buffer gptel-canvas-org-test--sample
    (let ((app (gptel-canvas-org-test--graph)) (source (current-buffer)) reviewed)
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_)
                   (should (derived-mode-p 'diff-mode))
                   (should buffer-read-only)
                   (should (search-forward "-:GPTEL_DEPENDS_ON: outside"))
                   (should (search-forward "+:GPTEL_DEPENDS_ON: outside check"))
                   (should (search-forward "Review"))
                   (should (equal (with-current-buffer source (buffer-string))
                                  gptel-canvas-org-test--sample))
                   (setq reviewed t)
                   nil)))
        (should (eq (alist-get 'applied (gptel-canvas-org-test--toggle app)) :false)))
      (should reviewed)
      (should-not (buffer-modified-p))
      (should (= 1 (gptel-canvas-revision app)))
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (should (eq t (alist-get 'applied (gptel-canvas-org-test--toggle app))))
        (should (equal "outside check" (org-entry-get nil "GPTEL_DEPENDS_ON")))
        (let* ((state (gptel-canvas-state app))
               (node (aref (alist-get 'nodes state) 0)))
          (should (= 2 (alist-get 'generation state)))
          (should (equal ["check"] (alist-get 'depends node)))
          (should-not (string-search "outside" (json-serialize state))))
        (should-error (gptel-canvas-org-test--toggle app 1) :type 'user-error)
        (should (eq t (alist-get 'applied (gptel-canvas-org-test--toggle app 2))))
        (should (equal (buffer-string) gptel-canvas-org-test--sample))))))

(ert-deftest gptel-canvas-org-positions-round-trip-and-preserve-unrelated-text ()
  (gptel-canvas-org-test--with-buffer gptel-canvas-org-test--sample
    (let ((app (gptel-canvas-org-test--graph))
          (source (current-buffer)))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_)
                   (with-current-buffer source
                     (save-excursion
                       (search-forward "paragraph.")
                       (insert " User edit.")))
                   t)))
        (should (eq t (alist-get 'applied
                                 (gptel-canvas--call
                                  app "org.position"
                                  '((id . "check") (x . 120) (y . 0) (generation . 1)))))))
      (should (= (point-min) (point)))
      (should (buffer-modified-p))
      (let* ((restored (gptel-canvas-org-test--graph))
             (node (aref (alist-get 'nodes (gptel-canvas-state restored)) 1)))
        (should (= 120 (alist-get 'x node)))
        (should (= 0 (alist-get 'y node))))
      (should (search-forward "paragraph. User edit."))
      (should (search-forward ":GPTEL_CANVAS_XY: 120 0"))
      (undo-only 1)
      (should-not (string-search "GPTEL_CANVAS_XY" (buffer-string)))
      (should (string-search "User edit." (buffer-string))))))

(ert-deftest gptel-canvas-org-rechecks-markers-ids-and-properties-after-review ()
  (dolist (change '(("* Review" . "* Rename")
                    (":ID: check" . ":ID: renamed")
                    (":ID: outside" . ":ID: check")
                    ("GPTEL_DEPENDS_ON: outside" . "GPTEL_DEPENDS_ON: changed")
                    ("GPTEL_DEPENDS_ON: outside" . "GPTEL_DEPENDS_ON:   outside")
                    ("* Review" . "Review")))
    (gptel-canvas-org-test--with-buffer gptel-canvas-org-test--sample
      (let ((app (gptel-canvas-org-test--graph)) (source (current-buffer)) edited)
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (_)
                     (with-current-buffer source
                       (goto-char (point-min))
                       (search-forward (car change))
                       (replace-match (cdr change) t t)
                       (setq edited (buffer-string)))
                     t)))
          (should-error (gptel-canvas-org-test--toggle app) :type 'user-error))
        (should (equal edited (buffer-string)))
        (should (= 1 (gptel-canvas-revision app)))))))

(ert-deftest gptel-canvas-org-rejects-ambiguous-ids-and-forged-browser-arguments ()
  (gptel-canvas-org-test--with-buffer gptel-canvas-org-test--sample
    (let ((app (gptel-canvas-org-test--graph)))
      (dolist (args '(((from . "plan") (to . "outside") (generation . 1))
                      ((from . "plan") (to . "plan") (generation . 1))
                      ((from . "plan") (to . "check"))
                      ((from . "plan") (to . "check") (property . "ID") (generation . 1))))
        (should-error (gptel-canvas--call app "org.dependency" args) :type 'user-error))
      (dolist (x '(-1 10001 1.5 "5" :null))
        (should-error (gptel-canvas--call app "org.position"
                                          `((id . "plan") (x . ,x) (y . 1) (generation . 1)))
                      :type 'user-error))
      (should-not (buffer-modified-p))
      (gptel-canvas-patch app '((generation . 2) (nodes . [])))
      (should-error (gptel-canvas-org-test--toggle app 2) :type 'user-error)
      (should-not (buffer-modified-p))
      (search-forward ":ID: outside")
      (replace-match ":ID: plan" t)
      (should-error (gptel-canvas-org-test--graph) :type 'user-error))))

(ert-deftest gptel-canvas-org-respects-read-only-and-rolls-back-publish-failure ()
  (gptel-canvas-org-test--with-buffer gptel-canvas-org-test--sample
    (let ((app (gptel-canvas-org-test--graph)))
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (let ((buffer-read-only t))
          (should-error (gptel-canvas-org-test--toggle app) :type 'user-error))
        (should-not (buffer-modified-p))
        (cl-letf (((symbol-function 'gptel-canvas-patch) (lambda (&rest _) (error "Publish failed"))))
          (should-error (gptel-canvas-org-test--toggle app) :type 'user-error))
        (should (equal (buffer-string) gptel-canvas-org-test--sample))
        (should (= 1 (gptel-canvas-revision app)))
        (should (eq t (alist-get 'applied (gptel-canvas-org-test--toggle app))))))))

(ert-deftest gptel-canvas-org-buffer-lifecycle-revokes-graph ()
  (gptel-canvas-org-test--with-buffer gptel-canvas-org-test--sample
    (let ((app (gptel-canvas-org-test--graph)))
      (fundamental-mode)
      (should-not (gptel-canvas-get (gptel-canvas-id app)))
      (should-error (gptel-canvas-org-test--toggle app) :type 'user-error))))

(ert-deftest gptel-canvas-org-rpc-removes-last-dependency-and-rejects-disconnected-review ()
  (gptel-canvas-org-test--with-buffer gptel-canvas-org-test--sample
    (let* ((app (gptel-canvas-org-test--graph))
           (id (gptel-canvas-id app)) (key (gptel-canvas-secret app))
           (request (lambda (gen)
                      (gptel-canvas--api
                       id key (format (concat "{\"version\":1,\"method\":\"call\","
                                              "\"name\":\"org.dependency\",\"args\":{"
                                              "\"generation\":%d,\"from\":\"check\","
                                              "\"to\":\"plan\"}}") gen)))))
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (should (eq t (alist-get 'applied (funcall request 1))))
        (should (string-search ":GPTEL_DEPENDS_ON: plan" (buffer-string)))
        (should (eq t (alist-get 'applied (funcall request 2))))
        (should (equal (buffer-string) gptel-canvas-org-test--sample)))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_) (gptel-canvas-close app) t)))
        (should-error (funcall request 3) :type 'user-error)
        (should (equal (buffer-string) gptel-canvas-org-test--sample))))))

(provide 'gptel-canvas-org-test)
;;; gptel-canvas-org-test.el ends here
