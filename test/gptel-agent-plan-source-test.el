;;; gptel-agent-plan-source-test.el --- Plan review source isolation -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'gptel-agent-plan-source)

(defmacro gptel-agent-plan-source-test--project (&rest body)
  (declare (indent 0))
  `(let* ((tmp (file-truename (make-temp-file "gptel-plan-" t)))
          (root (expand-file-name "checkout/" tmp))
          (file (expand-file-name "my code.el" root))
          (outside (expand-file-name "checkout-private.el" tmp)))
     (unwind-protect
         (save-window-excursion
           (make-directory root)
           (with-temp-file outside (insert "private"))
           (with-temp-file file (insert "first\nsecond\n"))
           ,@body)
       (when-let* ((buffer (get-file-buffer file)))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory tmp t))))

(ert-deftest gptel-agent-plan-source-local-regular-files-only ()
  (gptel-agent-plan-source-test--project
    (make-symbolic-link file (concat root "inside"))
    (make-symbolic-link outside (concat root "escape"))
    (make-symbolic-link tmp (concat root "parent"))
    (make-symbolic-link "/ssh:host:/private" (concat root "remote"))
    (make-symbolic-link "cycle" (concat root "cycle"))
    (when (executable-find "mkfifo")
      (should (zerop (call-process "mkfifo" nil nil nil (concat root "pipe")))))
    (dolist (name (list file "./my code.el" "inside"))
      (should (gptel-agent-plan-source-capture root name 1)))
    (dolist (line '(0 -1 1.5 "1" nil))
      (should-not (gptel-agent-plan-source-capture root file line)))
    (with-temp-file (concat root "trap") (insert "special handler"))
    (let* ((called nil)
           (file-name-handler-alist
            (cons (cons "ssh:\\|/trap\\'" (lambda (&rest _) (setq called t)))
                  file-name-handler-alist)))
      (dolist (name (list outside "missing" "escape" "parent/checkout-private.el"
                          "remote" "cycle" "pipe" "." "trap" "/ssh:host:/private"
                          "../checkout/my code.el" "dir/../my code.el"
                          "~/my code.el" "my code.el\0unsafe" "dir\\..\\my code.el"))
        (should-not (gptel-agent-plan-source-capture root name 1)))
      (should-not called))))

(ert-deftest gptel-agent-plan-source-excerpts-are-bounded-and-literal ()
  (gptel-agent-plan-source-test--project
    (let ((coding-system-for-write 'utf-8-dos))
      (with-temp-file file
        (insert "1\n2\n3\n4\n5\n六 🙂\n\n8\n9\n10\n" (make-string 5000 ?x))))
    (let* ((ref (gptel-agent-plan-source-capture root file 6))
           (excerpt (gptel-agent-plan-source-excerpt ref)))
      (should (equal (alist-get 'lines excerpt) ["2" "3" "4" "5" "六 🙂" "" "8" "9" "10"]))
      (should (= (alist-get 'start excerpt) 2))
      (should (eq (alist-get 'stale excerpt) :false))
      (should-not (get-file-buffer file)))
    (let* ((ref (gptel-agent-plan-source-capture root file 11))
           (excerpt (gptel-agent-plan-source-excerpt ref)))
      (should (string-suffix-p "…" (aref (alist-get 'lines excerpt) 4)))
      (should (< (length (json-serialize excerpt)) 3000)))
    (let ((ref (gptel-agent-plan-source-capture root file 12)))
      (should (alist-get 'error (gptel-agent-plan-source-excerpt ref)))
      (should-error (gptel-agent-plan-source-open ref) :type 'user-error))
    (with-temp-file file (insert "binary\0data"))
    (should (alist-get 'error (gptel-agent-plan-source-excerpt
                               (gptel-agent-plan-source-capture root file 1))))
    (let ((gptel-agent-plan-source--max-bytes 4))
      (should-not (gptel-agent-plan-source-capture root file 1)))))

(ert-deftest gptel-agent-plan-source-rechecks-file-and-link-before-every-use ()
  (gptel-agent-plan-source-test--project
    (let ((link (concat root "link")))
      (make-symbolic-link file link)
      (let ((ref (gptel-agent-plan-source-capture root "link" 1)))
        (should (gptel-agent-plan-source-current-p ref))
        (with-temp-file file (insert "new source"))
        (should-not (gptel-agent-plan-source-current-p ref))
        (should (eq t (alist-get 'stale (gptel-agent-plan-source-excerpt ref))))
        (should-error (gptel-agent-plan-source-open ref) :type 'user-error)
        (make-symbolic-link outside link t)
        (let ((result (gptel-agent-plan-source-excerpt ref)))
          (should (alist-get 'error result))
          (should-not (string-match-p "private" (json-serialize result))))
        (should-error (gptel-agent-plan-source-open ref) :type 'user-error)
        (should-not (get-file-buffer outside))))))

(defvar gptel-agent-plan-source-test--evaluated nil)

(ert-deftest gptel-agent-plan-source-navigation-preserves-unsaved-edits ()
  (gptel-agent-plan-source-test--project
    (with-temp-file file
      (insert ";; First line\n;; Anchor\n;; Local " "Variables:\n"
              ";; eval: (setq gptel-agent-plan-source-test--evaluated t)\n;; End:\n"))
    (let ((ref (gptel-agent-plan-source-capture root file 2))
          (enable-local-variables :all) (enable-local-eval t)
          (gptel-agent-plan-source-test--evaluated nil))
      (with-temp-buffer
        ;; The originating chat may itself have buffer-local overrides.
        (setq-local enable-local-variables :all enable-local-eval t)
        (gptel-agent-plan-source-open ref)
        (should (equal buffer-file-name file))
        (should (looking-at-p ";; Anchor"))
        (should-not gptel-agent-plan-source-test--evaluated)
        (insert "unsaved")
        (should-not (gptel-agent-plan-source-current-p ref))
        (let ((excerpt (gptel-agent-plan-source-excerpt ref)))
          (should (eq (alist-get 'stale excerpt) t))
          (should-not (string-match-p "unsaved" (json-serialize excerpt))))
        (should-error (gptel-agent-plan-source-open ref) :type 'user-error)
        (should (buffer-modified-p))
        (should (string-search "unsaved" (buffer-string)))))))

(provide 'gptel-agent-plan-source-test)
;;; gptel-agent-plan-source-test.el ends here
