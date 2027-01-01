;;; gptel-agent-encoding-test.el --- Lossless file edits -*- lexical-binding: t; -*-

(require 'gptel-agent-edit-test)

(defun gptel-encoding-test--bytes (path)
  "Return PATH's literal bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (buffer-string)))

(ert-deftest gptel-edit-dos-read-write-preview-and-restore ()
  (gptel-edit-test--with-files '(("one" . "one\r\ntwo\r\n"))
    (let* ((original (gptel-agent--read-file-lines "one" nil nil))
           (changed (string-replace "two" "three" original))
           (page (gptel-agent--read-range "one" 1 nil 1 4)))
      ;; A byte page may end between CR and LF.  Both bytes belong to Read.
      (should (equal (plist-get page :text) "one\r"))
      (should (equal (concat (plist-get page :text)
                             (gptel-agent--read-file-lines
                              "one" (plist-get page :line) nil (plist-get page :column)))
                     original))
      (should (string-match-p "No changes"
                              (error-message-string
                               (should-error (gptel-agent--write-file "one" original)))))
      (should-not (file-exists-p gptel-agent-history-directory))
      (cl-letf (((symbol-function 'gptel-agent--confirm-overlay) #'ignore))
        (gptel-agent--write-file-preview-setup (list "one" changed) nil))
      (should (string-suffix-p "\none\nthree\n\n" (buffer-string)))
      (gptel-agent--write-file "one" changed)
      (should (equal (gptel-encoding-test--bytes "one") "one\r\nthree\r\n"))
      (gptel-agent-history-restore (car (gptel-agent-history--entries)))
      (should (equal (gptel-encoding-test--bytes "one") "one\r\ntwo\r\n")))))

(ert-deftest gptel-edit-dos-batch-normalizes-arguments-before-staging ()
  (gptel-edit-test--with-files '(("one" . "head\r\nnext\r\n"))
    (let* ((operations
            [(:operation "replace" :file_path "one" :old_str "ad\r\nne" :new_str "AD\r\nNE")
             (:operation "replace" :file_path "one" :old_str "heAD" :new_str "x\r\ny")
             (:operation "insert" :file_path "one" :line_number 1 :new_str "in\rside\r\n")
             (:operation "patch" :file_path "one"
              :new_str "--- one\n+++ one\n@@ -4 +4 @@\n-NExt\r\n+last\r\n")])
           (changes (gptel-agent-edit-prepare
                     "Edit" (list :mode "batch" :root_directory "." :operations operations))))
      (should (equal (plist-get (car changes) :after) "x\nin\rside\ny\nlast\n"))
      (gptel-agent-edit-apply changes)
      (should (equal (gptel-encoding-test--bytes "one") "x\r\nin\rside\r\ny\r\nlast\r\n"))
      (gptel-agent-history-restore (car (gptel-agent-history--entries)))
      (should (equal (gptel-encoding-test--bytes "one") "head\r\nnext\r\n")))))

(ert-deftest gptel-edit-history-preserves-literal-carriage-returns ()
  (gptel-edit-test--with-files '(("dos" . "old\r\r\n") ("unix" . "old\n") ("bare" . "old\r\n"))
    ;; The first CR in the DOS file is data.  Unix writes can also contain
    ;; literal CRs, even if a fresh read would detect DOS line endings.
    (gptel-agent--edit-files
     "batch" nil "." nil nil
     [(:operation "replace" :file_path "dos" :old_str "old" :new_str "new")
      (:operation "write" :file_path "unix" :content "new\r\n")
      (:operation "write" :file_path "bare" :content "new\r")
      (:operation "write" :file_path "created" :content "new\r\n")])
    (should (equal (gptel-encoding-test--bytes "dos") "new\r\r\n"))
    (should (equal (gptel-encoding-test--bytes "unix") "new\r\n"))
    (should (equal (gptel-encoding-test--bytes "bare") "new\r"))
    (should (equal (gptel-encoding-test--bytes "created") "new\r\n"))
    (gptel-agent-history-restore (car (gptel-agent-history--entries)))
    (should (equal (gptel-encoding-test--bytes "dos") "old\r\r\n"))
    (should (equal (gptel-encoding-test--bytes "unix") "old\n"))
    (should (equal (gptel-encoding-test--bytes "bare") "old\r\n"))
    (should-not (file-exists-p "created"))))

(ert-deftest gptel-edit-dos-restore-rejects-later-mixed-line-endings ()
  (gptel-edit-test--with-files '(("one" . "old\r\n"))
    (gptel-agent--write-file "one" "first\r\nsec\rond\r\n")
    (with-temp-file "one" (insert "first\nsec\rond\r\n"))
    (should-error (gptel-agent-history-restore (car (gptel-agent-history--entries))))
    (should (equal (gptel-encoding-test--bytes "one") "first\nsec\rond\r\n"))))

(ert-deftest gptel-edit-rejects-encoding-only-changes-before-writing ()
  (pcase-dolist (`(,old ,new ,text)
                 '((utf-8-unix utf-8-dos "same text\n")
                   (utf-8-dos utf-8-unix "same text\n")
                   (utf-8-unix utf-8-with-signature-unix "same text\n")
                   (utf-8-with-signature-unix utf-8-unix "literal\rCR\n")
                   (utf-16le-with-signature-unix utf-8-unix "same text\n")))
    (gptel-edit-test--with-files '(("first" . "original\n"))
      (let ((coding-system-for-write old))
        (with-temp-file "last" (insert text)))
      (let ((changes (gptel-agent-edit-prepare
                      "Edit" '(:mode "batch" :root_directory "."
                               :operations [(:operation "write" :file_path "first" :content "new")
                                            (:operation "write" :file_path "last" :content "new")]))))
        (let ((coding-system-for-write new))
          (with-temp-file "last" (insert text)))
        (should (equal (gptel-edit-test--read "last") text))
        (should (string-match-p "changed since preview"
                                (error-message-string (should-error (gptel-agent-edit-apply changes)))))
        (should (equal (gptel-encoding-test--bytes "first") "original\n"))
        (should (equal (gptel-encoding-test--bytes "last") (encode-coding-string text new)))
        (should-not (file-exists-p gptel-agent-history-directory))))))

(ert-deftest gptel-edit-history-checks-encoded-bytes-before-restoring ()
  (gptel-edit-test--with-files '(("one" . "café\n"))
    (gptel-agent--write-file "one" "ascii\n")
    (let ((history (gptel-agent-history--entries)))
      (with-temp-file "one" (insert "ascii\r\n"))
      (should-error (gptel-agent-history-restore (car history)))
      (should (equal (gptel-encoding-test--bytes "one") "ascii\r\n"))
      (should (equal history (gptel-agent-history--entries)))
      ;; ASCII may now be detected as undecided instead of UTF-8.
      (with-temp-file "one" (insert "ascii\n"))
      (gptel-agent-history-restore (car history))
      (should (equal (gptel-edit-test--read "one") "café\n")))))

(ert-deftest gptel-edit-unencodable-write-preserves-file-and-history ()
  (gptel-edit-test--with-files nil
    (let* ((original ";; -*- coding: iso-latin-1-unix -*-\ncafé\n")
           (coding-system-for-write 'iso-latin-1-unix))
      (with-temp-file "one" (insert original))
      (set-file-modes "one" #o640)
      (let ((bytes (gptel-encoding-test--bytes "one"))
            (buffer (find-file-noselect "one"))
            (err (should-error (gptel-agent--write-file "one" (concat original "😀\n")))))
        (should (string-match-p "Cannot encode" (error-message-string err)))
        (should (string-match-p "iso-latin-1" (error-message-string err)))
        (should (string-match-p "one" (error-message-string err)))
        (should (equal (gptel-encoding-test--bytes "one") bytes))
        (should (= (file-modes "one") #o640))
        (should (equal (with-current-buffer buffer (buffer-string)) original))
        (should-not (file-exists-p gptel-agent-history-directory))))))

(ert-deftest gptel-edit-unencodable-batch-writes-nothing ()
  (gptel-edit-test--with-files '(("first" . "unchanged\n") ("obsolete" . "keep\n"))
    (let ((coding-system-for-write 'iso-latin-1-dos))
      (with-temp-file "last"
        (insert ";; -*- coding: iso-latin-1-dos -*-\ncafé\n")))
    (let ((before (mapcar (lambda (path) (cons path (gptel-encoding-test--bytes path)))
                          '("first" "obsolete" "last"))))
      (should-error
       (gptel-agent--edit-files
        "batch" nil "." nil nil
        [(:operation "replace" :file_path "first" :old_str "unchanged" :new_str "changed")
         (:operation "delete" :file_path "obsolete")
         (:operation "write" :file_path "nested/new" :content "new\n")
         (:operation "insert" :file_path "last" :line_number -1 :new_str "😀\n")]))
      (dolist (file before)
        (should (equal (gptel-encoding-test--bytes (car file)) (cdr file)))))
    (should-not (file-exists-p "nested"))
    (should-not (file-exists-p gptel-agent-history-directory))))

(ert-deftest gptel-edit-encodable-text-preserves-coding-and-restores ()
  (dolist (coding '(iso-latin-1-dos utf-8-dos))
    (gptel-edit-test--with-files nil
      (let* ((header (format ";; -*- coding: %s -*-\n" coding))
             (original (concat header "café\n"))
             (replacement (concat header (if (eq coding 'utf-8-dos) "été 😀\n" "été\n")))
             (coding-system-for-write coding))
        (with-temp-file "one" (insert original))
        (let ((bytes (gptel-encoding-test--bytes "one")))
          (gptel-agent--write-file "one" replacement)
          (should (equal (gptel-encoding-test--bytes "one")
                         (encode-coding-string replacement coding)))
          (gptel-agent-history-restore (car (gptel-agent-history--entries)))
          (should (equal (gptel-encoding-test--bytes "one") bytes)))))))

(ert-deftest gptel-edit-auto-encoding-allows-unicode-in-ascii-and-new-files ()
  (gptel-edit-test--with-files '(("ascii" . "old\n"))
    (gptel-agent--edit-files
     "batch" nil "." nil nil
     [(:operation "write" :file_path "ascii" :content "café 😀\n")
      (:operation "write" :file_path "new" :content "雪\n")])
    (should (equal (gptel-edit-test--read "ascii") "café 😀\n"))
    (should (equal (gptel-edit-test--read "new") "雪\n"))
    (gptel-agent-history-restore (car (gptel-agent-history--entries)))
    (should (equal (gptel-encoding-test--bytes "ascii") "old\n"))
    (should-not (file-exists-p "new"))))

(provide 'gptel-agent-encoding-test)
;;; gptel-agent-encoding-test.el ends here
