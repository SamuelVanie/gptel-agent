;;; gptel-agent-plan-parse-test.el --- Text plan projections -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'gptel-agent-plan-parse)

(ert-deftest gptel-agent-plan-parse-order-and-fields ()
  (let* ((plan (gptel-agent-plan-parse
                "# Plan: Read a map
**Status:** Draft
Goal and decisions
## S1 Add the option
Today: `file.el:35` `symbol` does X.
Proposed: Add Y because Z.
Related: `caller.el:10` calls symbol for X.
Check: Test X and expect Y.
## **S2**: Dispatch
After: S1
- **Today**: no switch
- **Proposed:** use the option
Risks: callers
## Step 3 — Test
After: S1, S2, S1
## S4: Document
After: S3
## Verification
Run tests"))
         (steps (alist-get 'steps plan))
         (one (aref steps 0))
         (two (aref steps 1)))
    (should (json-serialize plan))
    (should (equal "Read a map" (alist-get 'title plan)))
    (should (equal "Draft" (alist-get 'status plan)))
    (should (string-match-p "Goal and decisions" (alist-get 'overview plan)))
    (should (equal "## Verification\nRun tests" (alist-get 'footer plan)))
    (should (equal '("S1" "S2" "S3" "S4") (mapcar (lambda (s) (alist-get 'id s)) steps)))
    (should (equal "Add the option" (alist-get 'title one)))
    (should (equal "`file.el:35` `symbol` does X." (alist-get 'today one)))
    (should (equal [((path . "caller.el") (line . 10))] (alist-get 'relatedRefs one)))
    (should (equal "Test X and expect Y." (alist-get 'check one)))
    (should (equal "Dispatch" (alist-get 'title two)))
    (should (equal "no switch" (alist-get 'today two)))
    (should (equal "use the option" (alist-get 'proposed two)))
    (should (equal "callers" (alist-get 'risk two)))
    (should (equal ["S1" "S2"] (alist-get 'after (aref steps 2))))
    (should (equal ["S3"] (alist-get 'after (aref steps 3))))))

(ert-deftest gptel-agent-plan-parse-org-and-code ()
  (let* ((plan (gptel-agent-plan-parse
                "* Plan: Code
** S2 Change
*Today:* =here.el:4= uses ~x~
*Proposed:* Update it
#+begin_src diff
--- a/here.el
+++ b/here.el
** S3 Fake
Today: hidden.el:7
#+end_src
*Related*: ~elsewhere.el:2~
````text
```
Check: leave this alone
````
Check: Expect new value"))
         (steps (alist-get 'steps plan))
         (step (aref steps 0)))
    (should (= (length steps) 1))
    (should (equal [((path . "here.el") (line . 4))] (alist-get 'todayRefs step)))
    (should (string-match-p "Today: hidden.el:7" (alist-get 'proposed step)))
    (should (equal [((path . "elsewhere.el") (line . 2))] (alist-get 'relatedRefs step)))
    (should (string-match-p "Check: leave" (alist-get 'related step)))
    (should (equal "Expect new value" (alist-get 'check step)))))

(ert-deftest gptel-agent-plan-parse-citations-are-candidates-only ()
  (should (equal (gptel-agent-plan--citations
                  "=dir a/file.el:5= ~dir b/file.el:2~ `a:bad path.el:3` `x.el:10-15`")
                 '(((path . "dir a/file.el") (line . 5))
                   ((path . "dir b/file.el") (line . 2))
                   ((path . "x.el") (line . 10)))))
  (let* ((plan (gptel-agent-plan-parse
                "## S9: More\r\nToday: `dir/a b.el:3`, (foo.el:2-5), `foo.el`:2.
https://example.com/file.el:56 /ssh:host:/path.el:9 x.el:0
`new.el` is new.
~~~text
`fake.el:1`
~~~
Proposed: new.el:1"))
         (step (aref (alist-get 'steps plan) 0)))
    (should (equal [((path . "dir/a b.el") (line . 3)) ((path . "foo.el") (line . 2))]
                   (alist-get 'todayRefs step)))
    (should (string-match-p "new.el" (alist-get 'today step)))
    (should (equal [] (alist-get 'relatedRefs step)))))

(ert-deftest gptel-agent-plan-parse-partial-and-unstructured ()
  (let* ((plan (gptel-agent-plan-parse
                "## S1
Custom detail
## S1 Duplicate
Proposed: example
```
## S2 Not a step"))
         (steps (alist-get 'steps plan)))
    (should (equal "Custom detail" (alist-get 'note (aref steps 0))))
    (should (equal "S1-2" (alist-get 'id (aref steps 1))))
    (should (string-match-p "Not a step" (alist-get 'proposed (aref steps 1))))
    (should-not (string-blank-p (alist-get 'warning plan))))
  (let* ((text "Older plan\n```\n## S1 In a fence\n```")
         (plan (gptel-agent-plan-parse text)))
    (should (equal [] (alist-get 'steps plan)))
    (should (equal text (alist-get 'overview plan)))))

(provide 'gptel-agent-plan-parse-test)
;;; gptel-agent-plan-parse-test.el ends here
