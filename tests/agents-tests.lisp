(defpackage #:agents-tests
  (:use #:cl #:tool-server)
  (:export #:run-tests))

(in-package #:agents-tests)

;;; Tests for the agents board's pure parts: the hook state machine,
;;; transcript reading, issue references, process ancestry, git config, JSON
;;; writing, the MCP server's dispatch and the reading of GitHub's answers.

(defvar *tests* '())
(defvar *failures*)

(defmacro deftest (name &body body)
  `(progn (defun ,name () ,@body)
          (pushnew ',name *tests*)))

(defmacro check (form &optional description)
  `(unless ,form
     (push (format nil "~(~S~)~@[ (~A)~]" ',form ,description) *failures*)))

(defun run-tests ()
  "Run every test; print failures and return true if there were none."
  (let ((failed 0))
    (dolist (test (reverse *tests*))
      (let ((*failures* '()))
        (handler-case (funcall test)
          (error (condition) (push (format nil "error: ~A" condition) *failures*)))
        (when *failures*
          (incf failed)
          (format t "~&FAIL ~(~A~)~%~{    ~A~%~}" test (reverse *failures*)))))
    (format t "~&~D agents test(s), ~D failed~%" (length *tests*) failed)
    (zerop failed)))

(defun u (name) (find-symbol (string-upcase name) '#:tool-server-user))
(defun call (name &rest args) (apply (u name) args))

(defun hook (agent json &optional (now 1000))
  (call "apply-hook-event" agent (parse-json json) now))

(defun new-agent () (call "make-agent" :session-id "s1" :state-since 0))
(defun state (agent) (call "ag-state" agent))

;;; Hooks

(deftest hook-state-machine
  (let ((agent (new-agent)))
    (hook agent "{\"hook_event_name\":\"SessionStart\",\"source\":\"startup\",\"cwd\":\"/tmp/x\"}")
    (check (eq (state agent) :idle))
    (check (equal (call "ag-cwd" agent) "/tmp/x"))
    (hook agent "{\"hook_event_name\":\"UserPromptSubmit\",\"prompt\":\"Fix #12 now\"}" 1001)
    (check (eq (state agent) :working))
    (check (equal (call "ag-first-prompt" agent) "Fix #12 now"))
    (check (= (call "ag-state-since" agent) 1001))
    (hook agent "{\"hook_event_name\":\"PreToolUse\",\"tool_name\":\"Bash\",\"tool_input\":{\"command\":\"ls -la\"}}" 1002)
    (check (equal (third (first (call "ag-events" agent))) "Bash ls -la"))
    (check (= (call "ag-state-since" agent) 1001) "still working, since the prompt")
    (hook agent "{\"hook_event_name\":\"PermissionRequest\",\"tool_name\":\"Bash\",\"tool_input\":{\"command\":\"rm -r build\"}}" 1003)
    (check (eq (state agent) :needs-you))
    (check (equal (call "ag-pending" agent) "Permission: Bash rm -r build"))
    (hook agent "{\"hook_event_name\":\"Notification\",\"notification_type\":\"permission_prompt\",\"message\":\"Claude needs your permission\"}" 1004)
    (check (equal (call "ag-pending" agent) "Permission: Bash rm -r build") "the precise text stays")
    (hook agent "{\"hook_event_name\":\"PostToolUse\",\"tool_name\":\"Bash\"}" 1005)
    (check (eq (state agent) :working))
    (check (null (call "ag-pending" agent)) "pending clears once it goes on")
    (hook agent "{\"hook_event_name\":\"Stop\",\"last_assistant_message\":\"All done.\"}" 1006)
    (check (eq (state agent) :done))
    (check (equal (call "ag-last-message" agent) "All done."))
    (hook agent "{\"hook_event_name\":\"Notification\",\"notification_type\":\"idle_prompt\",\"message\":\"waiting\"}" 1007)
    (check (eq (state agent) :done) "idle prompts leave a finished turn unseen")
    (hook agent "{\"hook_event_name\":\"SessionEnd\",\"reason\":\"other\"}" 1008)
    (check (eq (state agent) :gone))))

(deftest hook-questions-need-you
  (let ((agent (new-agent)))
    (hook agent "{\"hook_event_name\":\"UserPromptSubmit\",\"prompt\":\"go\"}")
    (hook agent "{\"hook_event_name\":\"Notification\",\"notification_type\":\"agent_needs_input\",\"message\":\"Which branch?\"}")
    (check (eq (state agent) :needs-you))
    (check (equal (call "ag-pending" agent) "Which branch?"))))

(deftest hook-stop-while-waiting
  (let ((agent (new-agent)))
    (setf (slot-value agent (u "work-kind")) :waiting)
    (hook agent "{\"hook_event_name\":\"Stop\",\"last_assistant_message\":\"Waiting for review.\"}")
    (check (eq (state agent) :waiting))))

(deftest events-are-bounded
  (let ((agent (new-agent))
        (limit (symbol-value (u "*event-limit*"))))
    (dotimes (i (+ limit 10))
      (call "add-event" agent :tool (princ-to-string i) i))
    (check (= (length (call "ag-events" agent)) limit))
    (check (equal (third (first (call "ag-events" agent))) (princ-to-string (+ limit 9))))))

(deftest registry-states
  (check (eq (call "registry-state" "busy" :idle) :working))
  (check (eq (call "registry-state" "shell" :idle) :working))
  (check (eq (call "registry-state" "idle" :working) :done) "a turn that just ended")
  (check (eq (call "registry-state" "idle" :idle) :idle))
  (check (eq (call "registry-state" "idle" :waiting) :waiting)))

;;; Transcripts

(defun octets (string) (sb-ext:string-to-octets string :external-format :utf-8))

(deftest transcript-lines
  (multiple-value-bind (entries span)
      (call "complete-lines" (octets (format nil "{\"type\":\"a\"}~%{\"type\":\"b\"}~%{\"type\":\"c\"")) nil)
    (check (equal (mapcar (lambda (e) (jget e "type")) entries) '("a" "b")))
    (check (= span 26) "the partial last line is left for later"))
  (check (equal (mapcar (lambda (e) (jget e "type"))
                        (call "complete-lines" (octets (format nil "ype\":\"cut\"}~%{\"type\":\"x\"}~%")) t))
                '("x"))
         "a line cut at the start is skipped"))

(deftest transcript-entries
  (let ((agent (new-agent)))
    (dolist (line (list "{\"type\":\"ai-title\",\"aiTitle\":\"Retry webhooks\"}"
                        "{\"type\":\"user\",\"gitBranch\":\"retry\",\"message\":{\"role\":\"user\",\"content\":\"Please fix the retries\"},\"timestamp\":\"2026-11-22T19:08:10.596Z\"}"
                        "{\"type\":\"user\",\"isMeta\":true,\"message\":{\"content\":\"meta\"}}"
                        "{\"type\":\"user\",\"message\":{\"content\":\"<command-name>/clear</command-name>\"}}"
                        "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"On it.\"},{\"type\":\"tool_use\",\"name\":\"Read\",\"input\":{\"file_path\":\"/a/b.lisp\"}}]}}"))
      (call "apply-transcript-entry" agent (parse-json line) t))
    (check (equal (call "ag-title" agent) "Retry webhooks"))
    (check (equal (call "ag-branch" agent) "retry"))
    (check (equal (call "ag-last-prompt" agent) "Please fix the retries"))
    (check (equal (call "ag-last-message" agent) "On it."))
    (check (equal (mapcar #'second (call "ag-events" agent)) '(:tool :prompt)))
    (check (equal (third (first (call "ag-events" agent))) "Read /a/b.lisp"))
    (check (= (first (second (call "ag-events" agent))) 1795374490) "timestamps parse")))

;;; References, config, ancestry

(deftest issue-references
  (flet ((ref (text) (call "mentioned-reference" text)))
    (check (equal (ref "Fix https://github.com/acme/api/issues/4182 please") '(:issue 4182 "acme/api")))
    (check (equal (ref "review https://github.com/acme/api/pull/881") '(:pr 881 "acme/api")))
    (check (equal (ref "look at #77 and #78") '(:issue 77 nil)))
    (check (equal (ref "see #12 then /pull/9") '(:issue 12 nil)) "the first one wins")
    (check (equal (ref "Looking at issue 8247, I want") '(:issue 8247 nil)))
    (check (equal (ref "Main-truck PR 12195 Bazel build") '(:pr 12195 nil)))
    (check (equal (ref "review PR #12195") '(:pr 12195 nil)) "PR before # makes it a PR")
    (check (equal (ref "the pull request 55 is stale") '(:pr 55 nil)))
    (check (null (ref "a prompt 5 and issues galore")) "words inside words")
    (check (null (ref "color #fff and a#1")))
    (check (null (ref nil)))))

(deftest work-from-the-session
  (let ((agent (call "make-agent" :session-id "w" :forge '("github.com" "acme" "api")
                                  :first-prompt "Help me review https://github.com/other/lib/pull/3")))
    (call "resolve-work" agent)
    (check (null (call "ag-pr" agent)) "another repository's PR")
    (dolist (link '("{\"type\":\"pr-link\",\"prNumber\":40,\"prRepository\":\"acme/api\"}"
                    "{\"type\":\"pr-link\",\"prNumber\":7,\"prRepository\":\"other/lib\"}"))
      (call "apply-transcript-entry" agent (parse-json link) nil))
    (call "resolve-work" agent)
    (check (eql (call "ag-pr" agent) 40) "the newest linked PR of its own repository")
    (check (eq (call "ag-pr-source" agent) :session))
    (call "report-status" agent :pr 41)
    (call "resolve-work" agent)
    (check (eql (call "ag-pr" agent) 41) "a reported PR stays")))

(deftest git-config-parsing
  (let ((config (call "parse-git-config"
                      (format nil "[core]~%	bare = false~%[remote \"origin\"]~%	url = git@github.com:acme/api.git~%[branch \"Feature/X\"]~%	issue = 42~%	Remote = origin~%"))))
    (check (equal (gethash "remote.origin.url" config) "git@github.com:acme/api.git"))
    (check (equal (gethash "branch.Feature/X.issue" config) "42"))
    (check (equal (gethash "branch.Feature/X.remote" config) "origin") "key names are downcased")
    (check (equal (gethash "core.bare" config) "false"))))

(deftest process-ancestry
  (let ((parents (make-hash-table)))
    (loop for (pid ppid) in '((500 400) (400 300) (300 1) (600 1))
          do (setf (gethash pid parents) ppid))
    (check (eql (call "ancestor-agent-pid" 500 parents '(300 600)) 300))
    (check (eql (call "ancestor-agent-pid" 400 parents '(400)) 400) "the process itself counts")
    (check (null (call "ancestor-agent-pid" 500 parents '(600))))))

;;; JSON and MCP

(deftest json-round-trip
  (let* ((value (list :object "a" 1 "b" (list "x\"y" 2.5 :false :null) "c" #() "d" (list :object)))
         (back (parse-json (to-json value))))
    (check (= (jget back "a") 1))
    (check (equal (jget back "b" 0) "x\"y"))
    (check (= (jget back "b" 1) 2.5d0))
    (check (null (jget back "b" 2)))
    (check (equal (to-json #()) "[]"))
    (check (equal (to-json (list :object)) "{}"))))

(deftest hooks-settings-shape
  (let ((settings (parse-json (to-json (call "hooks-settings")))))
    (check (equal (jget settings "hooks" "SessionStart" 0 "hooks" 0 "command") "agent-hook 2>/dev/null || true"))
    (check (null (jget settings "hooks" "SessionStart" 0 "hooks" 0 "async")) "SessionStart replies, so it is synchronous")
    (check (eq (jget settings "hooks" "Stop" 0 "hooks" 0 "async") t))
    (check (member "Bash(agent-status:*)" (jget settings "permissions" "allow") :test #'equal))))

(defun mcp (json &optional finder)
  (let ((response (call "mcp-handle" (parse-json json) (or finder (lambda () nil)))))
    (and response (parse-json (to-json response)))))

(deftest mcp-dispatch
  (check (equal (jget (mcp "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2025-03-26\"}}")
                      "result" "protocolVersion")
                "2025-03-26"))
  (check (null (mcp "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")) "notifications get no reply")
  (check (equal (mapcar (lambda (tool) (jget tool "name"))
                        (jget (mcp "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\"}") "result" "tools"))
                '("report_status" "list_agents")))
  (check (= (jget (mcp "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"nope\"}") "error" "code") -32601))
  (check (eq (jget (mcp "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"tools/call\",\"params\":{\"name\":\"report_status\",\"arguments\":{}}}")
                   "result" "isError")
             t)
         "no known caller is an error"))

;;; GitHub answers

(defparameter *work-items-reply*
  "{\"viewer\":{\"login\":\"me\"},
    \"assigned\":{\"nodes\":[{\"number\":4199,\"title\":\"Flaky ledger test\",\"url\":\"u1\",
        \"repository\":{\"nameWithOwner\":\"acme/api\"},
        \"linkedBranches\":{\"nodes\":[{\"ref\":{\"name\":\"fix-ledger\"}}]}}]},
    \"authored\":{\"nodes\":[{\"number\":4190,\"title\":\"Retry\",\"url\":\"u2\",\"state\":\"OPEN\",\"isDraft\":false,
        \"author\":{\"login\":\"me\"},\"headRefName\":\"retry\",\"reviewDecision\":\"REVIEW_REQUIRED\",
        \"commits\":{\"nodes\":[{\"commit\":{\"statusCheckRollup\":{\"state\":\"SUCCESS\"}}}]},
        \"reviewRequests\":{\"nodes\":[{\"requestedReviewer\":{\"login\":\"bob\"}},{\"requestedReviewer\":{\"name\":\"core\"}}]},
        \"latestReviews\":{\"nodes\":[]},
        \"closingIssuesReferences\":{\"nodes\":[{\"number\":4182,\"title\":\"Retry failed webhooks\"}]},
        \"repository\":{\"nameWithOwner\":\"acme/api\"}}]},
    \"reviewing\":{\"nodes\":[{}]}}")

(deftest work-items-parsing
  (let* ((items (call "parse-work-items" (parse-json *work-items-reply*) "github.com" 5))
         (issue (first (call "work-items-issues" items)))
         (pr (first (call "work-items-authored" items))))
    (check (equal (call "work-items-viewer" items) "me"))
    (check (equal (call "issue-info-forge" issue) '("github.com" "acme" "api")))
    (check (equal (call "issue-info-linked-branches" issue) '("fix-ledger")))
    (check (equal (call "pr-info-reviewers" pr) '("bob" "core")))
    (check (equal (call "pr-info-checks" pr) "SUCCESS"))
    (check (equal (call "pr-info-closing" pr) '((4182 . "Retry failed webhooks"))))
    (check (null (call "work-items-reviewing" items)) "empty search hits are dropped")
    (check (call "pending-review-p" pr))
    (check (equal (call "review-text" pr) "review: bob, core"))
    (check (equal (call "checks-text" pr) "✓ ci"))))

(deftest github-applies-to-agents
  (let* ((forge '("github.com" "acme" "api"))
         (items (call "parse-work-items" (parse-json *work-items-reply*) "github.com" (call "unix-now")))
         (pr (first (call "work-items-authored" items)))
         (cache-work (symbol-value (u "*work-items*")))
         (cache-prs (symbol-value (u "*pr-details*")))
         (cache-map (symbol-value (u "*pull-requests*")))
         (pr-key (call "pr-key" forge "retry"))
         (agent (call "make-agent" :session-id "gh" :forge forge :branch "retry" :state :idle)))
    (unwind-protect
         (progn
           (cache-put cache-work "github.com" items)
           (cache-put cache-prs (cons (call "forge-key" forge) 4190) pr)
           (cache-put cache-map pr-key (call "make-pr" :number 4190 :state "OPEN"))
           (call "apply-github" agent (call "unix-now"))
           (check (eql (call "ag-pr" agent) 4190))
           (check (eql (call "ag-issue" agent) 4182) "the PR's closing issue")
           (check (eq (call "ag-issue-source" agent) :pr))
           (check (eq (state agent) :waiting) "your PR, idle, awaiting review")
           (check (equal (call "ag-waiting-on" agent) "bob, core"))
           (check (null (call "ag-work-kind" agent)) "your own PR is not a review")
           (let ((linked (call "make-agent" :session-id "l" :forge forge :branch "fix-ledger" :state :idle)))
             (call "apply-github" linked (call "unix-now"))
             (check (eql (call "ag-issue" linked) 4199) "GitHub's linked branch")))
      (cache-remove cache-work "github.com")
      (cache-remove cache-prs (cons (call "forge-key" forge) 4190))
      (cache-remove cache-map pr-key))))

;;; Drawing

(deftest wrapping
  (check (equal (call "wrap-text" "one two three four" 9) '("one two" "three" "four")))
  (check (equal (call "wrap-text" "abcdefghij" 4) '("abcd" "efgh" "ij")) "long words break")
  (check (equal (call "wrap-text" "a b c d e f" 1 3) '("a" "b" "…"))))

(deftest span-clipping
  (let ((spans (call "clip-spans" (list (cons "ab" "1") (cons "cdef" nil)) 4)))
    (check (equal (mapcar #'car spans) '("ab" "cd"))))
  (let ((spans (call "clip-spans" (list (cons "ab" nil)) 4)))
    (check (= (reduce #'+ spans :key (lambda (s) (length (car s)))) 4) "padded")))

(deftest inbox-rows-show-titles
  (let ((agent (call "make-agent" :session-id "s1" :name "main-df" :state :done :state-since 0)))
    (check (equal (call "agent-label" agent) "main-df") "name when nothing better")
    (setf (slot-value agent (u "summary")) "Retry webhooks")
    (check (equal (call "agent-label" agent) "Retry webhooks"))
    (setf (slot-value agent (u "title")) "Fix the flaky webhook retries in the ledger service")
    (check (equal (call "agent-label" agent) "Fix the flaky webhook retries in the ledger service"))
    (let ((line (with-output-to-string (out)
                  (let ((escape nil))
                    (loop for char across (call "inbox-list-line" agent 30 nil 60)
                          do (cond ((char= char #\Esc) (setf escape t))
                                   ((not escape) (write-char char out))
                                   ((char= char #\m) (setf escape nil))))))))
      (check (= (display-width line) 30))
      (check (search "Fix the flaky" line))
      (check (search "1m" line) "age survives a long title"))))

(deftest tree-places-agents-off-your-items
  (let* ((forge '("forge.invalid" "acme" "api"))
         (agents (list (call "make-agent" :session-id "a" :name "a" :forge forge :branch "main" :pr 7)
                       (call "make-agent" :session-id "b" :name "b" :forge forge :branch "main" :pr 7)
                       (call "make-agent" :session-id "c" :name "c" :forge forge :branch "main" :issue 9)
                       (call "make-agent" :session-id "d" :name "d" :forge forge :branch "main")))
         (rows (cddr (first (call "tree-groups" (call "make-board" :agents agents))))))
    (check (equal (mapcar (u "trow-kind") rows) '(:pr :issue :branch)))
    (check (equal (mapcar (u "trow-number") rows) '(7 9 nil)))
    (check (= (length (call "trow-agents" (first rows))) 2) "agents on one PR share its row")))

(deftest tree-sorting
  (flet ((pr (number author title &optional closing)
           (call "make-trow" :kind :pr :number number :title title
                             :pr (call "make-pr-info" :number number :author author :title title
                                                      :closing (and closing (list (cons closing "x"))))))
         (numbers (order rows) (mapcar (u "trow-number") (call "sort-tree-rows" order rows))))
    (let ((rows (list (pr 10 "taylor" "Bump bazel" 3)
                      (call "make-trow" :kind :issue :number 5 :title "add cache")
                      (pr 30 "ann" "Zap it")
                      (pr 20 "taylor" "add tests" 7)
                      (call "make-trow" :kind :branch :title "Investigate"))))
      (check (equal (numbers nil rows) '(10 5 30 20 nil)) "GitHub's order")
      (check (equal (numbers :pr rows) '(30 20 10 5 nil)) "newest PR first, rows without one last")
      (check (equal (numbers :issue rows) '(20 5 10 30 nil)) "issues, PRs by the issue they close")
      (check (equal (numbers :title rows) '(5 20 10 nil 30)))
      (check (equal (numbers :author rows) '(30 20 10 5 nil)) "author, then newest PR"))))

(deftest char-widths
  (check (= (display-width "⠋") 1) "braille spinner")
  (check (= (display-width "●◐◆◌○") 5))
  (check (= (display-width "✅") 2))
  (check (= (display-width "💩") 2)))

(defrecord (live-record (:conc-name lr-)) a)

(deftest records-take-new-slots-live
  ;; The registry and open views keep their instances across a reload.
  (let ((record (make-live-record :a 1)))
    (handler-bind ((warning #'muffle-warning))
      (eval '(defrecord (live-record (:conc-name lr-)) a (b (list :fresh)))))
    (check (eql (funcall 'lr-a record) 1))
    (check (equal (funcall 'lr-b record) '(:fresh)) "a new slot gets its initform")
    (check (equal (funcall 'lr-b (funcall 'copy-live-record record)) '(:fresh)))
    (check (funcall 'live-record-p record))))

(deftest worktrees-show-their-agents
  (let* ((forge '("forge.invalid" "acme" "api"))
         (cache-map (symbol-value (u "*pull-requests*")))
         (pr-key (call "pr-key" forge "fix-retries"))
         (main (call "make-worktree" :path "/w/main" :forge forge :branch "main"))
         (fix (call "make-worktree" :path "/w/fix" :forge forge :branch "fix-retries"))
         (worktrees (list main fix)))
    (flet ((home (&rest initargs)
             (call "agent-worktree" (apply (u "make-agent") :forge forge initargs) worktrees)))
      (unwind-protect
           (progn
             (cache-put cache-map pr-key (call "make-pr" :number 42 :state "OPEN"))
             (check (eq (home :repo "/w/main" :branch "main" :pr 42) fix)
                    "an agent in the main checkout shows on its PR's worktree")
             (check (eq (home :repo "/w/main" :branch "main" :pr 99) main)
                    "a PR without a worktree leaves it where it runs")
             (check (eq (home :repo "/w/fix" :branch "fix-retries") fix))
             (check (null (home :repo "/elsewhere" :branch "other"))))
        (cache-remove cache-map pr-key)))
    (check (equal (call "worktree-agents-cell" '()) ""))
    (let ((agents (list (call "make-agent" :state :needs-you :title "Fix retries")
                        (call "make-agent" :state :idle :title "Other"))))
      (check (equal (call "worktree-agents-cell" agents) "● Fix retries +1")))))

(deftest prs-in-other-repositories
  (let ((forge '("forge.invalid" "acme" "api")))
    (flet ((agent (source links)
             (call "make-agent" :forge forge :pr 105 :pr-source source :session-prs links)))
      (let ((elsewhere (agent :reported '(("acme/meta" . 105) ("acme/api" . 7)))))
        (check (equal (call "agent-pr-forge" elsewhere) '("forge.invalid" "acme" "meta"))
               "the session linked the PR only in another repository")
        (check (equal (call "agent-pr-text" elsewhere) "PR acme/meta#105")))
      (check (equal (call "agent-pr-forge" (agent :reported '(("acme/meta" . 105) ("acme/api" . 105)))) forge)
             "linked in its own repository too")
      (check (equal (call "agent-pr-forge" (agent :branch '(("acme/meta" . 105)))) forge)
             "the branch's own PR")
      (check (equal (call "agent-pr-text" (agent :reported '())) "PR #105")))))
