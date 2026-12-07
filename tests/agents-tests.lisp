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

;;; Subagents

(defmacro with-registry-parent ((parent &rest initargs) &body body)
  "Run BODY with PARENT, a session in the live registry, removing it and its
subagents' rows afterwards."
  (let ((id (gensym)))
    `(let* ((,id (format nil "test-~A" (random 1000000000)))
            (,parent (sb-thread:with-recursive-lock ((symbol-value (u "*agents-lock*")))
                       (setf (gethash ,id (symbol-value (u "*agents*")))
                             (call "make-agent" :session-id ,id :name "main-39" ,@initargs)))))
       (unwind-protect (progn ,@body)
         (let ((table (symbol-value (u "*agents*"))))
           (loop for key in (loop for key being the hash-keys of table collect key)
                 when (uiop:string-prefix-p ,id key) do (remhash key table)))))))

(defun sub-of (parent label)
  (call "find-agent" (call "subagent-key" (call "ag-session-id" parent) label)))

(deftest agent-status-arguments
  (multiple-value-bind (sub report)
      (call "parse-agent-status-args" '("--sub" "7999" "--title" "PR 7999" "--waiting-on" "user" "Which" "reviewer?"))
    (check (equal sub "7999"))
    (check (equal (getf report :title) "PR 7999"))
    (check (eq (getf report :kind) :waiting) "--waiting-on implies waiting")
    (check (equal (getf report :summary) "Which reviewer?")))
  (multiple-value-bind (sub report) (call "parse-agent-status-args" '("--sub" "a1" "--kind" "done"))
    (check (equal sub "a1"))
    (check (eq (getf report :kind) :done)))
  (check (null (call "parse-agent-status-args" '("--issue" "#12" "fix"))) "no label: the session's own")
  (flet ((usage-error-p (args)
           (handler-case (progn (call "parse-agent-status-args" args) nil)
             (command-failed (condition) (= (tool-server::command-failed-code condition) 2)))))
    (check (usage-error-p '("--kind" "done")) "done is for subagents")
    (check (usage-error-p '("--title" "x")) "--title needs --sub")
    (check (usage-error-p '("--sub")) "--sub needs a label")
    (check (usage-error-p '("--kind" "sleeping")))))

(deftest waiting-on-the-user
  (let ((login (sb-posix:getenv "USER")))
    (check (call "waiting-on-you-p" "user"))
    (check (call "waiting-on-you-p" " You "))
    (check (call "waiting-on-you-p" (string-capitalize login)))
    (check (call "waiting-on-you-p" (format nil "~A Surname" login)))
    (check (not (call "waiting-on-you-p" (format nil "~Ax" login))) "a longer name is someone else")
    (check (not (call "waiting-on-you-p" "CI")))
    (check (not (call "waiting-on-you-p" nil)))))

(deftest subagent-reports
  (with-registry-parent (parent :state :done :state-since 5)
    (call "report-to" parent "7999" :kind :implement :summary "Answer Domenic on PR 7999")
    (let ((sub (sub-of parent "7999")))
      (check sub "a report makes the row")
      (check (eq (state sub) :working))
      (check (equal (call "ag-title" sub) "Answer Domenic on PR 7999") "the first summary titles it")
      (check (eq (state parent) :done) "the session's own state stays")
      (check (null (call "ag-summary" parent)))
      (call "report-to" parent "7999" :kind :waiting :waiting-on "user" :summary "Rebase or merge main?")
      (check (eq (state sub) :needs-you))
      (check (equal (call "ag-pending" sub) "Rebase or merge main?"))
      (check (equal (call "ag-title" sub) "Answer Domenic on PR 7999") "the title stays")
      (call "report-to" parent "7999" :kind :waiting :waiting-on "CI" :summary "Waiting for CI")
      (check (eq (state sub) :waiting))
      (check (null (call "ag-pending" sub)))
      (call "report-to" parent "7999" :pr 7999 :summary "CI green, pushing")
      (check (eq (state sub) :waiting) "a summary alone keeps the state")
      (check (eql (call "ag-pr" sub) 7999))
      (call "report-to" parent "7999" :kind :done)
      (check (eq (state sub) :gone) "done ends the row"))))

(deftest subagent-hooks
  (with-registry-parent (parent :state :done :state-since 5)
    (flet ((sub-hook (json) (call "apply-subagent-hook-event" parent (parse-json json) 2000)))
      (check (eq (sub-hook "{\"hook_event_name\":\"SubagentStart\",\"agent_id\":\"\",\"agent_type\":\"\"}") :ignored)
             "internal agents get no row")
      (let ((sub (sub-hook "{\"hook_event_name\":\"SubagentStart\",\"agent_id\":\"a0b8\",\"agent_type\":\"general-purpose\",\"transcript_path\":\"/p/s1.jsonl\"}")))
        (check (eq sub (sub-of parent "a0b8")))
        (check (eq (state sub) :working))
        (check (equal (call "ag-meta-path" sub) "/p/s1/subagents/agent-a0b8.meta.json"))
        (check (equal (call "ag-agent-type" sub) "general-purpose"))
        (check (eq (sub-hook "{\"hook_event_name\":\"PreToolUse\",\"agent_id\":\"a0b8\",\"agent_type\":\"general-purpose\",\"tool_name\":\"Bash\",\"tool_input\":{\"command\":\"echo hi\"}}")
                   sub))
        (check (equal (third (first (call "ag-events" sub))) "Bash echo hi"))
        (check (eq (state parent) :done) "the subagent's tools leave its session alone")
        (check (null (sub-hook "{\"hook_event_name\":\"PermissionRequest\",\"agent_id\":\"a0b8\",\"agent_type\":\"general-purpose\",\"tool_name\":\"Bash\"}"))
               "a permission prompt shows in the session's pane, so it is the session's")
        (check (null (sub-hook "{\"hook_event_name\":\"PreToolUse\",\"agent_id\":\"zzz\",\"agent_type\":\"main\",\"tool_name\":\"Bash\"}"))
               "tools of an agent without a row stay the session's")
        (sub-hook "{\"hook_event_name\":\"SubagentStop\",\"agent_id\":\"a0b8\",\"agent_type\":\"general-purpose\",\"last_assistant_message\":\"Done: PR answered.\"}")
        (check (eq (state sub) :gone))
        (check (equal (call "ag-last-message" sub) "Done: PR answered."))
        (sub-hook "{\"hook_event_name\":\"PostToolUse\",\"agent_id\":\"a0b8\",\"agent_type\":\"general-purpose\",\"tool_name\":\"Bash\"}")
        (check (eq (state sub) :gone) "a late asynchronous tool hook does not revive it")
        (check (eq (sub-hook "{\"hook_event_name\":\"SubagentStop\",\"agent_id\":\"other\",\"agent_type\":\"\"}") :ignored)))
      (let ((launched (call "note-subagent-launch" parent
                            (parse-json "{\"hook_event_name\":\"PostToolUse\",\"tool_name\":\"Agent\",\"transcript_path\":\"/p/s1.jsonl\",\"tool_input\":{\"subagent_type\":\"Explore\"},\"tool_response\":{\"status\":\"async_launched\",\"agentId\":\"bb12\",\"description\":\"PR 7999 answer Domenic\"}}"))))
        (check (eq launched (sub-of parent "bb12")) "a background launch makes the row")
        (check (equal (call "ag-title" launched) "PR 7999 answer Domenic"))
        (check (equal (call "ag-agent-type" launched) "Explore")))
      (check (null (call "note-subagent-launch" parent
                         (parse-json "{\"hook_event_name\":\"PostToolUse\",\"tool_name\":\"Agent\",\"tool_response\":{\"status\":\"completed\",\"agentId\":\"cc34\"}}")))
             "a finished foreground run makes no row"))))

(deftest subagent-start-reply-shape
  (let* ((parent (call "make-agent" :session-id "p" :name "main-39"))
         (sub (call "make-agent" :session-id "p/a0b8" :parent "p" :name "a0b8"))
         (reply (parse-json (call "subagent-start-reply" sub parent))))
    (check (equal (jget reply "hookSpecificOutput" "hookEventName") "SubagentStart"))
    (check (search "agent-status --sub a0b8 " (jget reply "hookSpecificOutput" "additionalContext")))
    (check (search "session \"main-39\"" (jget reply "hookSpecificOutput" "additionalContext")))))

(deftest subagent-rows-end
  (with-registry-parent (parent :state :working :state-since 5)
    (let ((now (+ (call "unix-now") 10)))
      (call "report-to" parent "x" :kind :implement :summary "busy")
      (let ((sub (sub-of parent "x"))
            (stale (symbol-value (u "*subagent-stale*"))))
        (check (null (call "subagent-ending" sub now)))
        (check (equal (call "subagent-ending" sub (+ now stale)) "no news"))
        (setf (slot-value sub (u "state")) :needs-you)
        (check (null (call "subagent-ending" sub (+ now stale))) "a question for you waits")
        (setf (slot-value parent (u "state")) :gone)
        (check (equal (call "subagent-ending" sub now) "session ended"))
        (setf (slot-value sub (u "parent")) "no-such-session")
        (check (equal (call "subagent-ending" sub now) "session ended"))))))

(defun plain (string)
  "STRING without SGR escapes."
  (with-output-to-string (out)
    (let ((escape nil))
      (loop for char across string
            do (cond ((char= char #\Esc) (setf escape t))
                     ((not escape) (write-char char out))
                     ((char= char #\m) (setf escape nil)))))))

(deftest subagents-nest-under-their-session
  (let* ((main (call "make-agent" :session-id "m" :name "main-39" :state :working :state-since 10))
         (other (call "make-agent" :session-id "o" :name "other" :state :working :state-since 20))
         (busy (call "make-agent" :session-id "m/a" :parent "m" :name "a" :title "PR 9220 fix CI"
                                  :state :working :state-since 30))
         (asking (call "make-agent" :session-id "m/b" :parent "m" :name "7999" :title "PR 7999 answer Domenic"
                                    :state :needs-you :pending "Rebase or merge?" :state-since 40))
         (agents (list busy main asking other)))
    (check (equal (mapcar (lambda (pair) (call "ag-session-id" (car pair)))
                          (call "nest-subagents" (call "sorted-agents" agents)))
                  '("o" "m" "m/b" "m/a"))
           "each session followed by its subagents, most urgent first")
    (check (equal (mapcar (lambda (pair) (call "ag-session-id" (car pair))) (call "nest-subagents" (list asking other)))
                  '("o" "m/b"))
           "a subagent whose session is not listed comes last")
    (let* ((board (call "make-board" :agents agents))
           (rows (call "inbox-rows" board)))
      (check (equal (mapcar (lambda (row) (if (eq (first row) :agent)
                                              (list (call "ag-session-id" (second row)) (third row))
                                              (second row)))
                            rows)
                    '(:needs-you ("m/b" "↳ main-39: ") :working ("o" nil) ("m" nil) ("m/a" "↳ ")))
             "the question is in needs you, named by its session; the rest nest")
      (check (eq (call "pane-agent" board asking) main) "its pane is its session's")
      (check (search "↳ main-39: PR 7999" (plain (call "inbox-list-line" asking 60 nil 50 "↳ main-39: "))))
      (check (search "+ 2 subagents" (call "inbox-title" board)))
      (check (search "subagent 7999 of main-39"
                     (format nil "~{~A~}" (mapcar #'car (first (rest (call "agent-detail-lines" board asking 80 20 50))))))))
    (check (null (call "tree-groups" (call "make-board" :agents (list busy asking)))) "the work tree leaves them out")))

(deftest hooks-cover-subagents
  (let ((settings (parse-json (to-json (call "hooks-settings")))))
    (check (null (jget settings "hooks" "SubagentStart" 0 "hooks" 0 "async")) "its reply reaches the subagent only when synchronous")
    (check (eq (jget settings "hooks" "SubagentStop" 0 "hooks" 0 "async") t))))

(deftest mcp-subagent-reports
  (with-registry-parent (parent :state :idle :state-since 5)
    (flet ((report (arguments)
             (mcp (format nil "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/call\",\"params\":{\"name\":\"report_status\",\"arguments\":~A}}" arguments)
                  (lambda () parent))))
      (check (null (jget (report "{\"sub\":7999,\"waiting_on\":\"user\",\"summary\":\"Which base?\"}") "result" "isError")))
      (let ((sub (sub-of parent "7999")))
        (check (and sub (eq (state sub) :needs-you)) "waiting_on alone means waiting")
        (check (eq (state parent) :idle)))
      (check (eq (jget (report "{\"kind\":\"done\"}") "result" "isError") t) "done needs sub")
      (check (member "done" (jget (mcp "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"tools/list\"}")
                                  "result" "tools" 0 "inputSchema" "properties" "kind" "enum")
                     :test #'equal)))))
