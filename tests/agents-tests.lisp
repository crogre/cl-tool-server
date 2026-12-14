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
    (check (null (jget settings "hooks" "UserPromptSubmit" 0 "hooks" 0 "async")) "it may carry a budget alert")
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
                '("report_status" "list_agents" "send_message" "start_agent")))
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
  (check (= (display-width "✔✓✗✎⚠") 5) "dingbats without emoji presentation are narrow")
  (check (= (display-width "⚡⭐❌") 6))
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

;;; Cost and context

(defun assistant (id model usage &key sidechain)
  (parse-json (format nil "{\"type\":\"assistant\",~:[~;\"isSidechain\":true,~]\"message\":{\"id\":~S,\"model\":~S,\"usage\":~A}}"
                      sidechain id model usage)))

(deftest usage-accounting
  (let ((total (call "make-usage-total")))
    (call "account-entry" total (assistant "m1" "claude-opus-5-5" "{\"input_tokens\":1000000,\"output_tokens\":10}") t)
    ;; The same message again, for its next content block, with its final output count.
    (call "account-entry" total (assistant "m1" "claude-opus-5-5" "{\"input_tokens\":1000000,\"output_tokens\":1000000}") t)
    (check (< (abs (- (call "usage-total-cost" total) 24.0)) 0.001) "a message counts once, at its latest figures")
    (check (= (call "usage-total-output" total) 1000000))
    (call "account-entry" total (assistant "m2" "claude-opus-5-5"
                                           "{\"input_tokens\":10,\"cache_read_input_tokens\":5000,\"cache_creation_input_tokens\":200,\"cache_creation\":{\"ephemeral_5m_input_tokens\":0,\"ephemeral_1h_input_tokens\":200}}")
          t)
    (check (= (call "usage-total-context" total) 5210) "context: input, cache reads and writes of the last call")
    (call "account-entry" total (assistant "s1" "claude-haiku-4-5" "{\"input_tokens\":999999}") nil)
    (check (= (call "usage-total-context" total) 5210) "a subagent's calls do not fill the context")
    (check (equal (call "usage-total-model" total) "claude-opus-5-5"))
    (call "account-entry" total (assistant "x" "<synthetic>" "{\"input_tokens\":5}") t)
    (check (= (call "usage-total-context" total) 5210) "synthetic messages are no API calls"))
  (check (equal (call "model-price" "claude-opus-4-5-20251101") '(5.0 25.0 0.50)) "the longest prefix wins")
  (check (null (call "model-price" "gpt-4")))
  (check (eql (call "crossed-threshold" 16 '(5 15 30) 5) 15))
  (check (null (call "crossed-threshold" 16 '(5 15 30) 15)) "each threshold alerts once")
  (check (equal (call "format-cost" 3.456) "$3.46"))
  (check (equal (call "format-tokens" 212345) "212k")))

(deftest usage-from-a-file
  (let ((path (format nil "~A/usage-test-~D.jsonl" (uiop:native-namestring (uiop:temporary-directory)) (random 1000000)))
        (total (call "make-usage-total")))
    (unwind-protect
         (progn
           (with-open-file (out path :direction :output :if-exists :supersede)
             (format out "{\"type\":\"user\",\"message\":{\"content\":\"hi\"}}~%")
             (format out "{\"type\":\"assistant\",\"message\":{\"id\":\"a\",\"model\":\"claude-sonnet-4-6\",\"usage\":{\"input_tokens\":100}}}~%")
             (format out "{\"type\":\"assistant\",\"message\":{\"id\":\"b\""))  ; a line still being written
           (check (call "account-file" total path t) "read to its end")
           (check (= (call "usage-total-input" total) 100))
           (with-open-file (out path :direction :output :if-exists :append)
             (format out ",\"model\":\"claude-sonnet-4-6\",\"usage\":{\"input_tokens\":7}}}~%"))
           (call "account-file" total path t)
           (check (= (call "usage-total-input" total) 107) "the finished line counts on the next pass"))
      (ignore-errors (delete-file path)))))

;;; Review threads and the focus view

(defparameter *threads-node*
  "{\"updatedAt\":\"2026-12-01T10:00:00Z\",\"reviewThreads\":{\"nodes\":[
     {\"id\":\"T1\",\"isResolved\":false,\"isOutdated\":false,\"path\":\"src/a/retry.py\",\"line\":12,
      \"opener\":{\"totalCount\":2,\"nodes\":[{\"author\":{\"login\":\"bob\"},\"body\":\"Why?\",\"url\":\"t1\",\"createdAt\":\"x\"}]},
      \"recent\":{\"nodes\":[{\"author\":{\"login\":\"me\"},\"url\":\"c1\",\"viewerDidAuthor\":true},
                           {\"author\":{\"login\":\"bob\"},\"url\":\"c2\",\"viewerDidAuthor\":false}]}},
     {\"id\":\"T2\",\"isResolved\":false,\"path\":\"b.py\",\"line\":null,
      \"opener\":{\"totalCount\":1,\"nodes\":[{\"author\":{\"login\":\"ann\"},\"body\":\"Nit\",\"url\":\"t2\"}]},
      \"recent\":{\"nodes\":[{\"author\":{\"login\":\"me\"},\"url\":\"c3\",\"state\":\"PENDING\",\"viewerDidAuthor\":true}]}},
     {\"id\":\"T3\",\"isResolved\":true,\"path\":\"c.py\",\"line\":1,
      \"opener\":{\"totalCount\":1,\"nodes\":[{\"author\":{\"login\":\"ann\"},\"body\":\"Old\",\"url\":\"t3\"}]},
      \"recent\":{\"nodes\":[{\"author\":{\"login\":\"ann\"},\"url\":\"c4\"}]}},
     {\"id\":\"T4\",\"isResolved\":false,\"path\":\"d.py\",\"line\":4,
      \"opener\":{\"totalCount\":1,\"nodes\":[{\"author\":{\"login\":\"dependabot[bot]\"},\"body\":\"Bump\",\"url\":\"t4\"}]},
      \"recent\":{\"nodes\":[{\"author\":{\"login\":\"dependabot[bot]\"},\"url\":\"c5\"}]}}]}}")

(defun threads-fixture ()
  (call "pr-threads-threads" (call "parse-threads" (parse-json *threads-node*) "me" 100)))

(deftest thread-parsing-and-waiting
  (let* ((threads (threads-fixture))
         (t1 (first threads)) (t2 (second threads)) (t3 (third threads)) (t4 (fourth threads)))
    (check (= (length threads) 4))
    (check (equal (call "thread-place" t1) "retry.py:12"))
    (check (equal (call "thread-place" t2) "b.py"))
    (check (equal (call "thread-last-author" t1) "bob"))
    (check (call "thread-viewer-in" t1))
    (check (call "thread-waits-p" t1 "me") "bob spoke last")
    (check (not (call "thread-waits-p" t2 "me")) "you spoke last")
    (check (call "thread-last-pending" t2) "your reply is still a draft")
    (check (equal (call "thread-state-text" t2 "me") "your reply is a draft"))
    (check (not (call "thread-waits-p" t3 "me")) "resolved")
    (check (not (call "thread-waits-p" t4 "me")) "bots do not wait on you")))

(defun with-threads (pr threads thunk)
  (let ((key (call "pr-cache-key" pr))
        (cache (symbol-value (u "*threads*"))))
    (unwind-protect
         (progn (cache-put cache key (call "make-pr-threads" :threads threads :fetched 0))
                (funcall thunk))
      (cache-remove cache key))))

(deftest focus-groups-by-what-is-next
  (let* ((forge '("forge.invalid" "acme" "api"))
         (threads (threads-fixture)))
    (flet ((pr (number &rest initargs)
             ;; INITARGS first: the leftmost of two equal keywords wins.
             (apply (u "make-pr-info") (append initargs (list :number number :forge forge :author "me" :state "OPEN"))))
           (group (pr) (call "focus-group-of" pr "me")))
      (let ((replying (pr 1)))
        (with-threads replying threads
          (lambda ()
            (check (eq (group replying) :reply))
            (check (= (length (call "waiting-threads" replying "me")) 1) "only bob's thread waits"))))
      (check (eq (group (pr 2 :review-decision "CHANGES_REQUESTED")) :changes))
      (check (eq (group (pr 3 :checks "FAILURE")) :ci))
      (check (eq (group (pr 4 :checks "FAILURE" :draft t)) :draft) "a draft's CI can wait")
      (check (eq (group (pr 41 :mergeable "CONFLICTING" :draft t)) :draft) "so can its conflicts")
      (check (eq (group (pr 5 :mergeable "CONFLICTING")) :conflicts))
      (check (eq (group (pr 6 :review-decision "APPROVED")) :merge))
      (check (eq (group (pr 7)) :waiting))
      ;; Someone else's PR: only the threads you wrote in concern you.
      (let ((theirs (pr 8 :author "bob")))
        (with-threads theirs threads
          (lambda ()
            (check (equal (mapcar (u "thread-id") (call "watched-threads" theirs "me")) '("T1" "T2"))
                   "yours, waiting first")))))))

(deftest focus-rows-sort-by-threads
  (flet ((row (depth) (call "make-trow" :depth depth)))
    (let* ((a (row 0)) (b (row 0)) (b1 (row 1)) (b2 (row 1)) (c (row 0)) (c1 (row 1)))
      (check (equal (call "sort-focus-rows" (list a b b1 b2 c c1)) (list b b1 b2 c c1 a))))))

;;; Stacks

(deftest stacks-follow-branches
  (let* ((forge '("forge.invalid" "acme" "api"))
         (prs (loop for (number head base) in '((10 "a" "main") (11 "b" "a") (12 "c" "b") (13 "d" "a")
                                                (20 "x" "main") (30 "y" "gone"))
                    collect (call "make-pr-info" :number number :head-ref head :base-ref base
                                                 :default-branch "main" :forge forge))))
    (check (equal (mapcar (u "pr-info-number") (call "stack-roots" prs)) '(10 20 30)))
    (check (equal (mapcar (lambda (entry) (cons (call "pr-info-number" (car entry)) (cdr entry)))
                          (call "stack-chain" (first prs) prs))
                  '((10 . 0) (11 . 1) (12 . 2) (13 . 1)))
           "depth first, each PR above the one it builds on")
    (check (null (call "stack-note" (first prs) prs)))
    (check (search "gone" (call "stack-note" (sixth prs) prs)) "its base went away")))

;;; Rows of work

(deftest tree-prefixes
  (let ((rows (mapcar (lambda (depth) (call "make-trow" :depth depth)) '(0 1 1 2 0))))
    (call "mark-last-and-prefix" rows)
    (check (equal (mapcar (u "trow-prefix") rows) '("├─ " "│  ├─ " "│  └─ " "│     └─ " "└─ ")))))

(deftest filters-keep-the-tree-whole
  (let* ((board (call "make-board" :filter "needle"))
         (parent (call "make-trow" :kind :parent :number 1 :title "Epic"))
         (match (call "make-trow" :kind :pr :number 2 :title "the needle" :depth 1))
         (child (call "make-trow" :kind :thread :number 2 :title "x" :depth 2
                                  :thread (call "make-review-thread" :path "a" :line 1)))
         (other (call "make-trow" :kind :pr :number 3 :title "hay" :depth 1)))
    (check (equal (call "filter-items" board "group" (list parent match child other)) (list parent match child))
           "the row above a match and the rows under it stay")))

(deftest issues-nest-under-their-parents
  (let* ((forge '("forge.invalid" "acme" "api"))
         (chain-a '((1 "Epic" "Epic" 1 4) (2 "Feature" "Feature" 0 2)))
         (task (lambda (number) (call "make-trow" :kind :issue :forge forge :number number :title "t")))
         (rows (call "issue-tree-rows"
                     (list (cons (rest chain-a) (funcall task 30))
                           (cons '() (funcall task 40))
                           (cons (rest chain-a) (funcall task 20))))))
    (check (equal (mapcar (lambda (row) (list (call "trow-kind" row) (call "trow-number" row) (call "trow-depth" row)))
                          rows)
                  '((:parent 2 0) (:issue 20 1) (:issue 30 1) (:issue 40 0)))
           "the feature shows once, its tasks under it")
    (check (equal (call "trow-note" (first rows)) "0 of 2 done"))))

(deftest start-prompts
  (check (equal (call "fill-template" "Fix {url}: {title}{nope}" '(:url "u" :title "T")) "Fix u: T{nope}"))
  (check (equal (call "fill-template" "{a}{b}" '(:a nil :b 2)) "2") "NIL leaves nothing")
  (let* ((thread (first (threads-fixture)))
         (pr (call "make-pr-info" :number 5 :url "pr-url" :title "Retry"))
         (prompt (call "start-prompt" (call "make-trow" :kind :thread :url "t1" :pr pr :thread thread))))
    (check (search "retry.py:12" prompt))
    (check (search "pr-url" prompt))
    (check (search "bob wrote last" prompt))))

;;; Views, keys, help and hints

(defun fake-board (&rest initargs)
  (apply (u "make-board") initargs))

(deftest views-are-registered-and-switch
  (let ((ids (call "view-ids")))
    (check (equal ids '(:inbox :tree :focus :stacks :issues :sessions)))
    (let ((board (fake-board :view :inbox)))
      (call "board-key" board :tab '())
      (check (eq (call "bd-view" board) :tree))
      (call "board-key" board :backtab '())
      (call "board-key" board :backtab '())
      (check (eq (call "bd-view" board) :sessions) "shift-tab wraps around")
      (call "board-key" board #\3 '())
      (check (eq (call "bd-view" board) :focus))
      (call "board-key" board #\9 '())
      (check (eq (call "bd-view" board) :focus) "a digit with no view does nothing"))))

(deftest help-lists-every-view-and-key
  (dolist (id (call "view-ids"))
    (let* ((board (fake-board :view id))
           (help (format nil "~{~A~%~}" (call "help-lines" board)))
           (view (call "find-view" id)))
      (dolist (other (call "view-ids"))
        (check (search (call "view-label" (call "find-view" other)) help) (format nil "~A names ~A" id other)))
      (dolist (binding (append (call "view-bindings" view) (symbol-value (u "*global-bindings*"))))
        (check (search (call "binding-label" binding) help)
               (format nil "~A's help has ~A" id (call "binding-label" binding)))))))

(deftest status-hints-follow-the-selection
  (let* ((asking (call "make-agent" :session-id "a" :name "a" :state :needs-you :pending "Permission: Bash ls"))
         (ended (call "make-agent" :session-id "b" :name "b" :state :gone))
         (board (fake-board :view :inbox :agents (list asking ended) :all t)))
    (flet ((status (agent)
             (setf (slot-value board (u "cursor")) (call "ag-session-id" agent))
             (call "board-status" board (call "inbox-rows" board))))
      (check (search "a/n allow/deny" (status asking)))
      (check (not (search "U reopen" (status asking))))
      (check (search "U reopen" (status ended)))
      (check (search "tab views" (status ended)))
      (check (search "? help" (status ended))))))

(deftest view-bar-numbers-the-views
  (let* ((board (fake-board :view :focus))
         (text (format nil "~{~A~}" (mapcar #'car (call "view-bar" board 200)))))
    (check (search "1 inbox" text))
    (check (search "3 focus" text))
    (check (search "6 sessions" text))))

;;; News, notifications and GitHub's replies

(deftest pr-news-for-notifications
  (flet ((pr (&rest initargs) (apply (u "make-pr-info") :number 1 initargs)))
    (check (equal (call "pr-news" (pr :reviews '(("bob" . "COMMENTED")))
                         (pr :reviews '(("bob" . "APPROVED")) :checks "FAILURE") "me")
                  '("approved by bob" "CI failed")))
    (check (null (call "pr-news" (pr :checks "FAILURE") (pr :checks "FAILURE") "me")) "old news")
    (check (null (call "pr-news" (pr) (pr :reviews '(("me" . "APPROVED")))  "me")) "your own review is no news"))
  (let* ((threads (threads-fixture))
         (older (list (call "copy-review-thread" (first threads)))))
    (setf (slot-value (first older) (u "last-url")) "c1")
    (check (equal (call "thread-news" older threads "me") '("1 new comment by bob")))
    (check (null (call "thread-news" threads threads "me")))))

(deftest http-replies
  (multiple-value-bind (status headers body)
      (call "parse-http-reply" (format nil "HTTP/2.0 200 OK~C~CX-Poll-Interval: 60~C~CLast-Modified: Thu, 03 Dec 2026~C~C~C~C[]"
                                       #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline))
    (check (eql status 200))
    (check (equal (cdr (assoc "x-poll-interval" headers :test #'equal)) "60"))
    (check (equal (cdr (assoc "last-modified" headers :test #'equal)) "Thu, 03 Dec 2026"))
    (check (equal body "[]")))
  (check (eql (call "parse-http-reply" (format nil "HTTP/2.0 304 Not Modified~%~%")) 304)))

;;; Closed sessions and messages

(deftest closed-sessions-are-remembered
  (let ((path (format nil "~A/closed-test-~D.sexp" (uiop:native-namestring (uiop:temporary-directory)) (random 1000000))))
    (progv (list (u "*closed-file*") (u "*closed-sessions*")) (list (pathname path) :unread)
      (unwind-protect
           (let ((agent (call "make-agent" :session-id "s9" :name "nine" :state :gone :state-since 50
                                           :transcript "/x.jsonl" :cwd "/w")))
             (call "remember-closed" (list agent))
             (call "remember-closed" (list agent))
             (check (= (length (call "closed-sessions")) 1) "once")
             (setf (symbol-value (u "*closed-sessions*")) :unread)
             (check (equal (call "closed-session-name" (first (call "closed-sessions"))) "nine") "read back from disk")
             (call "forget-closed" "s9")
             (check (null (call "closed-sessions"))))
        (ignore-errors (delete-file path))))))

(deftest messages-wait-for-the-prompt
  (let ((agent (call "make-agent" :session-id "m" :name "m" :state :needs-you
                                  :zellij-session "nowhere" :zellij-pane "1")))
    (check (search "Queued" (call "send-agent-message" agent "boss" "status?")))
    (check (= (length (call "ag-messages" agent)) 1) "not typed into a permission prompt"))
  (check (search "not the user's approval" (call "agent-message-text" "boss" "hi")))
  (check (search "no zellij pane" (call "send-agent-message" (call "make-agent" :session-id "n" :name "n") "boss" "x"))))

(deftest mcp-messages-need-a-known-agent
  (check (eq (jget (mcp "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/call\",\"params\":{\"name\":\"send_message\",\"arguments\":{\"to\":\"no-such-agent-x\",\"text\":\"hi\"}}}")
                   "result" "isError")
             t)))

(deftest issue-chains-join-up
  (let* ((forge '("forge.invalid" "acme" "api"))
         (cache (symbol-value (u "*issue-chains*")))
         (key (call "forge-key" forge)))
    (flet ((chain (number &rest above)
             (cons (cons key number)
                   (call "make-issue-chain" :number number
                                            :chain (mapcar (lambda (n) (list n (format nil "i~D" n) "Epic" 0 0)) above))))
           (row (number) (call "make-trow" :kind :issue :forge forge :number number)))
      (unwind-protect
           (progn
             ;; 12 sits deeper than one fetch reaches: its chain stops at 3.
             (cache-put cache "forge.invalid" (list* 0 nil (list (chain 10 1 3) (chain 12 3 10 11))))
             (let ((chains (call "full-chains" (list (row 10) (row 12)))))
               (check (equal (mapcar #'first (gethash (cons key 12) chains)) '(1 3 10 11))
                      "the chain of 10 supplies the top")
               (check (equal (mapcar #'first (gethash (cons key 10) chains)) '(1 3)))))
        (cache-remove cache "forge.invalid")))))

(deftest quiet-agents
  (let ((agent (call "make-agent" :session-id "q" :state :working :state-since 1000 :active-at 1100)))
    (check (= (call "agent-quiet-seconds" agent 1700) 600))
    (check (not (call "agent-stalled-p" agent 1700)) "ten minutes is still fine")
    (check (call "agent-stalled-p" agent 1701))
    (setf (slot-value agent (u "events")) (list (list 1100 :tool "Bash bazel build //...")))
    (check (equal (call "agent-running-tool" agent) "Bash bazel build //...") "a long build is named")
    (setf (slot-value agent (u "state")) :done)
    (check (null (call "agent-quiet-seconds" agent 5000)) "only working agents go quiet")))

(deftest notifier-starts-quietly
  (let ((agents (symbol-value (u "*agents*")))
        (agent (call "make-agent" :session-id "notify-test" :name "n" :state :needs-you :state-since 7)))
    (progv (list (u "*notify-baseline*") (u "*notifications-enabled*")) (list nil nil)
      (unwind-protect
           (progn
             (setf (gethash "notify-test" agents) agent)
             (call "notify-pass")
             (check (eql (call "ag-notified" agent) 7) "noted on the first pass, without notifying")
             (check (symbol-value (u "*notify-baseline*"))))
        (remhash "notify-test" agents)))))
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
         (sub (call "make-agent" :session-id "p/a0b8" :in-session "p" :name "a0b8"))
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
        (setf (slot-value sub (u "in-session")) "no-such-session")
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
         (busy (call "make-agent" :session-id "m/a" :in-session "m" :name "a" :title "PR 9220 fix CI"
                                  :state :working :state-since 30))
         (asking (call "make-agent" :session-id "m/b" :in-session "m" :name "7999" :title "PR 7999 answer Domenic"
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
      (check (search "+ 2 subagents" (call "inbox-info" board)))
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

;;; gh-status

(deftest check-counts-and-review-teams
  (let ((pr (call "parse-pr-info"
                  (parse-json "{\"number\":7,\"reviewDecision\":null,
                     \"commits\":{\"nodes\":[{\"commit\":{\"committedDate\":\"2026-12-02T00:00:00Z\",
                       \"statusCheckRollup\":{\"state\":\"PENDING\",\"contexts\":{
                         \"checkRunCountsByState\":[{\"state\":\"SUCCESS\",\"count\":30},{\"state\":\"NEUTRAL\",\"count\":1},
                           {\"state\":\"FAILURE\",\"count\":2},{\"state\":\"IN_PROGRESS\",\"count\":3},{\"state\":\"SKIPPED\",\"count\":4}],
                         \"statusContextCountsByState\":[{\"state\":\"PENDING\",\"count\":1}]}}}}]},
                     \"reviewRequests\":{\"nodes\":[{\"requestedReviewer\":{\"login\":\"ann\"}},{\"requestedReviewer\":{\"name\":\"Build Team\"}}]},
                     \"latestReviews\":{\"nodes\":[{\"author\":{\"login\":\"bob\"},\"state\":\"APPROVED\",\"submittedAt\":\"2026-12-01T00:00:00Z\"}]}}")
                  '("forge.invalid" "acme" "api") 0)))
    (check (equal (call "pr-info-check-counts" pr) '(:passed 31 :failed 2 :pending 4 :skipped 4)))
    (check (equal (call "pr-info-reviewers" pr) '("ann" "Build Team")))
    (check (equal (call "pr-info-review-teams" pr) '("Build Team")))
    (check (call "pr-approved-p" pr) "approved, where the branch requires no review")
    (check (eq (call "focus-group-of" pr "me") :merge))
    (check (equal (call "pr-info-reviewed-at" pr) '(("bob" . "2026-12-01T00:00:00Z"))))
    (check (search "+commits" (format nil "~{~A~}" (mapcar #'car (call "your-review-spans" pr "bob"))))
           "a commit came after bob's review")
    (check (equal (mapcar #'car (call "checks-spans" pr)) '("✗2 " "…4 " "✓31")) "failures first"))
  (check (null (call "parse-check-counts" (parse-json "{\"checkRunCountsByState\":[{\"state\":\"SUCCESS\",\"count\":0}]}")))
         "no checks at all"))

(defparameter *issues-reply*
  "{\"assigned\":{\"nodes\":[
     {\"number\":10,\"title\":\"Task\",\"state\":\"OPEN\",\"url\":\"u10\",\"issueType\":{\"name\":\"Task\"},
      \"repository\":{\"nameWithOwner\":\"acme/api\"},
      \"closedByPullRequestsReferences\":{\"nodes\":[{\"number\":5,\"state\":\"MERGED\",\"isDraft\":false,\"url\":\"p5\",\"repository\":{\"nameWithOwner\":\"acme/api\"}}]},
      \"parent\":{\"number\":2,\"title\":\"Feature\",\"state\":\"OPEN\",\"issueType\":{\"name\":\"Feature\"},
                  \"parent\":{\"number\":1,\"title\":\"Epic\",\"state\":\"OPEN\",\"issueType\":{\"name\":\"Epic\"},
                              \"subIssuesSummary\":{\"total\":4,\"completed\":1}}}}]},
   \"closed\":{\"nodes\":[
     {\"number\":11,\"title\":\"Done in an open epic\",\"state\":\"CLOSED\",\"issueType\":{\"name\":\"Task\"},
      \"repository\":{\"nameWithOwner\":\"acme/api\"},
      \"parent\":{\"number\":2,\"title\":\"Feature\",\"state\":\"OPEN\",\"issueType\":{\"name\":\"Feature\"},
                  \"parent\":{\"number\":1,\"title\":\"Epic\",\"state\":\"OPEN\",\"issueType\":{\"name\":\"Epic\"},
                              \"subIssuesSummary\":{\"total\":4,\"completed\":1}}}},
     {\"number\":12,\"title\":\"Done in a closed epic\",\"state\":\"CLOSED\",\"issueType\":{\"name\":\"Task\"},
      \"repository\":{\"nameWithOwner\":\"acme/api\"},
      \"parent\":{\"number\":3,\"title\":\"Old epic\",\"state\":\"CLOSED\",\"issueType\":{\"name\":\"Epic\"}}},
     {\"number\":13,\"title\":\"Closed epic\",\"state\":\"CLOSED\",\"issueType\":{\"name\":\"Epic\"},
      \"repository\":{\"nameWithOwner\":\"acme/api\"}},
     {\"number\":14,\"title\":\"Closed, no epic\",\"state\":\"CLOSED\",\"repository\":{\"nameWithOwner\":\"acme/api\"}}]}}")

(deftest issues-under-open-epics
  (let* ((host "issues.invalid")
         (cache (symbol-value (u "*issue-chains*")))
         (entries (call "parse-issue-chains" (parse-json *issues-reply*) host))
         (issue (cdr (first entries))))
    (check (= (length entries) 5))
    (check (equal (call "issue-chain-state" issue) "OPEN"))
    (check (equal (mapcar (lambda (pr) (list (call "pr-info-number" pr) (call "pr-info-state" pr)))
                          (call "issue-chain-prs" issue))
                  '((5 "MERGED"))))
    (check (equal (mapcar #'first (call "issue-chain-chain" issue)) '(1 2)) "topmost first")
    (check (equal (sixth (first (call "issue-chain-chain" issue))) "OPEN"))
    (check (call "issue-flag-spans" issue (call "issue-chain-prs" issue)) "open, its only PR merged")
    (unwind-protect
         (progn
           (cache-put cache host (list* 0 nil entries))
           (let* ((board (call "make-board" :views (u "*gh-views*") :hosts (list host)))
                  (groups (call "issues-groups" board)))
             (check (equal (mapcar #'second groups) (list (list :epic "issues.invalid/acme/api" 1)))
                    "closed epics, and closed issues without an open epic, are left out")
             (check (equal (mapcar (lambda (row) (list (call "trow-kind" row) (call "trow-number" row) (call "trow-depth" row)))
                                   (cddr (first groups)))
                           '((:parent 2 0) (:issue 10 1) (:issue 11 1)))
                    "the feature between shows once, its tasks under it")
             (check (search "1/4 done" (first (first groups))))
             (let* ((rows (call "issues-rows" board))
                    (lines (call "draw-gh-rows" board rows 100 (length rows) (u "issue-line"))))
               (check (equal (remove-duplicates (mapcar (lambda (line) (display-width (strip-escapes line))) lines))
                             '(100))
                      "every line fills the width")
               (check (search "✔" (strip-escapes (fourth lines))) "the closed task is marked"))))
      (cache-remove cache host))))

(defun strip-escapes (string)
  "STRING without SGR and OSC 8 sequences."
  (with-output-to-string (out)
    (let ((i 0) (n (length string)))
      (loop while (< i n)
            do (let ((char (char string i)))
                 (cond ((and (char= char #\Esc) (< (1+ i) n) (char= (char string (1+ i)) #\[))
                        (setf i (1+ (position #\m string :start i))))
                       ((and (char= char #\Esc) (< (1+ i) n) (char= (char string (1+ i)) #\]))
                        (setf i (+ 2 (search (coerce '(#\Esc #\\) 'string) string :start2 i))))
                       (t (write-char char out) (incf i))))))))

(deftest links-take-no-columns
  (let ((line (fit-spans-to-width (list (cons "#42" (link-style "1" "https://x/42")) (cons " t" nil)) 8)))
    (check (search (format nil "~C]8;;https://x/42~C\\#42~C]8;;~C\\" #\Esc #\Esc #\Esc #\Esc) line))
    (check (equal (strip-escapes line) "#42 t   "))))

(deftest gh-views-are-their-own
  (check (equal (call "view-ids" (u "*gh-views*")) '(:prs :issues :reviews :workstreams :decisions)))
  (check (not (member :prs (call "view-ids"))) "the agents board keeps its views")
  (let ((board (call "make-board" :view :prs :views (u "*gh-views*") :title "gh-status")))
    (call "board-key" board :tab '())
    (check (eq (call "bd-view" board) :issues))
    (call "board-key" board #\3 '())
    (check (eq (call "bd-view" board) :reviews))
    (check (search "gh-status" (format nil "~{~A~}" (mapcar #'car (call "view-bar" board 120)))))))

(deftest ruleset-globs
  (flet ((m (pattern path) (call "glob-match-p" pattern path)))
    (check (m "**/BUILD.bazel" "BUILD.bazel") "**/ spans no directory too")
    (check (m "**/BUILD.bazel" "a/b/BUILD.bazel"))
    (check (not (m "**/BUILD.bazel" "a/BUILD.bazel.lock")))
    (check (m "**/*.bzl" "bazel/clang_tidy/clang_tidy.bzl"))
    (check (m "bazel/**/*" "bazel/x/y.txt"))
    (check (not (m "bazel/**/*" "src/bazel/x")))
    (check (m "iac*/**/*" "iac-internal/main.tf"))
    (check (m "MODULE.bazel" "MODULE.bazel"))
    (check (not (m "MODULE.bazel" "sub/MODULE.bazel")) "a pattern without a slash is the root's")
    (check (not (m "*.md" "docs/a.md")) "* stays within a directory")
    (check (m "docker.s?" "docker.sh"))))

(deftest approvals-from-rules
  (let* ((host "rules.invalid")
         (forge (list host "acme" "api"))
         (key (call "forge-key" forge))
         (rules (call "parse-branch-rules"
                      (parse-json "[{\"type\":\"pull_request\",\"parameters\":{\"required_approving_review_count\":1}},
                                    {\"type\":\"deletion\"},
                                    {\"type\":\"pull_request\",\"parameters\":{\"required_approving_review_count\":1,
                                      \"required_reviewers\":[{\"minimum_approvals\":1,\"file_patterns\":[\"MODULE.bazel\",\"**/BUILD.bazel\"],
                                                               \"reviewer\":{\"id\":7,\"type\":\"Team\"}}]}}]")
                      100))
         (pr (lambda (number &rest reviews)
               (call "make-pr-info" :number number :forge forge :base-ref "main" :author "me" :head-oid "abc"
                                    :reviews (mapcar (lambda (who) (cons who "APPROVED")) reviews))))
         (caches (list (symbol-value (u "*branch-rules*")) (symbol-value (u "*team-members*"))
                       (symbol-value (u "*pr-files*")))))
    (check (= (call "branch-rules-count" rules) 1))
    (check (equal (mapcar (u "review-rule-team-id") (call "branch-rules-rules" rules)) '(7)))
    (unwind-protect
         (progn
           (cache-put (first caches) (cons key "main") rules)
           (cache-put (second caches) (cons host 7) (list* 100 "Build Team" '("ann" "bob")))
           (cache-put (third caches) (cons key 1) (list "abc" "cpp/BUILD.bazel" "README.md"))
           (cache-put (third caches) (cons key 2) (list "abc" "README.md"))
           (let ((outsider (funcall pr 1 "carl")))
             (check (equal (multiple-value-list (call "pr-approvals" outsider)) '(1 2 ("Build Team")))
                    "a BUILD.bazel needs the team besides anyone")
             (check (not (call "pr-ready-p" outsider)))
             (check (eq (call "focus-group-of" outsider "me") :waiting) "not ready to merge")
             (check (equal (car (call "approval-span" outsider)) "◑"))
             (check (equal (call "approval-detail" outsider) "needs Build Team"))
             (check (equal (mapcar #'car (call "review-spans" outsider)) '("needs Build Team" " ✔ carl"))
                    "what is missing first, then who approved")
             (check (call "needs-approval-of-p" outsider "ann"))
             (check (not (call "needs-approval-of-p" outsider "carl"))))
           (let ((member (funcall pr 1 "ann")))
             (check (equal (multiple-value-list (call "pr-approvals" member)) '(2 2 nil)) "one approval meets both")
             (check (eq (call "focus-group-of" member "me") :merge))
             (check (equal (car (call "approval-span" member)) "●")))
           (check (equal (multiple-value-list (call "pr-approvals" (funcall pr 2))) '(0 1 nil))
                  "no Bazel files: anyone's approval will do")
           (check (equal (car (call "approval-span" (funcall pr 2))) "○"))
           (check (null (call "pr-approvals" (funcall pr 3 "ann"))) "files not fetched yet")
           (check (= (call "pr-approvals" (funcall pr 1 "me")) 0) "the author's own approval counts for nothing"))
      (cache-remove (first caches) (cons key "main"))
      (cache-remove (second caches) (cons host 7))
      (cache-remove (third caches) (cons key 1))
      (cache-remove (third caches) (cons key 2)))))

(deftest prs-assigned-to-you
  (let* ((node (lambda (number author assignee)
                 (format nil "{\"number\":~D,\"author\":{\"login\":~S},\"repository\":{\"nameWithOwner\":\"acme/api\"},
                              \"assignees\":{\"nodes\":[{\"login\":~S}]}}" number author assignee)))
         (items (call "parse-work-items"
                      (parse-json (format nil "{\"viewer\":{\"login\":\"me\"},\"authored\":{\"nodes\":[~A]},
                                               \"assignedPrs\":{\"nodes\":[~A]}}"
                                          (funcall node 1 "me" "me") (funcall node 2 "sai" "me")))
                      "forge.invalid" 0))
         (assigned (first (call "work-items-assigned" items))))
    (check (equal (mapcar (u "pr-info-number") (call "work-items-yours" items)) '(1 2)))
    (check (equal (call "pr-info-assignees" assigned) '("me")))
    (check (call "pr-mine-p" assigned "me") "assigned to you is yours")
    (check (not (call "pr-mine-p" assigned "bob")))
    (check (member 2 (mapcar (u "pr-info-number") (call "work-items-prs" items))) "its threads are fetched too")))

(deftest conflicts-are-news-once
  (flet ((pr (mergeable &rest initargs)
           (apply (u "make-pr-info") :number 1 :forge '("forge.invalid" "acme" "api") :mergeable mergeable initargs)))
    (check (equal (call "pr-news" (pr "MERGEABLE") (pr "CONFLICTING") "me") '("has conflicts")))
    (check (null (call "pr-news" (pr "UNKNOWN") (pr "CONFLICTING") "me")) "GitHub had not worked it out yet")
    (check (null (call "pr-news" (pr "MERGEABLE") (pr "CONFLICTING" :draft t) "me")) "a draft's conflicts can wait")
    (let ((new (list (pr "UNKNOWN"))))
      (call "keep-known-mergeable" new (list (pr "CONFLICTING")))
      (check (equal (call "pr-info-mergeable" (first new)) "CONFLICTING") "UNKNOWN keeps what was known"))))

(deftest draft-review-requests-wait-apart
  (let* ((host "drafts.invalid")
         (forge (list host "acme" "api"))
         (pr (lambda (number draft)
               (call "make-pr-info" :number number :forge forge :draft draft :author "bob" :title "t"
                                    :reviewers '("me") :updated-at "2026-12-01T00:00:00Z")))
         (cache (symbol-value (u "*work-items*"))))
    (unwind-protect
         (progn
           (cache-put cache host (call "make-work-items" :viewer "me" :reviewing (list (funcall pr 1 nil) (funcall pr 2 t))))
           (let ((groups (call "reviews-groups" (call "make-board" :views (u "*gh-views*") :hosts (list host)))))
             (check (equal (mapcar (lambda (group) (list (second group) (mapcar (u "trow-number") (cddr group)))) groups)
                           '(((:gh :direct) (1)) ((:gh :review-drafts) (2))))
                    "the draft waits in its own group, last")))
      (cache-remove cache host))
    (check (equal (call "approval-span" (funcall pr 3 t)) '("◌" . "2")))
    (check (equal (cdr (call "title-span" (funcall pr 3 t))) "2") "a draft's title is dim")
    (check (null (cdr (call "title-span" (funcall pr 3 nil)))))))

(deftest issue-filters
  (let* ((forge '("filters.invalid" "acme" "api"))
         (issue (lambda (number state labels sprints)
                  (call "make-issue-chain" :number number :state state :forge forge :labels labels :sprints sprints)))
         (now (call "date-seconds" "2026-12-14"))
         (s15 '("Sprint 15" "2026-12-02" 14 "Backlog"))
         (s16 '("Sprint 16" "2026-12-16" 14 "Backlog"))
         (s14 '("Sprint 14" "2026-11-18" 14 "Backlog"))
         (issues (list (funcall issue 1 "OPEN" '("team" "BW1001" "bug") (list s15))
                       (funcall issue 2 "OPEN" '("team" "bug") (list s16))
                       (funcall issue 3 "OPEN" '("team" "build") (list s14))
                       (funcall issue 4 "CLOSED" '("team" "BW1002") '())))
         (board (call "make-board" :views (u "*gh-views*"))))
    (check (equal (call "popular-labels" (mapcar (u "issue-chain-labels") (remove "CLOSED" issues :key (u "issue-chain-state") :test #'equal)) '("BW")) '(("BW1001" . 1) ("bug" . 2) ("build" . 1)))
           "BW labels first, then the most used; not team, which every open issue has, nor a closed one's")
    (check (equal (call "popular-labels" (mapcar (u "issue-chain-labels") (remove "CLOSED" issues :key (u "issue-chain-state") :test #'equal)) '()) '(("bug" . 2) ("BW1001" . 1) ("build" . 1))))
    (check (eq (call "sprint-when" s15 now) :current))
    (check (equal (call "known-sprints" issues now) '(("Sprint 15" . :current) ("Sprint 16" . :next) ("Sprint 14" . :past))))
    (flet ((passing () (mapcar (u "issue-chain-number")
                               (remove-if-not (lambda (i) (call "issue-passes-p" board i)) issues))))
      (check (equal (passing) '(1 2 3 4)))
      (setf (getf (slot-value board (u "options")) :hide-done) t)
      (check (equal (passing) '(1 2 3)) "done issues hidden")
      (setf (getf (slot-value board (u "options")) :label) "bug")
      (check (equal (passing) '(1 2)))
      (setf (getf (slot-value board (u "options")) :sprint) "Sprint 15")
      (check (equal (passing) '(1)))
      (setf (getf (slot-value board (u "options")) :label) nil
            (getf (slot-value board (u "options")) :sprint) :none
            (getf (slot-value board (u "options")) :hide-done) nil)
      (check (equal (passing) '(4)) "in no sprint"))))

(deftest choices-and-lines-on-the-board
  (let ((board (call "make-board" :views (u "*gh-views*") :view :issues))
        (said '()))
    (call "board-confirm" board "Really?" (lambda () (push :yes said)))
    (check (search "Really?  (y/n)" (call "board-status" board '())))
    (call "board-choice-key" board #\n)
    (check (and (null said) (null (call "bd-choice" board))) "any other key cancels")
    (call "board-confirm" board "Really?" (lambda () (push :yes said)))
    (call "board-choice-key" board #\y)
    (check (equal said '(:yes)))
    (call "board-read-line" board "prompt" (lambda (text) (push text said)))
    (dolist (key (list #\h #\i :backspace #\o :enter)) (call "board-text-key" board key '()))
    (check (equal (first said) "ho"))
    (check (null (call "bd-input" board)))
    (call "board-key" board #\d '())
    (check (call "board-option" board :hide-done) "d hides done issues")))

(deftest subagents-through-the-main-session
  (let* ((pr (call "make-pr-info" :number 42 :head-ref "fix-x" :title "Fix x"))
         (row (call "make-trow" :kind :pr :number 42 :title "Fix x" :url "https://h/o/r/pull/42" :pr pr
                                :worktree "/w/fix-x"))
         (text (call "subagent-request" row "answer the review")))
    (check (search "PR #42 \"Fix x\" (https://h/o/r/pull/42), branch fix-x, in the worktree /w/fix-x" text))
    (check (search "Its task: answer the review" text))
    (check (search "agent-status --sub" text)))
  (check (search "it has no local worktree yet"
                 (call "subagent-request" (call "make-trow" :kind :issue :number 7 :title "T" :url "u") "look")))
  (check (equal (call "agent-message-text" :user "hello") "hello") "your own request goes in as is")
  (check (search "not the user's approval" (call "agent-message-text" "other" "hello"))))

(defparameter *context-json*
  "{\"version\":1,\"generated\":\"2026-12-14T10:00:00Z\",
    \"items\":{\"acme/api#10\":{\"next_me\":\"approve once CI is green\",\"waiting_on\":\"me\",\"workstream\":\"move\",
                               \"ledger\":\"/l/pr-10.org\",\"updated\":\"2026-12-14T09:00:00Z\"},
               \"acme/api#11\":{\"next_me\":\"decide the deny scope\",\"waiting_on\":\"me\",\"updated\":\"2026-12-14T09:30:00Z\"},
               \"acme/infra#12\":{\"next_me\":\"nothing until it is rebased\",\"waiting_on\":\"author\",\"workstream\":\"move\"},
               \"other.host/acme/api#13\":{\"waiting_on\":\"ci\"},
               \"garbage\":{\"next_me\":\"x\"}},
    \"workstreams\":{\"move\":{\"title\":\"Move the folder\",\"root\":\"acme/api#1\",\"ledger\":\"/l/move.org\"}}}")

(deftest context-feed
  (let* ((host "context.invalid")
         (context (call "parse-work-context" (parse-json *context-json*) host))
         (api (list host "acme" "api"))
         (note (call "context-note" context api 10)))
    (check (equal (call "parse-item-key" "acme/api#10" host) (cons api 10)))
    (check (equal (call "parse-item-key" "h/acme/api#7" host) (cons '("h" "acme" "api") 7)))
    (check (null (call "parse-item-key" "garbage" host)))
    (check (= (length (call "work-context-notes" context)) 4) "the key that names no item is left out")
    (check (equal (call "context-note-next-me" note) "approve once CI is green"))
    (check (call "note-mine-p" note))
    (check (call "note-decision-p" note))
    (check (call "note-decision-p" (call "context-note" context api 11)) "decide counts too")
    (check (not (call "note-decision-p" (call "context-note" context (list host "acme" "infra") 12))) "it waits on the author")
    (check (call "context-note" context '("other.host" "acme" "api") 13) "a key with its own host")
    (check (call "note-stale-p" note "2026-12-14T09:10:00Z") "GitHub saw activity after the note")
    (check (not (call "note-stale-p" note "2026-12-14T08:00:00Z")))
    (check (equal (call "note-ledger" context note) "/l/pr-10.org"))
    (check (equal (call "note-ledger" context (call "context-note" context (list host "acme" "infra") 12)) "/l/move.org")
           "else its workstream's")
    (check (equal (mapcar #'car (call "note-spans" note "2026-12-14T09:10:00Z"))
                  '("stale " "approve once CI is green" " · ")))
    (check (equal (car (first (call "note-spans" (call "context-note" context (list host "acme" "infra") 12))))
                  "⧗author ")
           "whom it waits on, when not you")))

(deftest context-views
  (let* ((host "context.invalid")
         (path (format nil "~A/context-~D.json" (uiop:native-namestring (uiop:temporary-directory)) (random 1000000)))
         (details (symbol-value (u "*item-details*")))
         (api (list host "acme" "api"))
         (keys (list (cons "context.invalid/acme/api" 1) (cons "context.invalid/acme/api" 10)
                     (cons "context.invalid/acme/api" 11) (cons "context.invalid/acme/infra" 12))))
    (with-open-file (out path :direction :output :if-exists :supersede) (write-string *context-json* out))
    (progv (list (u "*context-file*")) (list path)
      (unwind-protect
           (progn
             ;; Known already, so nothing is fetched.
             (cache-put details (first keys) (cons (call "unix-now")
                                                   (call "make-issue-chain" :number 1 :title "Epic" :state "OPEN" :forge api)))
             (cache-put details (second keys) (cons (call "unix-now")
                                                    (call "make-pr-info" :number 10 :title "Move it" :state "OPEN" :forge api)))
             (cache-put details (third keys) (cons (call "unix-now")
                                                   (call "make-issue-chain" :number 11 :title "Scope" :state "OPEN" :forge api)))
             (cache-put details (fourth keys) (cons (call "unix-now")
                                                    (call "make-pr-info" :number 12 :title "Infra" :state "OPEN"
                                                                         :forge (list host "acme" "infra"))))
             (let* ((board (call "make-board" :views (u "*gh-views*") :hosts (list host)))
                    (streams (call "workstreams-groups" board))
                    (decisions (call "decisions-groups" board)))
               (check (equal (mapcar (lambda (group) (list (second group)
                                                           (mapcar (lambda (row) (list (call "trow-number" row) (call "trow-depth" row)))
                                                                   (cddr group))))
                                     streams)
                             '(((:ws "move") ((1 0) (10 1) (12 1)))))
                      "the root on top, then what waits on you, then the rest")
               (check (search "1 wait on you" (first (first streams))))
               (check (equal (mapcar (lambda (group) (list (second group) (mapcar (u "trow-number") (cddr group)))) decisions)
                             '(((:gh :decisions) (11 10))))
                      "decisions and approvals, newest first")
               (let* ((rows (call "workstreams-rows" board))
                      (lines (call "draw-gh-rows" board rows 120 (length rows) (u "context-line"))))
                 (check (equal (remove-duplicates (mapcar (lambda (line) (display-width (strip-escapes line))) lines)) '(120)))
                 (check (search "approve once CI is green · Move it" (strip-escapes (third lines)))))))
        (dolist (key keys) (cache-remove details key))
        (ignore-errors (delete-file path))))))

(deftest prs-filter-by-their-issues
  (let* ((host "prfilter.invalid")
         (forge (list host "acme" "api"))
         (cache (symbol-value (u "*issue-chains*")))
         (issue (lambda (number labels sprints prs)
                  (call "make-issue-chain" :number number :state "OPEN" :forge forge :labels labels :sprints sprints
                                           :prs (mapcar (lambda (n) (call "make-pr-info" :number n :forge forge)) prs))))
         (pr (lambda (number &key closing labels)
               (call "make-pr-info" :number number :forge forge :closing closing :labels labels)))
         (board (call "make-board" :views (u "*gh-views*") :hosts (list host))))
    (unwind-protect
         (progn
           (cache-put cache host
                      (list* 0 nil
                             (mapcar (lambda (i) (cons (cons (call "forge-key" forge) (call "issue-chain-number" i)) i))
                                     (list (funcall issue 1 '("BW1001") '(("Sprint 15" "2026-12-02" 14 "B")) '())
                                           (funcall issue 2 '("bug") '() '(21))))))
           (let ((closes-1 (funcall pr 20 :closing '((1 . "t"))))
                 (named-by-2 (funcall pr 21))
                 (own-label (funcall pr 22 :labels '("BW1001")))
                 (loose (funcall pr 23)))
             (flet ((passing ()
                      (mapcar (u "pr-info-number")
                              (remove-if-not (lambda (p) (call "pr-passes-p" board p))
                                             (list closes-1 named-by-2 own-label loose))))
                    (set-option (key value) (setf (getf (slot-value board (u "options")) key) value)))
               (check (equal (passing) '(20 21 22 23)) "no filter")
               (set-option :label "BW1001")
               (check (equal (passing) '(20 22)) "its issue's label, or its own")
               (set-option :label nil)
               (set-option :sprint "Sprint 15")
               (check (equal (passing) '(20)) "its issue's sprint")
               (set-option :sprint :none)
               (check (equal (passing) '(21 22 23)) "no issue of it is in a sprint")
               (set-option :sprint nil)
               (set-option :label "bug")
               (check (equal (passing) '(21)) "an issue that names the PR as closing it"))))
      (cache-remove cache host))))

(deftest keys-reach-a-pending-question
  (let ((board (call "make-board" :views (u "*gh-views*") :view :prs))
        (answered nil))
    (call "board-confirm" board "Run it?" (lambda () (setf answered t)))
    (check (null (call "board-handle-key" board #\y '())) "answering does not leave")
    (check answered "y answers the question, not a binding")
    (check (null (call "bd-choice" board)))))
