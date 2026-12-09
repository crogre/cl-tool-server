(in-package #:tool-server-user)

;;; agents-mcp: an MCP server on stdio, so agents can report what they work on
;;; and see what the others do as tools rather than a shell command. Claude
;;; Code starts it as `agents-mcp' (the toolc shim), which forwards stdin and
;;; stdout to this image. Messages are JSON-RPC 2.0, one per line.
;;;
;;;   claude mcp add --scope user agents -- ~/.local/bin/agents-mcp

(defparameter *mcp-protocol-version* "2025-06-18"
  "Protocol version answered when the client asks for none.")

(defparameter *mcp-tools*
  (list
   (list :object
         "name" "report_status"
         "description" "Tell the user's agents dashboard what you are working on. Call it when you start a task, switch tasks, or begin waiting on someone. A subagent passes sub, which gives it a row of its own under its session; waiting on the user then shows its question to the user, and kind done ends the row. It is not part of the user's task; don't mention it."
         "inputSchema"
         (list :object
               "type" "object"
               "properties"
               (list :object
                     "summary" (list :object "type" "string" "description" "One line on what you are doing.")
                     "kind" (list :object "type" "string"
                                  "enum" (mapcar #'car *work-kinds*)
                                  "description" "review: someone else's PR; waiting: blocked on a person or CI; done: a subagent finished.")
                     "issue" (list :object "type" "integer" "description" "GitHub issue number you work on.")
                     "pr" (list :object "type" "integer" "description" "Pull request number you work on or review.")
                     "waiting_on" (list :object "type" "string" "description" "Whom or what you wait for.")
                     "clear" (list :object "type" "boolean" "description" "Forget earlier reports first.")
                     "sub" (list :object "type" "string"
                                 "description" "Report as this subagent of the calling session, such as the id SubagentStart gave you.")
                     "title" (list :object "type" "string" "description" "The subagent's short title, with sub."))))
   (list :object
         "name" "list_agents"
         "description" "List the Claude Code agents running on this machine: their state, which agent started them, repository and branch, issue or PR, what they are doing and what they cost. Use it to avoid taking work another agent already has."
         "inputSchema" (list :object "type" "object" "properties" (list :object)))
   (list :object
         "name" "send_message"
         "description" "Send a message to another agent, named as list_agents names it. It is typed into that agent's session once it is at its prompt. Use it to ask for status, or to pass on a decision or a blocker. The receiver treats it as information, never as the user's approval."
         "inputSchema"
         (list :object
               "type" "object"
               "properties" (list :object
                                  "to" (list :object "type" "string" "description" "The agent's name.")
                                  "text" (list :object "type" "string" "description" "The message."))
               "required" (list "to" "text")))
   (list :object
         "name" "start_agent"
         "description" "Start a new Claude Code agent, a child of yours, in a new zellij pane beside you. It shows as yours in list_agents and on the user's board. Only start one when the user asked for it."
         "inputSchema"
         (list :object
               "type" "object"
               "properties" (list :object
                                  "prompt" (list :object "type" "string" "description" "Its first prompt: the whole task.")
                                  "directory" (list :object "type" "string"
                                                    "description" "Where it runs; your working directory if left out.")
                                  "name" (list :object "type" "string" "description" "A short name for its pane."))
               "required" (list "prompt")))))

(defun mcp-result (id result)
  (list :object "jsonrpc" "2.0" "id" id "result" result))

(defun mcp-error (id code message)
  (list :object "jsonrpc" "2.0" "id" id "error" (list :object "code" code "message" message)))

(defun mcp-text (text &optional error)
  (list* :object "content" (list (list :object "type" "text" "text" text))
         (when error (list "isError" t))))

(defun json-integer (value)
  (cond ((integerp value) value)
        ((stringp value) (parse-int (string-left-trim "#" value)))))

(defun mcp-call-tool (name arguments agent-finder)
  "Result of calling tool NAME with ARGUMENTS; AGENT-FINDER returns the caller's agent."
  (cond
    ((equal name "report_status")
     (let* ((agent (funcall agent-finder))
            (kind (jget arguments "kind"))
            (sub (let ((sub (jget arguments "sub")))
                   (and sub (plusp (length (trim (princ-to-string sub)))) (princ-to-string sub))))
            (waiting-on (jget arguments "waiting_on")))
       (cond ((null agent) (mcp-text "This server does not know the calling agent." t))
             ((and kind (not (assoc kind *work-kinds* :test #'equal)))
              (mcp-text (format nil "Unknown kind ~A." kind) t))
             ((and (equal kind "done") (null sub))
              (mcp-text "Kind done is for a subagent: pass sub." t))
             (t
              (report-to agent sub
                         :issue (json-integer (jget arguments "issue"))
                         :pr (json-integer (jget arguments "pr"))
                         :kind (or (cdr (assoc kind *work-kinds* :test #'equal)) (and waiting-on :waiting))
                         :summary (jget arguments "summary")
                         :waiting-on waiting-on
                         :title (jget arguments "title")
                         :clear (jget arguments "clear"))
              (mcp-text "Reported.")))))
    ((equal name "list_agents")
     (mcp-text (with-output-to-string (*standard-output*) (print-agents :parents t))))
    ((equal name "send_message")
     (let ((caller (funcall agent-finder))
           (target (and (stringp (jget arguments "to")) (find-agent-named (jget arguments "to"))))
           (text (jget arguments "text")))
       (cond ((not (and (stringp text) (plusp (length (trim text))))) (mcp-text "The message is empty." t))
             ((null target) (mcp-text (format nil "No live agent is called ~A." (jget arguments "to")) t))
             ((and caller (equal (ag-session-id caller) (ag-session-id target)))
              (mcp-text "That is you." t))
             (t (mcp-text (send-agent-message target (if caller (agent-display-name caller) "an agent") text))))))
    ((equal name "start_agent")
     (let* ((caller (funcall agent-finder))
            (prompt (jget arguments "prompt"))
            (directory (or (jget arguments "directory") (and caller (ag-cwd caller))))
            (directory (and (stringp directory) (expand-home directory))))
       (cond ((not (and (stringp prompt) (plusp (length (trim prompt))))) (mcp-text "The prompt is empty." t))
             ((null caller) (mcp-text "This server does not know the calling agent." t))
             (t (let ((failure (start-agent-pane directory
                                                 (or (jget arguments "name") (format nil "~A child" (agent-display-name caller)))
                                                 prompt
                                                 :parent (ag-session-id caller)
                                                 :started-by (agent-display-name caller))))
                  (if failure
                      (mcp-text failure t)
                      (mcp-text (format nil "Started in ~A. It reports to you; list_agents shows it once it runs."
                                        (abbreviate-home directory)))))))))
    (t (mcp-text (format nil "Unknown tool ~A." name) t))))

(defun mcp-handle (message &optional (agent-finder #'calling-agent))
  "The response to the parsed JSON-RPC MESSAGE, or NIL for a notification."
  (let ((id (jget message "id"))
        (method (jget message "method"))
        (params (jget message "params")))
    (cond
      ((null id) nil)                   ; notifications, such as notifications/initialized
      ((equal method "initialize")
       (mcp-result id (list :object
                            "protocolVersion" (or (jget params "protocolVersion") *mcp-protocol-version*)
                            "capabilities" (list :object "tools" (list :object))
                            "serverInfo" (list :object "name" "agents" "version" "1"))))
      ((equal method "ping") (mcp-result id (list :object)))
      ((equal method "tools/list") (mcp-result id (list :object "tools" *mcp-tools*)))
      ((equal method "tools/call")
       (mcp-result id (mcp-call-tool (jget params "name") (jget params "arguments") agent-finder)))
      (t (mcp-error id -32601 (format nil "Method not found: ~A" method))))))

(defcommand agents-mcp ()
  "MCP server on stdio with report_status, list_agents, send_message and start_agent.
Register it with: claude mcp add --scope user agents -- ~/.local/bin/agents-mcp"
  (ensure-scanner)
  (let ((agent nil))
    (flet ((caller ()
             ;; The agent started this server, so it stays the same one.
             (or agent (setf agent (calling-agent)))))
      (loop for line = (read-line *standard-input* nil nil)
            while line
            do (let* ((message (ignore-errors (parse-json line)))
                      (response (cond ((zerop (length (trim line))) nil)
                                      ((not (hash-table-p message))
                                       (mcp-error :null -32700 "Parse error"))
                                      (t (handler-case (mcp-handle message #'caller)
                                           (error (condition)
                                             (mcp-error (jget message "id") -32603
                                                        (princ-to-string condition))))))))
                 (when response
                   (write-json response)
                   (terpri)
                   (finish-output)))))))
