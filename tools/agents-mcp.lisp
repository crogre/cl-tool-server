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
         "description" "List the Claude Code agents running on this machine: their state, repository and branch, issue or PR, and what they are doing. Use it to avoid taking work another agent already has."
         "inputSchema" (list :object "type" "object" "properties" (list :object)))))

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
     (mcp-text (with-output-to-string (*standard-output*) (print-agents))))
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
  "MCP server on stdio with report_status and list_agents for Claude Code agents.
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
