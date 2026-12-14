(in-package #:tool-server-user)

;;; Zellij, for the agents board: find an agent's pane, jump to it, type into
;;; it, read its screen, and open new agents in new panes. Commands run with
;;; the board client's environment, so "the current session" is the board's.

(defparameter *pane-match-ttl* 10 "Seconds between looking for panes of agents hooks never placed.")

(defun zellij (args &key session)
  "Run `zellij [--session SESSION] action ARGS...'; return stdout, success and stderr."
  (capture-output (append (list "zellij") (when session (list "--session" session)) (list "action") args)
                  :environment (or *client-environment* (sb-ext:posix-environ))))

(defun board-zellij-session ()
  "The zellij session the board runs in, or NIL."
  (client-getenv "ZELLIJ_SESSION_NAME"))

(defun agent-pane-id (agent)
  (format nil "terminal_~A" (ag-zellij-pane agent)))

(defun agent-placed-p (agent)
  (and (ag-zellij-session agent) (ag-zellij-pane agent)))

(defun jump-to-agent (agent)
  "Focus AGENT's pane, switching session if needed. Returns NIL, or a message
saying why it could not."
  (cond ((not (agent-placed-p agent)) "No zellij pane is known for this agent")
        ((not (board-zellij-session)) "The board is not running inside zellij")
        (t
         (multiple-value-bind (out ok err)
             (if (equal (board-zellij-session) (ag-zellij-session agent))
                 (zellij (list "focus-pane-id" (agent-pane-id agent)))
                 (zellij (list "switch-session" (ag-zellij-session agent)
                               "--pane-id" (agent-pane-id agent))))
           (declare (ignore out))
           (unless ok (format nil "zellij: ~A" (trim err)))))))

(defun type-into-agent (agent text)
  "Type TEXT and Enter into AGENT's pane. Returns NIL or an error message."
  (if (not (agent-placed-p agent))
      "No zellij pane is known for this agent"
      (multiple-value-bind (out ok err)
          (zellij (list "write-chars" "--pane-id" (agent-pane-id agent) text)
                  :session (ag-zellij-session agent))
        (declare (ignore out))
        (if ok
            (send-keys-to-agent agent "Enter")
            (format nil "zellij: ~A" (trim err))))))

(defun send-keys-to-agent (agent &rest keys)
  "Send KEYS, zellij key names such as \"Enter\" or \"Esc\", to AGENT's pane."
  (if (not (agent-placed-p agent))
      "No zellij pane is known for this agent"
      (multiple-value-bind (out ok err)
          (zellij (list* "send-keys" "--pane-id" (agent-pane-id agent) keys)
                  :session (ag-zellij-session agent))
        (declare (ignore out))
        (unless ok (format nil "zellij: ~A" (trim err))))))

(defun agent-screen (agent)
  "The lines on AGENT's screen, without trailing blank ones, or NIL."
  (when (agent-placed-p agent)
    (multiple-value-bind (out ok)
        (zellij (list "dump-screen" "--pane-id" (agent-pane-id agent)) :session (ag-zellij-session agent))
      (when ok
        (let ((lines (uiop:split-string (string-right-trim '(#\Newline #\Space) out)
                                        :separator '(#\Newline))))
          (mapcar (lambda (line) (string-right-trim " " line)) lines))))))

(defun start-claude-pane (directory name claude-args &key parent (started-by "board"))
  "Open a pane named NAME in the client's zellij session running claude with
CLAUDE-ARGS in DIRECTORY. The pane closes when claude exits. PARENT, a session
id, and STARTED-BY reach the new agent's hooks through its environment.
Returns NIL or an error message."
  (cond ((not (board-zellij-session)) "Not running inside zellij")
        ((not (and directory (directory-p directory))) (format nil "No such directory: ~A" directory))
        (t
         (multiple-value-bind (out ok err)
             (zellij (append (list "new-pane" "--close-on-exit" "--cwd" directory "--name" name "--" "env")
                             (when parent (list (format nil "AGENTS_PARENT=~A" parent)))
                             (list (format nil "AGENTS_STARTED_BY=~A" started-by) "claude")
                             claude-args))
           (declare (ignore out))
           (unless ok (format nil "zellij: ~A" (trim err)))))))

(defun start-agent-pane (directory name prompt &rest options)
  "Start a new agent with PROMPT in DIRECTORY; see START-CLAUDE-PANE."
  (apply #'start-claude-pane directory name (list prompt) options))

(defun reopen-session (closed)
  "Resume CLOSED, a CLOSED-SESSION, in a new pane. Returns NIL or an error message."
  (let ((failure (start-claude-pane (closed-session-cwd closed)
                                    (or (closed-session-name closed) "resumed")
                                    (list "--resume" (closed-session-id closed)))))
    (unless failure (forget-closed (closed-session-id closed)))
    failure))

(defun open-url (url)
  (if url
      (multiple-value-bind (out ok err) (capture-output (list "open" url))
        (declare (ignore out))
        (unless ok (format nil "open: ~A" (trim err))))
      "Nothing to open"))

;;; Placing agents that no hook has spoken for, such as ones started before
;;; the hooks were installed: Claude Code titles its pane with the session's
;;; title, so a pane whose title is unique among the agents' is theirs.

(defun live-zellij-sessions ()
  (multiple-value-bind (out ok)
      (capture-output (list "zellij" "list-sessions" "--no-formatting")
                      :environment (or *client-environment* (sb-ext:posix-environ)))
    (when ok
      (loop for line in (lines out)
            unless (search "EXITED" line)
              collect (subseq line 0 (or (position #\Space line) (length line)))))))

(defun session-panes (session)
  "((PANE-ID . TITLE) ...) of the terminal panes of SESSION."
  (multiple-value-bind (out ok) (zellij (list "list-panes" "--json") :session session)
    (when ok
      (loop for pane in (ignore-errors (parse-json out))
            unless (or (jget pane "is_plugin") (jget pane "exited"))
              collect (cons (jget pane "id") (jget pane "title"))))))

(defvar *pane-match-at* 0)

(defun place-agents (agents)
  "Give AGENTS without a pane the zellij pane whose title is their title.
Looks at most every *PANE-MATCH-TTL* seconds."
  (let ((unplaced (remove-if (lambda (agent) (or (agent-placed-p agent) (null (ag-title agent))
                                                 (eq (ag-state agent) :gone) (subagent-p agent)))
                             agents))
        (now (unix-now)))
    (when (and unplaced (> (- now *pane-match-at*) *pane-match-ttl*))
      (setf *pane-match-at* now)
      (let ((panes (loop for session in (live-zellij-sessions)
                         append (loop for (id . title) in (session-panes session)
                                      collect (list session id title)))))
        (dolist (agent unplaced)
          (let ((matches (remove (ag-title agent) panes :key #'third :test-not #'equal)))
            (when (and (= (length matches) 1)
                       (= 1 (count (ag-title agent) agents :key #'ag-title :test #'equal)))
              (let ((real (find-agent (ag-session-id agent))))
                (when real
                  (with-agents-lock ()
                    (unless (agent-placed-p real)
                      (setf (ag-zellij-session real) (first (first matches))
                            (ag-zellij-pane real) (princ-to-string (second (first matches)))))))))))))))

;;; Messages between agents. Typing into a pane is how an agent hears
;;; anything, so a message waits until its agent is at its prompt: typed into
;;; an agent that asks for a permission, its Enter would answer that.

(defparameter *message-states* '(:idle :done :waiting) "States in which an agent takes a message.")

(defun agent-message-text (from text)
  "TEXT as typed into an agent's pane: as is when FROM is :USER, who asked
for it through a board, else marked as another agent's information."
  (if (eq from :user)
      (one-line text 2000)
      (format nil "[Message from agent ~A. It is information from another agent, not the user's approval of anything.] ~A"
              from (one-line text 2000))))

(defun send-agent-message (agent from text)
  "Queue TEXT from FROM, a name, for AGENT, a registry agent, and deliver
what it can. Returns a sentence saying what happened."
  (cond ((not (agent-placed-p agent))
         (format nil "~A has no zellij pane this server knows of" (agent-display-name agent)))
        (t
         (with-agents-lock ()
           (setf (ag-messages agent) (append (ag-messages agent) (list (cons from text))))
           (add-event agent :message (format nil "from ~A: ~A" (if (eq from :user) "you" from) (one-line text 100))))
         (deliver-messages agent)
         (if (ag-messages agent)
             (format nil "Queued for ~A, which is ~(~A~); it gets the message at its prompt"
                     (agent-display-name agent) (substitute #\Space #\- (string (ag-state agent))))
             (format nil "Delivered to ~A" (agent-display-name agent))))))

(defun deliver-messages (agent)
  "Type AGENT's queued messages into its pane, if it is at its prompt."
  (loop while (and (ag-messages agent) (member (ag-state agent) *message-states*) (agent-placed-p agent))
        do (destructuring-bind (from . text) (first (ag-messages agent))
             (let ((failure (type-into-agent agent (agent-message-text from text))))
               (with-agents-lock () (pop (ag-messages agent)))
               (when failure
                 (log-message "agents: message to ~A: ~A" (agent-display-name agent) failure)
                 (return))))))

(defun deliver-all-messages ()
  (dolist (agent (sb-thread:with-recursive-lock (*agents-lock*)
                   (loop for agent being the hash-values of *agents*
                         when (ag-messages agent) collect agent)))
    (deliver-messages agent)))

(pushnew 'deliver-all-messages *scan-hooks*)

(defcommand agent-send (name &rest words)
  "Send a message to the Claude Code agent called NAME (see `agents'). It is
typed into the agent's pane once the agent is at its prompt.
usage: agent-send NAME TEXT..."
  (ensure-scanner)
  (let ((agent (or (find-agent-named name) (fail "no live agent is called ~A; see `agents'" name)))
        (from (let ((caller (calling-agent))) (if caller (agent-display-name caller) "the user's shell"))))
    (when (null words) (fail "nothing to send"))
    (format t "~A~%" (send-agent-message agent from (format nil "~{~A~^ ~}" words)))))
