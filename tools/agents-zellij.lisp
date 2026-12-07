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

(defun start-agent-pane (directory name prompt)
  "Open a pane named NAME in the board's session running claude in DIRECTORY
with PROMPT. Returns NIL or an error message."
  (if (not (board-zellij-session))
      "The board is not running inside zellij"
      (multiple-value-bind (out ok err)
          (zellij (list "new-pane" "--cwd" directory "--name" name "--" "claude" prompt))
        (declare (ignore out))
        (unless ok (format nil "zellij: ~A" (trim err))))))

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
