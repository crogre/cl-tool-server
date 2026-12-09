(in-package #:tool-server-user)

;;; agents: what every Claude Code session on this machine is doing.
;;;
;;; One registry, keyed by session id, fed from three places (a subagent's
;;; row is keyed by its session's id and its label, see SUBAGENT-KEY):
;;;  - a scanner thread that reads Claude Code's own files every few seconds:
;;;    ~/.claude/sessions/<pid>.json (live sessions, busy or idle) and the
;;;    tail of each session's transcript (title, prompts, tool calls, branch);
;;;  - hooks, which run `agent-hook' with the event's JSON on stdin and give
;;;    exact states, including that an agent waits on a permission prompt;
;;;  - the agents themselves, through `agent-status' (or the MCP server),
;;;    saying what kind of work they do, on which issue or PR.
;;; Readers take snapshots and watch *AGENTS-GENERATION* to redraw only on change.

(defparameter *claude-dir* (merge-pathnames ".claude/" (user-homedir-pathname)))
(defparameter *scan-interval* 2 "Seconds between scans of Claude Code's files.")
(defparameter *gone-linger* 600 "Seconds a finished session stays listed.")
(defparameter *subagent-stale* 3600 "Seconds of silence after which a subagent's row ends.")
(defparameter *event-limit* 50 "Events kept per agent.")
(defparameter *transcript-tail* 262144 "Bytes of an unseen transcript read from its end.")
(defparameter *transcript-head* 65536 "Bytes read from a transcript's start for its first prompt.")

(defparameter *states* '(:needs-you :working :done :waiting :idle :gone)
  "Agent states, most urgent first.")

(defrecord (agent (:conc-name ag-))
  session-id name pid started kind
  zellij-session zellij-pane
  cwd repo forge branch
  ;; What the agent reported, or what was worked out: see RESOLVE-WORK.
  issue issue-source pr pr-source work-kind summary waiting-on reported-at
  (session-prs '())       ; (OWNER/NAME . NUMBER) Claude Code linked the session to, newest first
  (state :idle) (state-since 0)
  pending                 ; what it waits on you for: a permission or a question
  last-message            ; its last words at the end of a turn
  title first-prompt last-prompt
  (events '())            ; newest first: (TIME KIND TEXT)
  dismissed               ; STATE-SINCE of the state the user dismissed
  hook-at                 ; when a hook last spoke for it
  registry-status registry-at
  transcript transcript-offset
  active-at               ; when it last did anything: a hook event or a transcript entry
  usage                   ; a USAGE-TOTAL: tokens, cost and context, from agents-usage.lisp
  parent                  ; session id of the agent that started it, from $AGENTS_PARENT
  started-by              ; "board" or an agent's name, from $AGENTS_STARTED_BY
  (messages '())          ; (FROM . TEXT) queued for it until it can take them, oldest first
  notified                ; STATE-SINCE of the state a desktop notification was sent for
  stall-notified          ; ACTIVE-AT of the quiet spell a notification was sent for
  budget-note             ; a budget alert to tell the agent on its next prompt
  ;; A subagent's row: the session id of the session that runs it, its type,
  ;; and Claude Code's meta file for it, which holds its description.
  in-session agent-type meta-path)

(defvar *agents* (make-hash-table :test 'equal :synchronized t) "Session id -> AGENT.")
(defvar *agents-lock* (sb-thread:make-mutex :name "agents"))
(defvar *agents-generation* (make-counter) "Bumped on every change to the registry.")

(defun agents-generation ()
  (counter-value *agents-generation*))

(defun bump-generation ()
  (sb-ext:atomic-incf (counter-value *agents-generation*)))

(defmacro with-agents-lock (() &body body)
  `(sb-thread:with-recursive-lock (*agents-lock*)
     (multiple-value-prog1 (progn ,@body)
       (bump-generation))))

(defun agent-snapshots ()
  "Copies of every agent, safe to read while the registry changes."
  (sb-thread:with-recursive-lock (*agents-lock*)
    (loop for agent being the hash-values of *agents* collect (copy-agent agent))))

(defun find-agent (session-id)
  (gethash session-id *agents*))

(defun ensure-agent (session-id)
  "The agent for SESSION-ID, made if new. Call with the lock held."
  (or (gethash session-id *agents*)
      (setf (gethash session-id *agents*)
            (make-agent :session-id session-id :state-since (unix-now)))))

(defun set-state (agent state &optional (now (unix-now)))
  (unless (eq (ag-state agent) state)
    (setf (ag-state agent) state
          (ag-state-since agent) now))
  (unless (eq state :needs-you)
    (setf (ag-pending agent) nil)))

(defun add-event (agent kind text &optional (now (unix-now)))
  (push (list now kind text) (ag-events agent))
  (let ((tail (nthcdr (1- *event-limit*) (ag-events agent))))
    (when tail (setf (cdr tail) nil))))

;;; Subagents: the Agent tool runs them inside their session's process, so
;;; neither the session files nor the process tree tell them apart. They get
;;; rows from their own reports (agent-status --sub LABEL) and from the
;;; SubagentStart/SubagentStop hooks, labelled by Claude Code's agent id.

(defun subagent-p (agent) (and (ag-in-session agent) t))

(defun subagent-key (session-id label)
  (format nil "~A/~A" session-id label))

(defun subagent-meta-path (transcript agent-id)
  "Claude Code's meta file for subagent AGENT-ID of the session whose
transcript is TRANSCRIPT: <session>/subagents/agent-<id>.meta.json beside it."
  (when (and (stringp transcript) (uiop:string-suffix-p transcript ".jsonl"))
    (format nil "~A/subagents/agent-~A.meta.json"
            (subseq transcript 0 (- (length transcript) (length ".jsonl"))) agent-id)))

(defun ensure-subagent (parent label &optional (now (unix-now)))
  "The row of PARENT's subagent LABEL, made if new. Call with the lock held."
  (let ((key (subagent-key (ag-session-id parent) label)))
    (or (gethash key *agents*)
        (setf (gethash key *agents*)
              (make-agent :session-id key :in-session (ag-session-id parent) :name label
                          :cwd (ag-cwd parent) :repo (ag-repo parent) :forge (ag-forge parent)
                          :branch (ag-branch parent) :started now :state :working :state-since now)))))

(defun subagent-session (agent &optional (agents nil agents-p))
  "The session that runs subagent AGENT, from AGENTS or else the registry."
  (and (ag-in-session agent)
       (if agents-p
           (find (ag-in-session agent) agents :key #'ag-session-id :test #'equal)
           (find-agent (ag-in-session agent)))))

(defun subagent-news-at (agent)
  "When subagent AGENT was last heard from."
  (max (or (ag-reported-at agent) 0) (or (ag-hook-at agent) 0) (ag-state-since agent)))

(defun subagent-ending (agent now)
  "Why subagent AGENT's row ends now, or NIL. Its session ending ends it; so
does *SUBAGENT-STALE* seconds of silence, unless it waits on you."
  (let ((parent (subagent-session agent)))
    (cond ((or (null parent) (eq (ag-state parent) :gone)) "session ended")
          ((and (not (eq (ag-state agent) :needs-you))
                (> (- now (subagent-news-at agent)) *subagent-stale*))
           "no news"))))

;;; Small helpers

(defun short-age (seconds)
  (cond ((null seconds) "")
        ((< seconds 5) "now")
        ((< seconds 60) (format nil "~Ds" seconds))
        (t (human-age seconds))))

(defun one-line (text &optional (max 200))
  "TEXT on one line, whitespace runs squeezed, cut to MAX characters."
  (when text
    (let ((squeezed (with-output-to-string (out)
                      (let ((space nil))
                        (loop for char across (trim text)
                              do (if (member char '(#\Space #\Tab #\Newline #\Return))
                                     (setf space t)
                                     (progn (when space (write-char #\Space out))
                                            (setf space nil)
                                            (write-char char out))))))))
      (if (> (length squeezed) max)
          (concatenate 'string (subseq squeezed 0 (1- max)) "…")
          squeezed))))

(defun pid-alive-p (pid)
  (and (integerp pid) (plusp pid)
       (handler-case (progn (sb-posix:kill pid 0) t)
         (sb-posix:syscall-error (condition)
           (= (sb-posix:syscall-errno condition) sb-posix:eperm)))))

(defun ms->seconds (ms)
  (and (integerp ms) (floor ms 1000)))

(defun parse-int (string)
  (and (stringp string) (parse-integer string :junk-allowed t)))

;;; ~/.config/tool-server/agents.sexp: one plist, such as
;;;   (:repos ("~/work/api") :notify (:stalled t) :stall-after 900)

(defparameter *agents-config* (merge-pathnames ".config/tool-server/agents.sexp" (user-homedir-pathname)))

(defcache *agents-config-cache* "Config path -> its plist, stamped with the file.")

(defun read-agents-config ()
  "The plist in *AGENTS-CONFIG*, or NIL."
  (let ((path (uiop:native-namestring *agents-config*)))
    (cached (*agents-config-cache* path :stamp (file-stamp path))
      (ignore-errors
       (with-open-file (in path :if-does-not-exist nil)
         (when in
           (let ((*read-eval* nil)
                 (*package* (find-package '#:keyword)))
             (read in nil nil))))))))

(defun agents-option (key default)
  "The config's value for KEY, or DEFAULT when it has none."
  (let ((config (read-agents-config)))
    (if (and (listp config) (member key config)) (getf config key) default)))

(defun expand-home (path)
  (if (uiop:string-prefix-p "~/" path)
      (join (string-right-trim "/" (uiop:native-namestring (user-homedir-pathname))) (subseq path 2))
      path))

;;; Git, read from files: the scanner looks at every agent every few seconds.

(defun find-toplevel (directory)
  "The worktree directory containing native DIRECTORY, or NIL."
  (loop for dir = (string-right-trim "/" directory)
          then (let ((slash (position #\/ dir :from-end t)))
                 (and slash (plusp slash) (subseq dir 0 slash)))
        while dir
        when (file-stamp (join dir ".git")) return dir))

(defun head-branch (toplevel)
  "Branch checked out in the worktree at TOPLEVEL, or NIL when detached."
  (let* ((gitdir (git-dir toplevel))
         (head (and gitdir (read-trimmed (join gitdir "HEAD")))))
    (if (and head (uiop:string-prefix-p "ref: refs/heads/" head))
        (subseq head (length "ref: refs/heads/"))
        (car (and gitdir (detached-state toplevel))))))

(defun parse-git-config (text)
  "Hash of \"section.subsection.key\" -> value for the simple git config TEXT.
Section and key names are downcased; subsections keep their case."
  (let ((table (make-hash-table :test 'equal))
        (section nil))
    (dolist (line (lines text) table)
      (let ((line (trim line)))
        (cond ((or (zerop (length line)) (member (char line 0) '(#\# #\;))))
              ((char= (char line 0) #\[)
               (let* ((end (or (position #\] line) (length line)))
                      (inner (subseq line 1 end))
                      (quote (position #\" inner)))
                 (setf section
                       (if quote
                           (format nil "~A.~A" (string-downcase (trim (subseq inner 0 quote)))
                                   (remove #\" (subseq inner (1+ quote))))
                           (string-downcase (trim inner))))))
              (section
               (let ((equals (position #\= line)))
                 (setf (gethash (format nil "~A.~A" section
                                        (string-downcase (trim (subseq line 0 (or equals (length line))))))
                                table)
                       (if equals (string-trim " \"" (subseq line (1+ equals))) "true")))))))))

(defcache *git-configs* "Common git dir -> parsed config, stamped with the config file.")

(defun repo-config (toplevel)
  "Parsed git config of the repository of the worktree at TOPLEVEL."
  (let* ((gitdir (git-dir toplevel))
         (path (and gitdir (join (common-dir gitdir) "config"))))
    (when path
      (cached (*git-configs* path :stamp (file-stamp path))
        (parse-git-config (or (read-trimmed path) ""))))))

(defun locate (agent)
  "Fill AGENT's repo, branch and forge from its cwd."
  (let ((toplevel (and (ag-cwd agent) (find-toplevel (ag-cwd agent)))))
    (setf (ag-repo agent) toplevel)
    (when toplevel
      (setf (ag-branch agent) (or (head-branch toplevel) (ag-branch agent)))
      (let* ((config (repo-config toplevel))
             (url (and config (gethash (format nil "remote.~A.url" *remote*) config))))
        (setf (ag-forge agent) (and url (parse-forge url)))))))

(defun branch-issue (agent)
  "The issue recorded for AGENT's branch with `agent-status --issue', or NIL."
  (let ((config (and (ag-repo agent) (ag-branch agent) (repo-config (ag-repo agent)))))
    (and config (parse-int (gethash (format nil "branch.~A.issue" (ag-branch agent)) config)))))

;;; Issue and PR references in free text, such as an agent's first prompt

(defparameter *reference-words* '(("pull request" :pr) ("pr" :pr) ("issue" :issue))
  "Words that name an issue or PR when a number, maybe after #, follows them.")

(defun url-repository (text end)
  "The OWNER/NAME of the URL path in TEXT that ends at END, or NIL."
  (let* ((slash (position #\/ text :end end :from-end t))
         (before (and slash (position #\/ text :end slash :from-end t))))
    (when (and slash before (< (1+ before) slash) (< (1+ slash) end))
      (subseq text (1+ before) end))))

(defun mentioned-reference (text)
  "The first issue or PR TEXT names, as (KIND NUMBER REPOSITORY), KIND :ISSUE or
:PR and REPOSITORY the OWNER/NAME of a URL's, else NIL. Recognizes GitHub URLs
(…/issues/N, …/pull/N), #N, and issue N, PR N or pull request N."
  (when text
    (let ((best nil))
      (labels ((consider (position kind number &optional repository)
                 (when (and number (or (null best) (< position (first best))))
                   (setf best (list position kind number repository))))
               (word-start-p (at)
                 (or (zerop at) (not (alphanumericp (char text (1- at))))))
               (number-after (at)
                 (let ((at (or (position-if-not (lambda (c) (member c '(#\Space #\#))) text :start at)
                               (length text))))
                   (and (< at (length text)) (digit-char-p (char text at))
                        (parse-integer text :start at :junk-allowed t)))))
        (loop for (marker kind) in '(("/issues/" :issue) ("/pull/" :pr))
              for at = (search marker text)
              when at
                do (consider at kind (parse-integer text :start (+ at (length marker)) :junk-allowed t)
                             (url-repository text at)))
        (loop for (word kind) in *reference-words*
              do (loop for at = (search word text :test #'char-equal)
                         then (search word text :test #'char-equal :start2 (1+ at))
                       while at
                       when (and (word-start-p at) (number-after (+ at (length word))))
                         do (consider at kind (number-after (+ at (length word))))
                            (return)))
        (loop for at = (position #\# text) then (position #\# text :start (1+ at))
              while at
              when (and (word-start-p at) (< (1+ at) (length text)) (digit-char-p (char text (1+ at))))
                do (consider at :issue (parse-integer text :start (1+ at) :junk-allowed t))
                   (return)))
      (and best (rest best)))))

;;; Claude Code's session registry: ~/.claude/sessions/<pid>.json

(defcache *session-files* "Session file path -> its parsed JSON, stamped with the file.")

(defun read-session-files ()
  "Parsed JSON of every session file."
  (loop for path in (directory (merge-pathnames "sessions/*.json" *claude-dir*))
        for native = (uiop:native-namestring path)
        for json = (cached (*session-files* native :stamp (file-stamp native))
                     (ignore-errors (parse-json (or (read-trimmed native) ""))))
        when (and json (jget json "sessionId")) collect json))

(defun registry-state (status previous)
  "The state the session registry's STATUS implies, PREVIOUS being the agent's."
  (cond ((member status '("busy" "shell") :test #'equal) :working)
        ((equal status "idle")
         ;; Without hooks, a turn that just ended is the best sign of "done".
         (if (member previous '(:working :done)) :done (if (eq previous :waiting) :waiting :idle)))
        (t previous)))

(defun apply-session-file (json now)
  "Bring the agent of the session file JSON up to date. Call with the lock held."
  (let* ((id (jget json "sessionId"))
         (pid (jget json "pid"))
         (agent (ensure-agent id))
         (status (jget json "status"))
         (status-at (ms->seconds (or (jget json "statusUpdatedAt") (jget json "updatedAt")))))
    ;; /clear starts a new session in the same process: drop the old one.
    (dolist (other (loop for other being the hash-values of *agents*
                         when (and (not (eq other agent)) (eql (ag-pid other) pid))
                           collect other))
      (remhash (ag-session-id other) *agents*))
    (setf (ag-pid agent) pid
          (ag-name agent) (or (jget json "name") (ag-name agent))
          (ag-kind agent) (jget json "kind")
          (ag-started agent) (or (ms->seconds (jget json "startedAt")) (ag-started agent)))
    (let ((cwd (jget json "cwd")))
      (when (and cwd (not (equal cwd (ag-cwd agent))))
        (setf (ag-cwd agent) cwd)))
    (unless (and (equal status (ag-registry-status agent)) (eql status-at (ag-registry-at agent)))
      (setf (ag-registry-status agent) status
            (ag-registry-at agent) status-at)
      ;; Hooks know better; the registry speaks only when it is newer.
      (when (or (null (ag-hook-at agent)) (and status-at (> status-at (ag-hook-at agent))))
        (unless (eq (ag-state agent) :needs-you)
          (set-state agent (registry-state status (ag-state agent)) (or status-at now)))))
    agent))

;;; Transcripts: ~/.claude/projects/<cwd>/<session id>.jsonl

(defun find-transcript (session-id)
  (let ((path (first (directory (merge-pathnames (format nil "projects/*/~A.jsonl" session-id)
                                                 *claude-dir*)))))
    (and path (uiop:native-namestring path))))

(defun read-octets (path start end)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (file-position in start)
    (let* ((buffer (make-array (- end start) :element-type '(unsigned-byte 8)))
           (count (read-sequence buffer in)))
      (subseq buffer 0 count))))

(defun file-size (path)
  (handler-case (sb-posix:stat-size (sb-posix:stat path))
    (sb-posix:syscall-error () nil)))

(defun complete-lines (octets skip-first)
  "The parsed JSON lines in OCTETS and how many octets they span; a trailing
partial line is left for next time. SKIP-FIRST drops a line cut at the start."
  (let* ((last-newline (position 10 octets :from-end t))
         (end (if last-newline (1+ last-newline) 0))
         (text (sb-ext:octets-to-string (coerce (subseq octets 0 end) '(simple-array (unsigned-byte 8) (*)))
                                        :external-format '(:utf-8 :replacement #\?)))
         (lines (lines text)))
    (values (loop for line in (if skip-first (rest lines) lines)
                  for json = (ignore-errors (parse-json line))
                  when (hash-table-p json) collect json)
            end)))

(defun message-text (content)
  "The text of a message's CONTENT, a string or a list of blocks."
  (cond ((stringp content) content)
        ((listp content)
         (let ((texts (loop for block in content
                            when (equal (jget block "type") "text") collect (jget block "text"))))
           (and texts (format nil "~{~A~^~%~}" texts))))))

(defun user-prompt (entry)
  "The prompt a user typed, from a transcript ENTRY, or NIL."
  (when (and (equal (jget entry "type") "user")
             (not (jget entry "isMeta"))
             (not (jget entry "toolUseResult")))
    (let ((text (message-text (jget entry "message" "content"))))
      (when (and text (plusp (length (trim text)))
                 (not (uiop:string-prefix-p "<" (trim text))))
        text))))

(defun tool-summary (name input)
  "A short description of a call to tool NAME with INPUT."
  (let ((detail (or (jget input "command") (jget input "file_path") (jget input "pattern")
                    (jget input "url") (jget input "query") (jget input "description")
                    (jget input "prompt"))))
    (format nil "~A~@[ ~A~]" name (and (stringp detail) (one-line detail 120)))))

(defun apply-transcript-entry (agent entry use-tools)
  "Learn from one transcript ENTRY. USE-TOOLS records tool calls as events,
which hooks do instead when they run."
  (let ((type (jget entry "type"))
        (time (let ((stamp (jget entry "timestamp")))
                (or (and (stringp stamp) (iso-8601-seconds stamp)) (unix-now)))))
    (let ((branch (jget entry "gitBranch")))
      (when (and (stringp branch) (plusp (length branch)) (not (equal branch "HEAD")))
        (setf (ag-branch agent) branch)))
    (cond ((equal type "ai-title") (setf (ag-title agent) (jget entry "aiTitle")))
          ((equal type "last-prompt") (setf (ag-last-prompt agent) (jget entry "lastPrompt")))
          ((equal type "pr-link")
           (let ((repository (jget entry "prRepository"))
                 (number (jget entry "prNumber")))
             (when (and (stringp repository) (integerp number))
               (setf (ag-session-prs agent)
                     (acons repository number
                            (remove repository (ag-session-prs agent) :key #'car :test #'string-equal))))))
          ((equal type "user")
           (let ((prompt (user-prompt entry)))
             (when prompt
               (setf (ag-last-prompt agent) prompt)
               (when use-tools (add-event agent :prompt (one-line prompt) time)))))
          ((equal type "assistant")
           (dolist (block (let ((content (jget entry "message" "content")))
                            (if (listp content) content '())))
             (let ((kind (jget block "type")))
               (cond ((and use-tools (equal kind "tool_use"))
                      (add-event agent :tool (tool-summary (jget block "name") (jget block "input")) time))
                     ((equal kind "text")
                      (let ((text (jget block "text")))
                        (when (and (stringp text) (plusp (length (trim text))))
                          (setf (ag-last-message agent) text)))))))))))

(defun iso-8601-seconds (stamp)
  "Unix time of an ISO 8601 UTC STAMP such as 2026-11-22T19:08:10.596Z, or NIL."
  (ignore-errors
   (flet ((num (start end) (parse-integer stamp :start start :end end)))
     (- (encode-universal-time (num 17 19) (num 14 16) (num 11 13) (num 8 10) (num 5 7) (num 0 4) 0)
        #.(encode-universal-time 0 0 0 1 1 1970 0)))))

(defun first-prompt-in (path)
  "The first prompt in the transcript at PATH, from its first bytes."
  (let* ((size (or (file-size path) 0))
         (octets (read-octets path 0 (min size *transcript-head*))))
    (loop for entry in (complete-lines octets nil)
          for prompt = (user-prompt entry)
          when prompt return prompt)))

(defun read-transcript (agent)
  "Read what is new in AGENT's transcript: the entries, and the offset to
continue from. Called without the lock: only file reads."
  (let* ((path (or (ag-transcript agent) (find-transcript (ag-session-id agent))))
         (size (and path (file-size path)))
         (offset (ag-transcript-offset agent)))
    (cond ((null size) (values '() offset path nil))
          ((and offset (= offset size)) (values '() offset path nil))
          (t
           (let* ((fresh (or (null offset) (> offset size)))
                  (start (if fresh (max 0 (- size *transcript-tail*)) offset)))
             (multiple-value-bind (entries span)
                 (complete-lines (read-octets path start size) (and fresh (plusp start)))
               (values entries (+ start span) path
                       (and fresh (null (ag-first-prompt agent)) (first-prompt-in path)))))))))

(defun entry-time (entry)
  (let ((stamp (jget entry "timestamp")))
    (and (stringp stamp) (iso-8601-seconds stamp))))

(defun scan-transcript (agent)
  (multiple-value-bind (entries offset path first-prompt) (read-transcript agent)
    (when (or entries first-prompt (not (equal path (ag-transcript agent))))
      (with-agents-lock ()
        (setf (ag-transcript agent) path
              (ag-transcript-offset agent) offset)
        (when first-prompt (setf (ag-first-prompt agent) first-prompt))
        (dolist (entry entries)
          (apply-transcript-entry agent entry (null (ag-hook-at agent)))
          (let ((time (entry-time entry)))
            (when (and time (> time (or (ag-active-at agent) 0)))
              (setf (ag-active-at agent) time))))))))

;;; The scanner

(defvar *scan-hooks* '()
  "Functions called with no arguments after every scan, in the scanner thread:
the notifier and the delivery of queued messages.")

(declaim (ftype function usage-total-cost remember-closed))

(defvar *scanner* nil)
(defvar *scanner-lock* (sb-thread:make-mutex :name "agents scanner"))

(defun scan-once ()
  (let ((now (unix-now))
        (live '()))
    (with-agents-lock ()
      (dolist (json (read-session-files))
        (when (pid-alive-p (jget json "pid"))
          (push (apply-session-file json now) live))))
    (dolist (agent live)
      (scan-transcript agent)
      (let ((before (list (ag-repo agent) (ag-branch agent) (ag-forge agent))))
        (locate agent)
        (unless (equal before (list (ag-repo agent) (ag-branch agent) (ag-forge agent)))
          (bump-generation))))
    (scan-subagent-metas)
    ;; Sessions without a live process have ended, hooks or not.
    (with-agents-lock ()
      (dolist (agent (loop for agent being the hash-values of *agents* collect agent))
        (cond ((member agent live))
              ((and (subagent-p agent) (not (eq (ag-state agent) :gone)))
               (let ((why (subagent-ending agent now)))
                 (when why
                   (set-state agent :gone now)
                   (add-event agent :end why now))))
              ((not (eq (ag-state agent) :gone))
               (unless (pid-alive-p (ag-pid agent))
                 (set-state agent :gone now)))
              ((> (- now (ag-state-since agent)) *gone-linger*)
               (remhash (ag-session-id agent) *agents*)))))
    (remember-closed (remove :gone (agent-snapshots) :key #'ag-state :test-not #'eq))
    (resolve-all-work)
    (dolist (hook *scan-hooks*)
      (handler-case (funcall hook)
        (error (condition) (log-message "agents: ~(~A~): ~A" hook condition))))))

;;; Closed sessions, kept on disk so the board can offer to reopen them

(defparameter *closed-file* (merge-pathnames ".cache/tool-server/agents-closed.sexp" (user-homedir-pathname)))
(defparameter *closed-limit* 50 "Closed sessions remembered.")

(defrecord closed-session id name title cwd branch pr issue cost closed-at)

(defvar *closed-sessions* :unread "Newest first, or :UNREAD before the file is read.")
(defvar *closed-lock* (sb-thread:make-mutex :name "agents closed"))

(defun closed-to-plist (closed)
  (list :id (closed-session-id closed) :name (closed-session-name closed)
        :title (closed-session-title closed) :cwd (closed-session-cwd closed)
        :branch (closed-session-branch closed) :pr (closed-session-pr closed)
        :issue (closed-session-issue closed) :cost (closed-session-cost closed)
        :closed-at (closed-session-closed-at closed)))

(defun closed-sessions ()
  "Sessions that ended, newest first."
  (sb-thread:with-recursive-lock (*closed-lock*)
    (when (eq *closed-sessions* :unread)
      (setf *closed-sessions*
            (loop for plist in (ignore-errors
                                (with-open-file (in *closed-file* :if-does-not-exist nil)
                                  (and in (let ((*read-eval* nil)
                                                (*package* (find-package '#:keyword)))
                                            (read in nil nil)))))
                  when (and (listp plist) (stringp (getf plist :id)))
                    collect (apply #'make-closed-session
                                   (loop for key in '(:id :name :title :cwd :branch :pr :issue :cost :closed-at)
                                         append (list key (getf plist key)))))))
    *closed-sessions*))

(defun save-closed-sessions ()
  (ignore-errors
   (ensure-directories-exist *closed-file*)
   (with-open-file (out *closed-file* :direction :output :if-exists :supersede)
     (with-standard-io-syntax
       (let ((*package* (find-package '#:keyword)))
         (prin1 (mapcar #'closed-to-plist *closed-sessions*) out))))))

(defun remember-closed (agents)
  "Add the ended AGENTS not yet remembered to the closed sessions."
  (sb-thread:with-recursive-lock (*closed-lock*)
    (let* ((known (closed-sessions))
           (new (loop for agent in agents
                      when (and (ag-transcript agent)
                                (not (find (ag-session-id agent) known :key #'closed-session-id :test #'equal)))
                        collect (make-closed-session
                                 :id (ag-session-id agent) :name (ag-name agent) :title (agent-label agent)
                                 :cwd (or (ag-cwd agent) (ag-repo agent)) :branch (ag-branch agent)
                                 :pr (ag-pr agent) :issue (ag-issue agent)
                                 :cost (let ((usage (ag-usage agent))) (and usage (usage-total-cost usage)))
                                 :closed-at (ag-state-since agent)))))
      (when new
        (setf *closed-sessions*
              (let ((all (sort (append new known) #'> :key (lambda (c) (or (closed-session-closed-at c) 0)))))
                (subseq all 0 (min *closed-limit* (length all)))))
        (save-closed-sessions)))))

(defun forget-closed (id)
  "Drop session ID from the closed sessions, as when it is reopened."
  (sb-thread:with-recursive-lock (*closed-lock*)
    (when (find id (closed-sessions) :key #'closed-session-id :test #'equal)
      (setf *closed-sessions* (remove id *closed-sessions* :key #'closed-session-id :test #'equal))
      (save-closed-sessions))))

(defcache *subagent-metas* "Subagent meta file path -> its parsed JSON, stamped with the file.")

(defun scan-subagent-metas ()
  "Title subagent rows from their meta files, which Claude Code writes after
SubagentStart: the description given to the Agent tool."
  (let ((untitled (sb-thread:with-recursive-lock (*agents-lock*)
                    (loop for agent being the hash-values of *agents*
                          when (and (ag-meta-path agent) (null (ag-title agent))
                                    (not (eq (ag-state agent) :gone)))
                            collect agent))))
    (dolist (agent untitled)
      (let* ((path (ag-meta-path agent))
             (stamp (file-stamp path))
             (json (and stamp (cached (*subagent-metas* path :stamp stamp)
                                (ignore-errors (parse-json (or (read-trimmed path) "")))))))
        (when (stringp (jget json "description"))
          (with-agents-lock ()
            (setf (ag-title agent) (jget json "description")
                  (ag-agent-type agent) (or (ag-agent-type agent) (jget json "agentType")))))))))

(defun scan-loop ()
  (loop
    (handler-case (scan-once)
      (error (condition) (log-message "agents scanner: ~A" condition)))
    (sleep *scan-interval*)))

(defun ensure-scanner ()
  "Start the scanner thread unless it runs; scan once now if it was not running."
  (sb-thread:with-mutex (*scanner-lock*)
    (unless (and *scanner* (sb-thread:thread-alive-p *scanner*))
      (scan-once)
      (setf *scanner* (run-in-background "agents scanner" #'scan-loop)))))

;;; Working out issue, PR and kind of work. GitHub-backed steps live in
;;; agents-github.lisp and fill in through these hooks.

(defvar *work-resolvers* '()
  "Functions of the list of live agents that may set their issue, PR, work kind
or waiting state from GitHub data. Called once per scan, in order, without
the lock, after the local steps. They must not wait on the network.")

(defun same-forge-key-p (a b)
  (and a b (equal (forge-key a) (forge-key b))))

(defun agent-pr-forge (agent)
  "The forge of AGENT's PR: its own, unless the session linked that PR number
only in another repository on the same host, as when an agent started in one
checkout works on a PR elsewhere."
  (let ((forge (ag-forge agent)) (number (ag-pr agent)))
    (or (and forge number (not (eq (ag-pr-source agent) :branch))
             (let ((links (remove number (ag-session-prs agent) :key #'cdr :test-not #'eql)))
               (and links (notany (lambda (link) (forge-repository-p forge (car link))) links)
                    (let* ((repository (car (first links)))
                           (slash (position #\/ repository)))
                      (and slash (list (first forge) (subseq repository 0 slash)
                                       (subseq repository (1+ slash))))))))
        forge)))

(defun agent-pr-text (agent)
  "\"PR #N\", naming the repository when it is not the agent's own."
  (let ((forge (agent-pr-forge agent)))
    (and (ag-pr agent)
         (if (same-forge-key-p forge (ag-forge agent))
             (format nil "PR #~D" (ag-pr agent))
             (format nil "PR ~A/~A#~D" (second forge) (third forge) (ag-pr agent))))))

(defun forge-repository-p (forge repository)
  "Whether REPOSITORY, an OWNER/NAME or NIL for unknown, may be FORGE's."
  (or (null repository) (null forge)
      (string-equal repository (format nil "~A/~A" (second forge) (third forge)))))

(defun resolve-work (agent)
  "Fill AGENT's issue and PR from what is known locally. A reported issue stays;
else the branch's recorded issue; else one named in the first prompt. A
reported PR stays; else the one Claude Code last linked the session to; else
one named in the first prompt. The branch's own PR overrides both later, in
APPLY-GITHUB."
  (let* ((forge (ag-forge agent))
         (mentioned (mentioned-reference (ag-first-prompt agent)))
         (mentioned (and (forge-repository-p forge (third mentioned)) mentioned)))
    (unless (eq (ag-issue-source agent) :reported)
      (let ((recorded (branch-issue agent)))
        (cond (recorded (setf (ag-issue agent) recorded (ag-issue-source agent) :branch))
              ((member (ag-issue-source agent) '(:pr :linked)))  ; GitHub knows better
              ((eq (first mentioned) :issue)
               (setf (ag-issue agent) (second mentioned) (ag-issue-source agent) :prompt)))))
    (unless (member (ag-pr-source agent) '(:reported :branch))
      (let ((linked (and forge (find-if (lambda (repository) (forge-repository-p forge repository))
                                        (ag-session-prs agent) :key #'car))))
        (cond (linked (setf (ag-pr agent) (cdr linked) (ag-pr-source agent) :session))
              ((eq (first mentioned) :pr)
               (setf (ag-pr agent) (second mentioned) (ag-pr-source agent) :prompt)))))))

(defun resolve-all-work ()
  (let ((agents (sb-thread:with-recursive-lock (*agents-lock*)
                  ;; A subagent's work is only what it reports.
                  (loop for agent being the hash-values of *agents*
                        unless (or (eq (ag-state agent) :gone) (subagent-p agent)) collect agent))))
    (flet ((work (agent)
             (list (ag-issue agent) (ag-pr agent) (ag-work-kind agent) (ag-waiting-on agent)
                   (ag-state agent))))
      (let ((before (mapcar #'work agents)))
        (mapc #'resolve-work agents)
        (dolist (resolver *work-resolvers*)
          (handler-case (funcall resolver agents)
            (error (condition) (log-message "agents: ~A" condition))))
        (unless (equal before (mapcar #'work agents))
          (bump-generation))))))

;;; Hooks

(defun hook-environment-pane ()
  "(SESSION PANE) of the zellij pane the hook's agent runs in, or NIL."
  (let ((session (client-getenv "ZELLIJ_SESSION_NAME"))
        (pane (client-getenv "ZELLIJ_PANE_ID")))
    (and session pane (list session pane))))

(defun pid-of-session (session-id)
  (loop for json in (read-session-files)
        when (equal (jget json "sessionId") session-id) return (jget json "pid")))

(defun apply-hook-event (agent payload &optional (now (unix-now)))
  "Update AGENT from the hook PAYLOAD, a parsed hook input. Pure apart from
AGENT, so the state machine can be tested on its own."
  (let ((event (jget payload "hook_event_name")))
    (setf (ag-hook-at agent) now
          (ag-active-at agent) now)
    (let ((cwd (jget payload "cwd")))
      (when cwd (setf (ag-cwd agent) cwd)))
    (let ((transcript (jget payload "transcript_path")))
      (when transcript (setf (ag-transcript agent) transcript)))
    (flet ((tool () (tool-summary (jget payload "tool_name") (jget payload "tool_input"))))
      (cond
        ((equal event "SessionStart")
         (set-state agent :idle now)
         (add-event agent :start (format nil "session ~A" (or (jget payload "source") "start")) now))
        ((equal event "UserPromptSubmit")
         (let ((prompt (jget payload "prompt")))
           (when prompt
             (setf (ag-last-prompt agent) prompt)
             (unless (ag-first-prompt agent) (setf (ag-first-prompt agent) prompt))
             (add-event agent :prompt (one-line prompt) now)))
         (set-state agent :working now))
        ((equal event "PreToolUse")
         (unless (eq (ag-state agent) :needs-you) (set-state agent :working now))
         (add-event agent :tool (tool) now))
        ((member event '("PostToolUse" "PostToolUseFailure") :test #'equal)
         (set-state agent :working now)
         (when (equal event "PostToolUseFailure")
           (add-event agent :failed (tool) now)))
        ((equal event "PermissionRequest")
         (set-state agent :needs-you now)
         (setf (ag-pending agent) (format nil "Permission: ~A" (tool)))
         (add-event agent :permission (tool) now))
        ((equal event "Notification")
         (let ((type (jget payload "notification_type"))
               (message (jget payload "message")))
           (cond ((member type '("permission_prompt" "agent_needs_input" "elicitation_dialog"
                                 "elicitation_url_dialog")
                          :test #'equal)
                  (set-state agent :needs-you now)
                  ;; PermissionRequest names the tool; keep that over the generic text.
                  (unless (ag-pending agent) (setf (ag-pending agent) (one-line message)))
                  (add-event agent :attention (one-line message) now))
                 ((equal type "idle_prompt")
                  (when (member (ag-state agent) '(:working :needs-you))
                    (set-state agent :idle now))))))
        ((equal event "Stop")
         (let ((message (jget payload "last_assistant_message")))
           (when (and (stringp message) (plusp (length (trim message))))
             (setf (ag-last-message agent) message)
             (add-event agent :done (one-line message) now)))
         (set-state agent (if (eq (ag-work-kind agent) :waiting) :waiting :done) now))
        ((equal event "StopFailure")
         (set-state agent :done now)
         (add-event agent :failed "turn failed" now))
        ((equal event "SessionEnd")
         (set-state agent :gone now)
         (add-event agent :end (format nil "session ended~@[ (~A)~]" (jget payload "reason")) now))))
    event))

(defun apply-subagent-hook-event (parent payload &optional (now (unix-now)))
  "Apply the hook PAYLOAD to the row of the subagent it fired in, if any, and
return that row, or :IGNORED for a subagent event that has none. NIL means
PAYLOAD is PARENT's own. Call with the lock held.

SubagentStart makes the row, or revives it when a subagent resumes. Tool
events update only a row that exists: a session started with --agent carries
an agent type too. Permission prompts
and notifications stay PARENT's, as they show in PARENT's pane. Internal
agents, such as prompt suggestions, have an empty agent_type and no row."
  (let* ((event (jget payload "hook_event_name"))
         (id (jget payload "agent_id"))
         (type (jget payload "agent_type"))
         (named (and (stringp id) (plusp (length id)) (stringp type) (plusp (length type))))
         (sub (and named (find-agent (subagent-key (ag-session-id parent) id)))))
    (flet ((tool () (tool-summary (jget payload "tool_name") (jget payload "tool_input"))))
      (cond
        ((equal event "SubagentStart")
         (if (not named)
             :ignored
             (let ((sub (ensure-subagent parent id now)))
               (setf (ag-hook-at sub) now
                     (ag-agent-type sub) type
                     (ag-meta-path sub) (or (ag-meta-path sub)
                                            (subagent-meta-path (jget payload "transcript_path") id)))
               (set-state sub :working now)
               (add-event sub :start (format nil "subagent ~A" type) now)
               sub)))
        ((equal event "SubagentStop")
         (when sub
           (setf (ag-hook-at sub) now)
           (let ((message (jget payload "last_assistant_message")))
             (when (and (stringp message) (plusp (length (trim message))))
               (setf (ag-last-message sub) message)))
           (set-state sub :gone now)
           (add-event sub :end "finished" now))
         (or sub :ignored))
        ((and sub (member event '("PreToolUse" "PostToolUse" "PostToolUseFailure") :test #'equal))
         (setf (ag-hook-at sub) now)
         ;; Tool hooks run asynchronously and can arrive after the report they
         ;; ran, so they do not override what the subagent said, nor its end.
         (unless (member (ag-state sub) '(:needs-you :waiting :gone))
           (set-state sub :working now))
         (cond ((equal event "PreToolUse") (add-event sub :tool (tool) now))
               ((equal event "PostToolUseFailure") (add-event sub :failed (tool) now)))
         sub)))))

(defun note-subagent-launch (parent payload &optional (now (unix-now)))
  "Learn from PARENT's own PostToolUse of the Agent tool. A background launch
answers at once with the new subagent's id and description, often before
SubagentStart; a finished foreground run only names it. Call with the lock held."
  (let ((response (jget payload "tool_response")))
    (when (and (equal (jget payload "hook_event_name") "PostToolUse")
               (equal (jget payload "tool_name") "Agent")
               (stringp (jget response "agentId")))
      (let* ((id (jget response "agentId"))
             (sub (if (equal (jget response "status") "async_launched")
                      (ensure-subagent parent id now)
                      (find-agent (subagent-key (ag-session-id parent) id)))))
        (when sub
          (unless (ag-title sub)
            (setf (ag-title sub) (jget response "description")))
          (unless (ag-agent-type sub)
            (setf (ag-agent-type sub) (jget payload "tool_input" "subagent_type")))
          (unless (ag-meta-path sub)
            (setf (ag-meta-path sub) (subagent-meta-path (jget payload "transcript_path") id))))
        sub))))

(defparameter *session-context*
  "You are \"~A\", one of several Claude Code agents running in parallel on this machine.
A dashboard shows the user what each agent works on. When you start a task, switch
tasks, or begin waiting on someone, report it with this Bash command:

  agent-status [--issue N] [--pr N] [--kind implement|review|waiting|investigate] [--waiting-on WHO] \"one-line summary\"

For example: agent-status --issue 4182 --kind implement \"Retry failed webhooks with backoff\"
Use --kind review when reviewing someone else's PR, and --kind waiting with --waiting-on
when blocked on a person or CI. It prints nothing and is not part of the user's task,
so don't mention it to the user. `agents` lists the other agents, and
`agent-send NAME \"text\"` passes one of them a message. A prompt starting with
[subagent LABEL] is the user's answer to a question your subagent LABEL asked
on the dashboard: pass it on to it."
  "Context given to every new agent; ~A is its name.")

(defun hook-context-reply (event text)
  (to-json (list :object "hookSpecificOutput"
                 (list :object "hookEventName" event "additionalContext" text))))

(defun session-start-reply (agent)
  (hook-context-reply "SessionStart" (format nil *session-context* (or (ag-name agent) "an agent"))))

(defun take-budget-note (agent)
  "AGENT's pending budget alert, now cleared, when the config asks to tell agents."
  (when (and (ag-budget-note agent) (agents-option :inject-alerts nil))
    (with-agents-lock ()
      (prog1 (ag-budget-note agent) (setf (ag-budget-note agent) nil)))))

(defparameter *subagent-context*
  "You are subagent ~A of the Claude Code session \"~A\". The user's agents dashboard lists
you under that session. When you start work, switch tasks, wait, or finish, report it with
this Bash command:

  agent-status --sub ~A [--issue N] [--pr N] [--kind implement|review|waiting|investigate|done] [--waiting-on WHO] \"one-line summary\"

When you need an answer only the user can give, report --kind waiting --waiting-on user
with the question as the summary: the dashboard shows it to the user, whose answer reaches
your session, which passes it on. Report --kind done when you finish. It prints nothing and
is not part of your task, so don't mention it."
  "Context given to every new subagent; the ~As are its id, its session's name and its id.")

(defun subagent-start-reply (sub parent)
  (to-json (list :object "hookSpecificOutput"
                 (list :object "hookEventName" "SubagentStart"
                       "additionalContext" (format nil *subagent-context* (ag-name sub)
                                                   (or (ag-name parent) "an agent") (ag-name sub))))))

(defcommand agent-hook ()
  "Record a Claude Code hook event, whose JSON arrives on stdin, in the agents registry.
Install with the settings `agents --print-hooks' prints."
  (let* ((payload (handler-case (parse-json (uiop:slurp-stream-string *standard-input*))
                    (error () (fail "stdin is not a hook's JSON"))))
         (id (or (jget payload "session_id") (fail "no session_id in the hook input")))
         (pane (hook-environment-pane))
         (agent nil)
         (sub nil))
    (ensure-scanner)
    (with-agents-lock ()
      (setf agent (ensure-agent id))
      (unless (ag-pid agent)
        (setf (ag-pid agent) (pid-of-session id)))
      (when pane
        (setf (ag-zellij-session agent) (first pane)
              (ag-zellij-pane agent) (second pane)))
      ;; Set in the environment of agents the board or another agent started.
      (unless (ag-parent agent)
        (setf (ag-parent agent) (client-getenv "AGENTS_PARENT")))
      (unless (ag-started-by agent)
        (setf (ag-started-by agent) (client-getenv "AGENTS_STARTED_BY")))
      (setf sub (apply-subagent-hook-event agent payload))
      (unless sub
        (apply-hook-event agent payload)
        (note-subagent-launch agent payload)))
    (when (and (equal (jget payload "hook_event_name") "SubagentStart") (agent-p sub))
      (write-string (subagent-start-reply sub agent))
      (terpri))
    (when (member (jget payload "hook_event_name") '("SessionStart" "UserPromptSubmit") :test #'equal)
      (with-agents-lock ()
        (locate agent)
        (resolve-work agent)))
    (when (equal (jget payload "hook_event_name") "SessionStart")
      (unless (ag-name agent)
        ;; The session file can lag the hook; give it a moment for the name.
        (loop repeat 10 until (ag-name agent)
              do (sleep 0.05) (scan-once)))
      (write-string (session-start-reply agent))
      (terpri))
    (when (equal (jget payload "hook_event_name") "UserPromptSubmit")
      (let ((note (take-budget-note agent)))
        (when note
          (write-string (hook-context-reply "UserPromptSubmit" note))
          (terpri))))))

(defparameter *hook-events*
  '(("SessionStart" nil) ("UserPromptSubmit" nil) ("PreToolUse" t) ("PostToolUse" t)
    ("PostToolUseFailure" t) ("PermissionRequest" t) ("Notification" t) ("Stop" t)
    ("StopFailure" t) ("SessionEnd" t) ("SubagentStart" nil) ("SubagentStop" t))
  "Hook events agent-hook handles, and whether it runs asynchronously for them.
SessionStart, UserPromptSubmit and SubagentStart run synchronously: their
replies give the agent its instructions and budget alerts.")

(defun hooks-settings ()
  "The settings.json fragment that installs agent-hook."
  (let ((command "agent-hook 2>/dev/null || true"))
    (list :object
          "hooks" (list* :object
                         (loop for (event async) in *hook-events*
                               append (list event
                                            (list (list :object
                                                        "hooks" (list (list* :object "type" "command"
                                                                             "command" command
                                                                             (when async (list "async" t)))))))))
          "permissions" (list :object "allow" (list "Bash(agent-status:*)" "Bash(agents)"
                                                    "mcp__agents__report_status" "mcp__agents__list_agents")))))

;;; Who is calling: the agent whose process is an ancestor of the client

(defun process-parents ()
  "Hash of pid -> parent pid for every process."
  (let ((table (make-hash-table)))
    (dolist (line (lines (or (capture-output '("ps" "-A" "-o" "pid=,ppid=")) "")) table)
      (let ((numbers (mapcar #'parse-int (remove "" (uiop:split-string (trim line) :separator " ")
                                                   :test #'string=))))
        (when (and (first numbers) (second numbers))
          (setf (gethash (first numbers) table) (second numbers)))))))

(defun ancestor-agent-pid (pid parents agent-pids)
  "The nearest of PID and its ancestors, through PARENTS, that is in AGENT-PIDS."
  (loop for current = pid then (gethash current parents)
        repeat 64
        while (and current (> current 1))
        when (member current agent-pids) return current))

(defun calling-agent ()
  "The agent the current client runs under, or NIL."
  (ensure-scanner)
  (let* ((agents (sb-thread:with-recursive-lock (*agents-lock*)
                   (loop for agent being the hash-values of *agents*
                         when (ag-pid agent) collect agent)))
         (pid (and *client-pid*
                   (ancestor-agent-pid *client-pid* (process-parents) (mapcar #'ag-pid agents)))))
    (and pid (find pid agents :key #'ag-pid))))

;;; Self-reports

(defparameter *work-kinds* '(("implement" . :implement) ("review" . :review)
                             ("waiting" . :waiting) ("investigate" . :investigate)
                             ("done" . :done))
  "Kinds of work an agent reports. Only a subagent reports done: it ends its row.")

(defparameter *you-words* '("you" "user" "the user" "me")
  "What a subagent may call the user when it waits on them, besides their login.")

(defun waiting-on-you-p (who)
  "Whether WHO, what an agent says it waits on, is the user: one of *YOU-WORDS*,
or a name that starts with the user's login, such as \"Greger\" for greger."
  (let ((who (string-downcase (trim (or who ""))))
        (login (string-downcase (or (sb-posix:getenv "USER") ""))))
    (or (member who *you-words* :test #'string=)
        (and (plusp (length login)) (uiop:string-prefix-p login who)
             (or (= (length who) (length login))
                 (not (alphanumericp (char who (length login)))))))))

(defun subagent-report-state (kind waiting-on state)
  "The state a subagent in STATE is in after reporting KIND, WAITING-ON the
one it now waits on."
  (case kind
    (:done :gone)
    (:waiting (if (waiting-on-you-p waiting-on) :needs-you :waiting))
    ((nil) (if (member state '(:idle :gone)) :working state))
    (t :working)))

(defun report-status (agent &key issue pr kind summary waiting-on clear title)
  "Record what AGENT says it works on. ISSUE and PR are numbers, KIND one of
the *WORK-KINDS* keywords. A session's issue is also written to the branch's
git config, so a later agent on the branch inherits it. A subagent's report
also sets its state: waiting on you is a question for you."
  (with-agents-lock ()
    (when clear
      (setf (ag-issue agent) nil (ag-issue-source agent) nil (ag-pr agent) nil
            (ag-pr-source agent) nil (ag-work-kind agent) nil (ag-summary agent) nil (ag-waiting-on agent) nil))
    (when issue (setf (ag-issue agent) issue (ag-issue-source agent) :reported))
    (when pr (setf (ag-pr agent) pr (ag-pr-source agent) :reported))
    (when kind
      (setf (ag-work-kind agent) kind)
      (unless (eq kind :waiting) (setf (ag-waiting-on agent) nil)))
    (when waiting-on (setf (ag-waiting-on agent) waiting-on))
    (when summary (setf (ag-summary agent) summary))
    (when title (setf (ag-title agent) title))
    (setf (ag-reported-at agent) (unix-now))
    (cond ((subagent-p agent)
           (let ((state (subagent-report-state kind (ag-waiting-on agent) (ag-state agent))))
             (set-state agent state)
             (when (eq state :needs-you)
               (setf (ag-pending agent) (or (ag-summary agent) "Waiting for you")))))
          ((and (eq kind :waiting) (member (ag-state agent) '(:idle :done)))
           (set-state agent :waiting)))
    (add-event agent :report (format nil "~@[~(~A~) ~]~@[#~D ~]~@[PR #~D ~]~@[~A~]"
                                     kind issue pr summary)))
  (when (and issue (not (subagent-p agent)) (ag-repo agent) (ag-branch agent))
    (multiple-value-bind (out ok err)
        (capture-output (list "git" "config" (format nil "branch.~A.issue" (ag-branch agent))
                              (princ-to-string issue))
                        :directory (ag-repo agent))
      (declare (ignore out))
      (unless ok (log-message "agent-status: git config: ~A" (trim err)))))
  agent)

(defun report-to (session sub &rest report &key title summary kind &allow-other-keys)
  "Record REPORT, REPORT-STATUS's keys, for SESSION, or for its subagent
labelled SUB. A subagent's first summary titles its row unless it has a title."
  (if sub
      (let ((row (with-agents-lock () (ensure-subagent session sub))))
        (apply #'report-status row
               :title (or title (and (null (ag-title row)) (not (eq kind :done)) summary))
               report))
      (apply #'report-status session :title nil report)))

(defparameter *agent-status-usage*
  "usage: agent-status [--sub LABEL [--title TEXT]] [--issue N] [--pr N] [--kind implement|review|waiting|investigate|done] [--waiting-on WHO] [--clear] [SUMMARY...]")

(defun parse-agent-status-args (args)
  "The subagent label the agent-status ARGS name, or NIL, and the plist of
REPORT-STATUS's keys they report. Signals COMMAND-FAILED with code 2 on a
usage error."
  (let ((issue nil) (pr nil) (kind nil) (waiting-on nil) (clear nil) (sub nil) (title nil) (words '()))
    (flet ((usage (control &rest more)
             (error 'command-failed :code 2
                                    :message (format nil "~?~%~A" control more *agent-status-usage*)))
           (number-arg (option value)
             (or (parse-int (and value (string-left-trim "#" value)))
                 (error 'command-failed :code 2
                                        :message (format nil "~A needs a number" option)))))
      (flet ((text-arg (option)
               (let ((value (pop args)))
                 (if (and value (plusp (length (trim value)))) value (usage "~A needs a value" option)))))
        (loop while args
              do (let ((arg (pop args)))
                   (cond ((string= arg "--issue") (setf issue (number-arg arg (pop args))))
                         ((string= arg "--pr") (setf pr (number-arg arg (pop args))))
                         ((string= arg "--kind")
                          (let ((value (pop args)))
                            (setf kind (or (cdr (assoc value *work-kinds* :test #'equal))
                                           (usage "unknown kind: ~A" value)))))
                         ((string= arg "--waiting-on")
                          (setf waiting-on (text-arg arg)
                                kind (or kind :waiting)))
                         ((string= arg "--sub") (setf sub (text-arg arg)))
                         ((string= arg "--title") (setf title (text-arg arg)))
                         ((string= arg "--clear") (setf clear t))
                         ((uiop:string-prefix-p "--" arg) (usage "unknown option ~A" arg))
                         (t (push arg words))))))
      (when (and title (not sub)) (usage "--title needs --sub"))
      (when (and (eq kind :done) (not sub)) (usage "--kind done needs --sub"))
      (values sub
              (list :title title :issue issue :pr pr :kind kind :waiting-on waiting-on :clear clear
                    :summary (and words (format nil "~{~A~^ ~}" (nreverse words))))))))

(defcommand agent-status (&rest args)
  "Tell the agents dashboard what the calling Claude Code agent is working on.
usage: agent-status [--sub LABEL [--title TEXT]] [--issue N] [--pr N]
                    [--kind implement|review|waiting|investigate|done]
                    [--waiting-on WHO] [--clear] [SUMMARY...]

Run from within an agent (its Bash tool). --issue is remembered for the
branch (git config branch.<name>.issue). --clear forgets earlier reports.
--sub reports for a subagent of the calling session, as a row of its own
under it; --kind done ends that row. A subagent waiting on the user shows
as needing you."
  (multiple-value-bind (sub report) (parse-agent-status-args args)
    (apply #'report-to (or (calling-agent) (fail "not running under a Claude Code agent this server knows"))
           sub report)))

;;; Reading the registry

(defun state-rank (state)
  (or (position state *states*) (length *states*)))

(defun agent-sort-key (agent)
  "Urgent states first, then the most recent change."
  (list (state-rank (ag-state agent)) (- (ag-state-since agent))))

(defun sorted-agents (&optional (agents (agent-snapshots)))
  (sort (copy-list agents)
        (lambda (a b)
          (let ((ka (agent-sort-key a)) (kb (agent-sort-key b)))
            (or (< (first ka) (first kb))
                (and (= (first ka) (first kb)) (< (second ka) (second kb))))))))

(defun state-symbol (state)
  (case state
    (:needs-you "●") (:working "◐") (:done "◆") (:waiting "◌") (:idle "○") (t "×")))

(defun repo-name (agent)
  (cond ((ag-forge agent) (third (ag-forge agent)))
        ((ag-repo agent) (subseq (ag-repo agent) (1+ (or (position #\/ (ag-repo agent) :from-end t) -1))))
        ((ag-cwd agent) (abbreviate-home (ag-cwd agent)))
        (t "")))

(defun agent-where (agent)
  (format nil "~A~@[ ~A~]" (repo-name agent) (ag-branch agent)))

;;; Agents in git-worktree-status. Each live agent shows on one worktree: the
;;; one with its PR checked out, else its branch, else the one it runs in, so
;;; an agent started in the main checkout shows on the PR it works on.

(defun worktree-pr-number (wt)
  (let ((pr (and (wt-forge wt) (wt-branch wt)
                 (cache-get *pull-requests* (pr-key (wt-forge wt) (wt-branch wt))))))
    (and pr (pr-number pr))))

(defun agent-worktree (agent worktrees)
  (flet ((find-on-forge (forge test)
           (find-if (lambda (wt) (and (same-forge-key-p (wt-forge wt) forge) (funcall test wt)))
                    worktrees)))
    (or (and (ag-pr agent) (find-on-forge (agent-pr-forge agent)
                                          (lambda (wt) (eql (worktree-pr-number wt) (ag-pr agent)))))
        (and (ag-branch agent) (find-on-forge (ag-forge agent)
                                              (lambda (wt) (equal (wt-branch wt) (ag-branch agent)))))
        (and (ag-repo agent) (find (ag-repo agent) worktrees :key #'wt-path :test #'equal)))))

(defun assign-worktree-agents (worktrees)
  "Set the AGENTS of each of WORKTREES to the live agents on it, most urgent first."
  (ensure-scanner)
  (dolist (wt worktrees) (setf (wt-agents wt) '()))
  (dolist (agent (reverse (remove :gone (sorted-agents) :key #'ag-state)))
    (let ((wt (agent-worktree agent worktrees)))
      (when wt (push agent (wt-agents wt))))))

(defun worktree-agents-cell (agents)
  "The most urgent of AGENTS, by state and title, and how many more there are."
  (if agents
      (format nil "~A ~A~[~:; +~:*~D~]" (state-symbol (ag-state (first agents)))
              (one-line (agent-label (first agents)) 40) (1- (length agents)))
      ""))

(defun agent-work (agent)
  (string-right-trim " "
   (format nil "~@[~A ~]~@[#~D ~]~@[~A~]"
           (and (member (ag-work-kind agent) '(:review :investigate)) (string-downcase (ag-work-kind agent)))
           (ag-issue agent) (agent-pr-text agent))))

(defun agent-label (agent)
  "What a person would call AGENT: its session title, else what it does."
  (or (ag-title agent) (ag-summary agent) (ag-first-prompt agent) (ag-last-prompt agent)
      (ag-name agent) (subseq (ag-session-id agent) 0 8)))

(defun agent-doing (agent)
  "One line on what AGENT does or waits for."
  (one-line
   (or (ag-pending agent)
       (and (eq (ag-state agent) :waiting) (ag-waiting-on agent)
            (format nil "Waiting for ~A~@[: ~A~]" (ag-waiting-on agent) (ag-summary agent)))
       (ag-summary agent)
       (ag-title agent)
       (ag-last-prompt agent)
       "")
   100))

(defun agent-display-name (agent)
  (or (ag-name agent) (subseq (ag-session-id agent) 0 8)))

(defun find-agent-named (name)
  "The live agent called NAME, or whose session id starts with NAME."
  (let ((agents (remove :gone (agent-snapshots) :key #'ag-state)))
    (real-agent (or (find name agents :key #'ag-name :test #'equal)
                    (find-if (lambda (agent) (uiop:string-prefix-p name (ag-session-id agent))) agents)))))

(defun real-agent (agent)
  "The registry's own AGENT, for a snapshot of it."
  (and agent (find-agent (ag-session-id agent))))

(defun agent-children (agent agents)
  (remove-if-not (lambda (other) (equal (ag-parent other) (ag-session-id agent))) agents))

;;; Quiet agents: working, but with nothing new for a while

(defparameter *stall-after* 600 "Seconds a working agent may be quiet before it counts as stalled.")

(defun agent-quiet-seconds (agent &optional (now (unix-now)))
  "How long working AGENT has done nothing visible, or NIL if it isn't working."
  (and (eq (ag-state agent) :working)
       (- now (max (or (ag-active-at agent) 0) (ag-state-since agent)))))

(defun agent-stalled-p (agent &optional (now (unix-now)))
  (let ((quiet (agent-quiet-seconds agent now)))
    (and quiet (> quiet (agents-option :stall-after *stall-after*)))))

(defun agent-running-tool (agent)
  "The tool AGENT last started, while no other event followed: a long build is not a stall."
  (let ((event (first (ag-events agent))))
    (and event (eq (second event) :tool) (third event))))

;;; Money and tokens, as the usage scanner counts them

(defun format-cost (cost)
  (cond ((null cost) "")
        ((< cost 0.005) "$0")
        ((< cost 100) (format nil "$~,2F" cost))
        (t (format nil "$~D" (round cost)))))

(defun format-tokens (tokens)
  (cond ((or (null tokens) (zerop tokens)) "")
        ((< tokens 1000) (format nil "~D" tokens))
        ((< tokens 1000000) (format nil "~Dk" (round tokens 1000)))
        (t (format nil "~,1FM" (/ tokens 1000000)))))

(defun agent-cost (agent)
  (let ((usage (ag-usage agent))) (and usage (usage-total-cost usage))))

(defun agent-context (agent)
  (let ((usage (ag-usage agent))) (and usage (usage-total-context usage))))

(defun subagent-name (agent)
  "What the board calls subagent AGENT: its title, else its label."
  (or (ag-title agent) (ag-name agent)))

(defun nest-subagents (agents)
  "AGENTS in their order, each session followed by its subagents, as
(AGENT . SUBAGENT-P). Subagents whose session is not among AGENTS come last."
  (let* ((sessions (remove-if #'subagent-p agents))
         (subs (remove-if-not #'subagent-p agents))
         (nested (loop for session in sessions
                       append (cons (cons session nil)
                                    (loop for sub in subs
                                          when (equal (ag-in-session sub) (ag-session-id session))
                                            collect (cons sub t))))))
    (append nested
            (loop for sub in subs
                  unless (find sub nested :key #'car) collect (cons sub t)))))

(defun print-agents (&key parents)
  "The agents as a table; PARENTS adds who started each one."
  (let* ((now (unix-now))
         (agents (sorted-agents))
         (names (make-hash-table :test 'equal)))
    (dolist (agent agents) (setf (gethash (ag-session-id agent) names) (agent-display-name agent)))
    (if (null agents)
        (format t "No Claude Code sessions are running.~%")
        (print-table (append '("" "Agent") (and parents '("Parent"))
                             '("Where" "Work" "Doing" "Cost" "Context" "Age"))
                     (loop for (agent . sub) in (nest-subagents agents)
                           collect (append
                                    (list (state-symbol (ag-state agent))
                                          (if sub
                                              (format nil "  ↳ ~A" (one-line (subagent-name agent) 32))
                                              (agent-display-name agent)))
                                    (and parents (list (or (and (ag-parent agent) (gethash (ag-parent agent) names))
                                                           (ag-parent agent) "")))
                                    (list (if sub "" (agent-where agent))
                                          (agent-work agent)
                                          (agent-doing agent)
                                          (format-cost (agent-cost agent))
                                          (format-tokens (agent-context agent))
                                          (short-age (- now (ag-state-since agent))))))))))


(declaim (ftype function agents-ui usage-total-context view-ids))

(defparameter *agents-usage*
  "usage: agents [-i|--inbox] [-t|--tree] [-v|--view NAME] [--print-hooks]")

(defcommand agents (&rest args)
  "Show what every Claude Code agent on this machine is doing.
usage: agents [-i|--inbox] [-t|--tree] [-v|--view NAME] [--print-hooks]

Without options, print a table. --inbox browses agents by what needs you,
--tree your GitHub issues and PRs with the agents working on them, and
--view opens any view: inbox, tree, focus, stacks, issues or sessions.
Tab, Shift-Tab and the digits switch views there; press ? for every key.
--print-hooks prints the settings.json fragment that feeds the registry
from Claude Code hooks."
  (let ((mode :table))
    (flet ((usage (control &rest more)
             (error 'command-failed :code 2
                                    :message (format nil "~?~%~A" control more *agents-usage*))))
      (loop while args
            do (let ((arg (pop args)))
                 (cond ((member arg '("-i" "--inbox") :test #'string=) (setf mode :inbox))
                       ((member arg '("-t" "--tree") :test #'string=) (setf mode :tree))
                       ((member arg '("-v" "--view") :test #'string=)
                        (let ((name (or (pop args) (usage "~A needs a view name" arg))))
                          (setf mode (or (find name (view-ids) :test #'string-equal)
                                         (usage "unknown view ~A; the views are ~{~(~A~)~^, ~}"
                                                name (view-ids))))))
                       ((string= arg "--print-hooks") (setf mode :hooks))
                       (t (usage "unknown argument ~A" arg))))))
    (case mode
      (:hooks (write-string (to-json (hooks-settings))) (terpri))
      (:table (ensure-scanner) (print-agents))
      (t (ensure-scanner) (agents-ui mode)))))
