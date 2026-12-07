(in-package #:tool-server-user)

;;; agents -i / -t: two views of the agents registry on the client's terminal.
;;;
;;; The inbox lists agents by what needs you (needs you, working, done,
;;; waiting; idle and ended ones behind Tab) beside the selected agent's
;;; details: its issue and PR, what it waits on, its recent events or, with p,
;;; its live screen. The tree starts from your GitHub work instead: issues
;;; assigned to you, your PRs and review requests, grouped by repository,
;;; each with the agents on it, and flags work nobody is on. Both redraw when
;;; the registry changes; zellij does the jumping, typing and new panes.

(defparameter *board-tick-ms* 250)
(defparameter *preview-interval* 1 "Seconds between refreshes of the live screen.")
(defparameter *board-worktrees-ttl* 15 "Seconds before re-reading the local worktrees.")
(defparameter *agents-config* (merge-pathnames ".config/tool-server/agents.sexp" (user-homedir-pathname)))

(defparameter *inbox-groups*
  '((:needs-you "NEEDS YOU") (:working "WORKING") (:done "DONE") (:waiting "WAITING")
    (:idle "IDLE") (:gone "ENDED")))

(defparameter *state-colors*
  '((:needs-you . "1;33") (:working . "36") (:done . "32") (:waiting . "35") (:idle . "2") (:gone . "2")))

(defparameter *inbox-help*
  '("j k ↑ ↓  PgUp PgDn ^B ^F  Home End    move"
    "enter        jump to the agent's zellij pane and leave;  g  jump and stay"
    "r            reply: type a line into the agent's pane"
    "             (a subagent's pane is its session's; the reply names the subagent)"
    "a  n         allow or deny the permission the agent asks for (Enter or Esc in its pane)"
    "x            dismiss: hide until the agent changes state"
    "o  i         open the agent's PR or issue in the browser"
    "p            show the agent's live screen instead of its recent events"
    "tab          show idle and ended agents too"
    "t            switch to the work tree"
    "/            filter as you type; enter keeps it, esc drops it"
    "q  esc  ^C   leave"
    ""
    "Press any key to return."))

(defparameter *tree-help*
  '("j k ↑ ↓  PgUp PgDn ^B ^F  Home End    move"
    "enter        jump to the item's agent and leave, or open the item on GitHub;"
    "             on a repository, fold or unfold it"
    "g            jump to the agent and stay"
    "o            open the item on GitHub"
    "s            start a new agent on the item, in its worktree, in a new zellij pane"
    "z            fold or unfold the repository"
    "O            sort by GitHub's order, PR number, issue number, title or author"
    "R            fetch your issues, PRs and review requests from GitHub again"
    "t  tab       switch to the inbox"
    "/            filter as you type; enter keeps it, esc drops it"
    "q  esc  ^C   leave"
    ""
    "Press any key to return."))

(defrecord (board (:conc-name bd-))
  terminal (view :inbox) all cursor (top 0)
  (filter "") editing help message
  reply                 ; the line being typed as a reply, or NIL
  preview preview-lines (preview-at 0) preview-for
  (folded '()) last-screen
  order                 ; the work tree's sort: NIL or a key of *TREE-ORDERS*
  (agents '()) (generation -1)
  (worktrees (make-hash-table :test 'equal)) ; forge key or repo dir -> ((BRANCH . PATH) ...)
  (worktrees-at 0) worktrees-loading
  chosen closed)

;;; A row of the work tree: an issue, a PR or an agent's branch, with the
;;; agents on it. LAST marks the last row of its repository.
(defrecord trow key kind forge number title url pr agents worktree branch last)

;;; Drawing helpers

(defun board-spinner ()
  (char *spinner* (mod (floor (get-internal-real-time) (floor internal-time-units-per-second 10))
                       (length *spinner*))))

(defun state-color (state) (cdr (assoc state *state-colors*)))

(defun state-mark (state)
  (if (eq state :working) (string (board-spinner)) (state-symbol state)))

(defun wrap-text (text width &optional (max-lines 100))
  "TEXT broken into lines of at most WIDTH columns, at most MAX-LINES of them."
  (let ((result '()))
    (dolist (paragraph (uiop:split-string (or text "") :separator '(#\Newline)))
      (let ((line ""))
        (dolist (word (remove "" (uiop:split-string paragraph :separator '(#\Space #\Tab)) :test #'string=))
          (loop while (> (display-width word) width)
                do (unless (string= line "") (push line result) (setf line ""))
                   (push (subseq word 0 width) result)
                   (setf word (subseq word width)))
          (cond ((string= line "") (setf line word))
                ((<= (+ (display-width line) 1 (display-width word)) width)
                 (setf line (concatenate 'string line " " word)))
                (t (push line result) (setf line word))))
        (push line result)))
    (let ((lines (nreverse result)))
      (loop while (and lines (string= (car (last lines)) "")) do (setf lines (butlast lines)))
      (if (> (length lines) max-lines)
          (append (subseq lines 0 (1- max-lines)) (list "…"))
          lines))))

(defun clock (unix-time)
  (multiple-value-bind (s minute hour)
      (decode-universal-time (+ unix-time #.(encode-universal-time 0 0 0 1 1 1970 0)))
    (declare (ignore s))
    (format nil "~2,'0D:~2,'0D" hour minute)))

(defun clip-spans (spans width)
  "SPANS cut or padded to exactly WIDTH columns, still as spans, for nesting
in a line that FIT-SPANS-TO-WIDTH draws."
  (let ((used 0) (out '()))
    (loop for (text . sgr) in spans
          while (< used width)
          do (push (cons (with-output-to-string (piece)
                           (loop for char across text
                                 for w = (display-width (string char))
                                 while (<= (+ used w) width)
                                 do (write-char char piece) (incf used w)))
                         sgr)
                   out))
    (when (< used width)
      (push (cons (make-string (- width used) :initial-element #\Space) nil) out))
    (nreverse out)))

(defun spans-width (spans)
  (reduce #'+ spans :key (lambda (span) (display-width (car span)))))

(defun right-aligned (left right width)
  "LEFT spans and RIGHT spans with the gap between them filled to WIDTH."
  (append left (list (cons (make-string (max 1 (- width (spans-width left) (spans-width right)))
                                        :initial-element #\Space)
                           nil))
          right))

(defun matches-filter-p (board &rest texts)
  (let ((filter (bd-filter board)))
    (or (string= filter "")
        (some (lambda (text) (and text (search filter text :test #'char-equal))) texts))))

;;; Inbox

(defun hidden-in-inbox-p (board agent)
  (and (not (bd-all board))
       (or (member (ag-state agent) '(:idle :gone))
           (eql (ag-dismissed agent) (ag-state-since agent)))))

(defun inbox-rows (board)
  "((:header STATE LABEL COUNT) | (:agent AGENT PREFIX) ...) for the inbox.
A subagent follows its session when both are in the group, with PREFIX \"↳ \";
else PREFIX also names the session."
  (let* ((all (bd-agents board))
         (agents (remove-if (lambda (agent)
                              (let ((parent (agent-parent agent all)))
                                (or (hidden-in-inbox-p board agent)
                                    (not (matches-filter-p board (ag-name agent) (agent-label agent) (agent-where agent)
                                                           (agent-work agent) (agent-doing agent)
                                                           (and parent (ag-name parent)))))))
                            (sorted-agents all))))
    (loop for (state label) in *inbox-groups*
          for members = (remove state agents :key #'ag-state :test-not #'eq)
          when members
            append (cons (list :header state label (length members))
                         (loop for (agent . sub) in (nest-subagents members)
                               collect (list :agent agent
                                             (cond ((not sub) nil)
                                                   ((find (ag-parent agent) members :key #'ag-session-id :test #'equal)
                                                    "↳ ")
                                                   (t (format nil "↳ ~A: " (let ((parent (agent-parent agent all)))
                                                                              (if parent (ag-name parent) "ended")))))))))))

(defun row-key (row)
  (case (first row)
    (:agent (ag-session-id (second row)))
    (:item (trow-key (second row)))
    (:repo (list :repo (second row)))
    (t nil)))

(defun selectable-p (board row)
  (if (eq (bd-view board) :inbox) (eq (first row) :agent) (member (first row) '(:item :repo))))

(defun cursor-index (board rows)
  "Index of the cursor row in ROWS, keeping it on the same thing as rows move."
  (or (position (bd-cursor board) rows :key #'row-key :test #'equal)
      (position-if (lambda (row) (selectable-p board row)) rows)))

(defun selected-row (board rows)
  (let ((index (cursor-index board rows)))
    (and index (nth index rows))))

(defun selected-agent (board rows)
  "The agent under the cursor: the inbox row's, or the tree item's first."
  (let ((row (selected-row board rows)))
    (case (first row)
      (:agent (second row))
      (:item (first (trow-agents (second row)))))))

(defun inbox-list-line (agent width selected now &optional prefix)
  (let* ((age (short-age (- now (ag-state-since agent))))
         (tag (case (ag-state agent)
                (:needs-you (if (and (ag-pending agent) (uiop:string-prefix-p "Permission" (ag-pending agent)))
                                "permission" "question"))
                (:waiting (and (ag-waiting-on agent) (one-line (ag-waiting-on agent) 12)))
                (t nil)))
         (right (format nil "~@[~A ~]~A " tag age))
         (room (max 1 (- width 4 (display-width right) (display-width (or prefix ""))))))
    (fit-spans-to-width
     (right-aligned (list (cons (if selected "▶" " ") nil)
                          (cons (state-mark (ag-state agent)) (state-color (ag-state agent)))
                          (cons (format nil " ~@[~A~]" prefix) "2")
                          (cons (fit-to-width (one-line (agent-label agent) room) room)
                                (and selected "1")))
                    (list (cons right "2"))
                    width)
     width (and selected "7"))))

(defun agent-detail-lines (board agent width height now)
  "Span lists describing AGENT, at most HEIGHT of them."
  (let ((lines '())
        (forge (ag-forge agent))
        (pane (pane-agent board agent)))
    (labels ((add (&rest spans) (push spans lines))
             (blank () (add (cons "" nil)))
             (wrapped (text sgr &optional (max 6) (indent ""))
               (dolist (line (wrap-text text (- width (length indent)) max))
                 (add (cons (concatenate 'string indent line) sgr)))))
      ;; Who and where
      (add (cons (state-symbol (ag-state agent)) (state-color (ag-state agent)))
           (cons (format nil " ~A" (one-line (agent-label agent) (- width 2))) "1"))
      (add (cons (format nil "~:[~*~;subagent~@[ ~A~] ~]~A~@[ of ~A~] · ~:[no zellij pane~*~;~:*~A · pane ~A~]~@[ · up ~A~]"
                         (subagent-p agent) (ag-agent-type agent)
                         (or (ag-name agent) (ag-session-id agent))
                         (and (subagent-p agent) (if pane (ag-name pane) "an ended session"))
                         (and pane (ag-zellij-session pane)) (and pane (ag-zellij-pane pane))
                         (and (ag-started agent) (human-age (- now (ag-started agent)))))
                 "2"))
      (add (cons (format nil "~A~@[ · ~A~]" (or (and (ag-repo agent) (abbreviate-home (ag-repo agent)))
                                                (and (ag-cwd agent) (abbreviate-home (ag-cwd agent)))
                                                "")
                         (ag-branch agent))
                 "2"))
      (blank)
      ;; The work
      (when (ag-issue agent)
        (add (cons (format nil "#~D" (ag-issue agent)) "1")
             (cons (format nil " ~A" (or (issue-title forge (ag-issue agent)) "")) nil)
             (cons (case (ag-issue-source agent)
                     (:pr "  (fixed by the PR)") (:linked "  (linked branch)")
                     (:prompt "  (from the first prompt)") (:branch "  (recorded for the branch)")
                     (t ""))
                   "2")))
      (when (ag-pr agent)
        (let ((pr (pr-details forge (ag-pr agent))))
          (add (cons (format nil "PR #~D" (ag-pr agent)) "1")
               (cons (format nil "~@[ ~A~]" (and pr (pr-info-title pr))) nil)
               (cons (case (ag-pr-source agent)
                       (:session "  (linked in the session)") (:prompt "  (from the first prompt)")
                       (t ""))
                     "2"))
          (when pr
            (let ((checks (checks-text pr)))
              (add (cons "  " nil)
                   (cons (or checks "") (cond ((equal checks "✓ ci") "32") ((equal checks "✗ ci") "31") (t "2")))
                   (cons (format nil "~:[~;  ~]~A" checks (review-text pr)) nil)
                   (cons (if (eq (ag-work-kind agent) :review)
                             (format nil "  by ~A" (pr-info-author pr)) "")
                         "2"))))))
      (when (or (ag-summary agent) (ag-work-kind agent))
        (add (cons "Reported: " "2")
             (cons (format nil "~@[~(~A~)~]~:[~; · ~]~@[~A~]" (ag-work-kind agent)
                           (and (ag-work-kind agent) (ag-summary agent)) (ag-summary agent))
                   nil)
             (cons (if (ag-reported-at agent) (format nil "  ~A ago" (short-age (- now (ag-reported-at agent)))) "")
                   "2")))
      (blank)
      ;; What it waits for
      (case (ag-state agent)
        (:needs-you
         (add (cons "● Needs you" "1;33")
              (cons (cond ((subagent-p agent)
                           (format nil "   r reply · enter jump, in ~A's pane" (if pane (ag-name pane) "its session")))
                          ((and (ag-pending agent) (uiop:string-prefix-p "Permission" (ag-pending agent)))
                           "   a allow · n deny · r reply")
                          (t "   r reply · enter jump"))
                    "2"))
         (wrapped (or (ag-pending agent) "") nil 6 "  ")
         (when (and (ag-last-message agent) (not (uiop:string-prefix-p "Permission" (or (ag-pending agent) ""))))
           (wrapped (ag-last-message agent) "2" 6 "  "))
         (blank))
        (:waiting
         (add (cons (format nil "◌ Waiting~@[ for ~A~]" (ag-waiting-on agent)) "35"))
         (blank))
        (:done
         (when (ag-last-message agent)
           (add (cons "◆ Turn finished" "32"))
           (wrapped (ag-last-message agent) nil 8 "  ")
           (blank))))
      (when (and (not (member (ag-state agent) '(:needs-you :done))) (ag-last-prompt agent))
        (add (cons "Last prompt: " "2"))
        (wrapped (ag-last-prompt agent) nil 3 "  ")
        (blank))
      ;; Activity
      (let ((room (- height (length lines) 1)))
        (when (plusp room)
          (if (and (bd-preview board) (equal (bd-preview-for board) (ag-session-id agent)))
              (let* ((screen (remove "" (bd-preview-lines board) :test #'string=))
                     (tail (last screen room)))
                (add (cons (if (and pane (agent-placed-p pane)) "live screen" "live screen: no zellij pane") "2"))
                (dolist (line tail) (add (cons line nil))))
              (progn
                (add (cons "recent" "2"))
                (loop for (time kind text) in (ag-events agent)
                      repeat room
                      do (add (cons (format nil "~A " (clock time)) "2")
                              (cons (format nil "~(~10A~) " kind)
                                    (case kind
                                      ((:permission :attention) "33") (:failed "31") (:done "32")
                                      (:report "35") (t "2")))
                              (cons text nil))))))))
    (let ((all (nreverse lines)))
      (subseq all 0 (min height (length all))))))

(defun inbox-title (board)
  (let* ((agents (remove :gone (bd-agents board) :key #'ag-state))
         (count (lambda (state) (count state agents :key #'ag-state))))
    (format nil " agents · inbox~:[~; (all)~]   ~D live~[~:; + ~:*~D subagents~] · ~D need you · ~D working · ~D done · ~D waiting · ~D idle~:[ (Tab)~;~]"
            (bd-all board) (count-if-not #'subagent-p agents) (count-if #'subagent-p agents)
            (funcall count :needs-you) (funcall count :working)
            (funcall count :done) (funcall count :waiting) (funcall count :idle) (bd-all board))))

(defun draw-inbox (board rows cols height now)
  "Body lines of the inbox: the list and the selected agent's details."
  (let* ((list-width (max 24 (min 40 (floor cols 3))))
         (detail-width (max 10 (- cols list-width 3)))
         (index (cursor-index board rows))
         (agent (selected-agent board rows))
         (detail (if agent
                     (agent-detail-lines board agent detail-width height now)
                     (list (list (cons (if (bd-agents board)
                                           "Nothing needs you. Tab shows idle agents."
                                           "No Claude Code sessions are running.")
                                       "2")))))
         (lines '()))
    (when index
      (setf (bd-top board) (max 0 (min (bd-top board) index) (- index height -1))))
    (loop for row from 0 below height
          for i = (+ (bd-top board) row)
          for item = (nth i rows)
          for left = (cond ((null item) (make-string list-width :initial-element #\Space))
                           ((eq (first item) :header)
                            (fit-spans-to-width (list (cons (format nil " ~A" (third item)) "1")
                                                      (cons (format nil " ~D" (fourth item)) "2"))
                                                list-width))
                           (t (inbox-list-line (second item) list-width (eql i index) now (third item))))
          for right = (fit-spans-to-width (or (nth row detail) (list (cons "" nil))) detail-width)
          do (push (format nil "~A ~C[2m│~C[0m ~A" left #\Esc #\Esc right) lines))
    (nreverse lines)))

;;; Work tree

(defun read-agents-config ()
  "The plist in ~/.config/tool-server/agents.sexp, or NIL."
  (ignore-errors
   (with-open-file (in *agents-config* :if-does-not-exist nil)
     (when in
       (let ((*read-eval* nil)
             (*package* (find-package '#:keyword)))
         (read in nil nil))))))

(defun config-repo-dirs ()
  (loop for dir in (getf (read-agents-config) :repos)
        when (stringp dir)
          collect (if (uiop:string-prefix-p "~/" dir)
                      (join (string-right-trim "/" (uiop:native-namestring (user-homedir-pathname)))
                            (subseq dir 2))
                      dir)))

(defun board-repo-dirs (board)
  (remove-duplicates (append (remove nil (mapcar #'ag-repo (bd-agents board))) (config-repo-dirs))
                     :test #'equal))

(defun refresh-board-worktrees (board)
  "Re-read, in the background, which branches the known repositories have
checked out where. The board shows what it last read meanwhile."
  (when (and (not (bd-worktrees-loading board))
             (> (- (unix-now) (bd-worktrees-at board)) *board-worktrees-ttl*))
    (setf (bd-worktrees-loading board) t)
    (let ((dirs (board-repo-dirs board)))
      (run-in-background
       "agents worktrees"
       (lambda ()
         (unwind-protect
              (let ((table (make-hash-table :test 'equal)))
                (dolist (dir dirs)
                  (let ((repo (ignore-errors (load-repo dir))))
                    (when repo
                      (let ((key (let ((wt (first (repo-worktrees repo))))
                                   (if (and wt (wt-forge wt)) (forge-key (wt-forge wt)) (repo-dir repo)))))
                        (setf (gethash key table)
                              (loop for wt in (repo-worktrees repo)
                                    when (wt-branch wt) collect (cons (wt-branch wt) (wt-path wt))))))))
                (setf (bd-worktrees board) table))
           (setf (bd-worktrees-at board) (unix-now)
                 (bd-worktrees-loading board) nil)
           (bump-generation)))))))

(defun worktree-for (board forge branches)
  "Path of a local worktree of FORGE with one of BRANCHES checked out."
  (let ((checked-out (and forge (gethash (forge-key forge) (bd-worktrees board)))))
    (loop for branch in branches
          for found = (and branch (cdr (assoc branch checked-out :test #'equal)))
          when found return found)))

(defun tree-hosts (board)
  (remove-duplicates
   (remove-if-not #'gh-host-p
                  (remove nil (mapcar (lambda (agent) (first (ag-forge agent))) (bd-agents board))))
   :test #'equal))

(defun same-forge-p (agent forge)
  (and (ag-forge agent) forge (equal (forge-key (ag-forge agent)) (forge-key forge))))

(defun tree-groups (board)
  "((LABEL FOLD-KEY TROW ...) ...): your work items by repository, with agents."
  (let ((agents (remove-if (lambda (agent) (or (eq (ag-state agent) :gone) (subagent-p agent)))
                           (bd-agents board)))
        (claimed '())
        (groups (make-hash-table :test 'equal))
        (order '()))
    (labels ((group (key label)
               (or (gethash key groups)
                   (progn (push key order)
                          (setf (gethash key groups) (list label)))))
             (add (key label row)
               (group key label)
               (push row (cdr (gethash key groups))))
             (agents-on (forge test)
               (let ((found (remove-if-not (lambda (agent) (and (same-forge-p agent forge)
                                                                (funcall test agent)))
                                           agents)))
                 (setf claimed (union claimed found))
                 (sorted-agents found))))
      (dolist (host (tree-hosts board))
        (let ((items (cache-get *work-items* host)))
          (when items
            (let ((used-prs '()))
              (dolist (issue (work-items-issues items))
                (let* ((forge (issue-info-forge issue))
                       (number (issue-info-number issue))
                       (branches (issue-info-linked-branches issue))
                       (pr (find-if (lambda (pr)
                                      (and (equal (forge-key (pr-info-forge pr)) (forge-key forge))
                                           (or (assoc number (pr-info-closing pr))
                                               (member (pr-info-head-ref pr) branches :test #'equal))))
                                    (work-items-authored items))))
                  (when pr (push pr used-prs))
                  (let ((branches (if pr (cons (pr-info-head-ref pr) branches) branches)))
                    (add (forge-key forge) (format nil "~A/~A" (second forge) (third forge))
                         (make-trow :key (list :issue (forge-key forge) number) :kind :issue :forge forge
                                    :number number :title (issue-info-title issue) :url (issue-info-url issue)
                                    :pr pr :branch (first branches)
                                    :worktree (worktree-for board forge branches)
                                    :agents (agents-on forge
                                                       (lambda (agent)
                                                         (or (eql (ag-issue agent) number)
                                                             (member (ag-branch agent) branches :test #'equal)
                                                             (and pr (eql (ag-pr agent) (pr-info-number pr)))))))))))
              (dolist (pr (append (set-difference (work-items-authored items) used-prs)
                                  (work-items-reviewing items)))
                (let* ((forge (pr-info-forge pr))
                       (review (member pr (work-items-reviewing items))))
                  (add (forge-key forge) (format nil "~A/~A" (second forge) (third forge))
                       (make-trow :key (list :pr (forge-key forge) (pr-info-number pr))
                                  :kind (if review :review :pr) :forge forge
                                  :number (pr-info-number pr) :url (pr-info-url pr) :pr pr
                                  :title (if review
                                             (format nil "~A: ~A" (pr-info-author pr) (pr-info-title pr))
                                             (pr-info-title pr))
                                  :branch (pr-info-head-ref pr)
                                  :worktree (worktree-for board forge (list (pr-info-head-ref pr)))
                                  :agents (agents-on forge
                                                     (lambda (agent)
                                                       (or (eql (ag-pr agent) (pr-info-number pr))
                                                           (equal (ag-branch agent) (pr-info-head-ref pr)))))))))))))
      ;; Agents on no work item of yours: their PR, else their issue, else their
      ;; branch is the item. Agents on the same PR or issue share its row.
      (let ((rows (make-hash-table :test 'equal)))
        (dolist (agent (sorted-agents (set-difference agents claimed)))
          (let* ((forge (ag-forge agent))
                 (key (if forge (forge-key forge) (or (ag-repo agent) (ag-cwd agent) "")))
                 (label (if forge (format nil "~A/~A" (second forge) (third forge)) (repo-name agent)))
                 (pr (and forge (ag-pr agent) (pr-details forge (ag-pr agent))))
                 (item (cond ((and forge (ag-pr agent)) (list :pr key (ag-pr agent)))
                             ((and forge (ag-issue agent)) (list :issue key (ag-issue agent)))))
                 (shared (and item (gethash item rows))))
            (if shared
                (setf (trow-agents shared) (append (trow-agents shared) (list agent)))
                (let ((row (case (first item)
                             (:pr
                              (make-trow :key item :kind :pr :forge forge :number (ag-pr agent)
                                         :url (forge-url forge :pr (ag-pr agent)) :pr pr
                                         :title (cond ((null pr) (agent-label agent))
                                                      ((eq (ag-work-kind agent) :review)
                                                       (format nil "~A: ~A" (pr-info-author pr) (pr-info-title pr)))
                                                      (t (pr-info-title pr)))
                                         :branch (if pr (pr-info-head-ref pr) (ag-branch agent))
                                         :worktree (and pr (worktree-for board forge (list (pr-info-head-ref pr))))
                                         :agents (list agent)))
                             (:issue
                              (make-trow :key item :kind :issue :forge forge :number (ag-issue agent)
                                         :url (forge-url forge :issue (ag-issue agent))
                                         :title (or (issue-title forge (ag-issue agent)) (agent-label agent))
                                         :branch (ag-branch agent) :agents (list agent)))
                             (t
                              (make-trow :key (list :agent (ag-session-id agent)) :kind :branch :forge forge
                                         :title (agent-label agent)
                                         :branch (ag-branch agent) :worktree (ag-repo agent)
                                         :agents (list agent))))))
                  (when item (setf (gethash item rows) row))
                  (add key label row)))))))
    (loop for key in (nreverse order)
          for (label . rows) = (gethash key groups)
          collect (list* label key (nreverse rows)))))

(defparameter *tree-orders*
  '((nil "GitHub's order") (:pr "PR number") (:issue "issue number") (:title "title") (:author "author"))
  "The work tree's sorts, in the order O steps through them.")

(defun tree-sort-key (order row)
  "ROW's key for ORDER, or NIL when it has none. Numbers sort newest first."
  (let ((pr (trow-pr row))
        (kind (trow-kind row)))
    (ecase order
      (:pr (cond (pr (pr-info-number pr))
                 ((member kind '(:pr :review)) (trow-number row))))
      (:issue (cond ((eq kind :issue) (trow-number row))
                    ((and pr (pr-info-closing pr)) (car (first (pr-info-closing pr))))
                    (t (some #'ag-issue (trow-agents row)))))
      (:title (if (and pr (member kind '(:pr :review))) (pr-info-title pr) (trow-title row)))
      (:author (and pr (pr-info-author pr))))))

(defun sort-tree-rows (order rows)
  "ROWS sorted by ORDER, rows without a key last; as they are for NIL."
  (flet ((before-p (a b)
           (cond ((null a) nil)
                 ((null b) t)
                 ((numberp a) (> a b))
                 (t (string-lessp a b)))))
    (if (null order)
        rows
        (stable-sort (copy-list rows)
                     (lambda (x y)
                       (let ((a (tree-sort-key order x))
                             (b (tree-sort-key order y)))
                         (if (and (eq order :author) (equalp a b))
                             (before-p (tree-sort-key :pr x) (tree-sort-key :pr y))
                             (before-p a b))))))))

(defun tree-rows (board)
  "((:repo KEY LABEL COUNT) | (:item TROW) ...) for the tree, filtered, sorted and folded."
  (loop for (label key . items) in (tree-groups board)
        for shown = (sort-tree-rows
                     (bd-order board)
                     (remove-if-not (lambda (row)
                                      (matches-filter-p board label (trow-title row) (trow-branch row)
                                                        (and (trow-number row) (format nil "#~D" (trow-number row)))
                                                        (and (trow-pr row) (pr-info-author (trow-pr row)))
                                                        (format nil "~{~A~^ ~}" (mapcar #'ag-name (trow-agents row)))))
                                    items))
        when shown
          append (progn
                   (setf (trow-last (car (last shown))) t)
                   (cons (list :repo key label (length shown))
                         (unless (member key (bd-folded board) :test #'equal)
                           (mapcar (lambda (row) (list :item row)) shown))))))

(defun tree-ref (row)
  (case (trow-kind row)
    (:issue (format nil "#~D" (trow-number row)))
    ((:pr :review) (format nil "PR #~D" (trow-number row)))
    (t (format nil "⎇ ~A" (or (trow-branch row) "?")))))

(defun tree-status-spans (row)
  (let ((pr (trow-pr row)))
    (cond ((eq (trow-kind row) :review)
           (list (cons "your review requested" "35")
                 (cons (if (trow-worktree row) " · worktree" "") "2")))
          (pr
           (let ((checks (checks-text pr)))
             (list (cons (format nil "~:[~;PR #~D ~]" (eq (trow-kind row) :issue) (pr-info-number pr)) nil)
                   (cons (or checks "") (cond ((equal checks "✓ ci") "32") ((equal checks "✗ ci") "31") (t "2")))
                   (cons (format nil " ~A" (review-text pr)) "2"))))
          ((eq (trow-kind row) :branch) (list (cons "no PR" "2")))
          ((trow-worktree row) (list (cons "worktree, no PR" "2")))
          (t (list (cons "no PR yet" "2"))))))

(defun tree-agent-spans (row)
  (let ((agents (trow-agents row)))
    (cond (agents
           (let ((agent (first agents)))
             (list (cons (state-mark (ag-state agent)) (state-color (ag-state agent)))
                   (cons (format nil " ~A" (or (ag-name agent) "agent")) nil)
                   (cons (case (ag-state agent)
                           (:needs-you " needs you") (:waiting " waiting") (:done " done")
                           (t (if (eq (ag-work-kind agent) :review) " reviewing" "")))
                         (state-color (ag-state agent)))
                   (cons (if (rest agents) (format nil " +~D" (length (rest agents))) "") "2"))))
          ((eq (trow-kind row) :branch) (list (cons "" nil)))
          (t (list (cons "! no agent" "33"))))))

(defun draw-tree (board rows cols height)
  (let* ((index (cursor-index board rows))
         (ref-width 12)
         (status-width (min 34 (max 18 (floor cols 4))))
         (agent-width (min 34 (max 16 (floor cols 4))))
         (title-width (max 10 (- cols ref-width status-width agent-width 9)))
         (lines '()))
    (when index
      (setf (bd-top board) (max 0 (min (bd-top board) index) (- index height -1))))
    (loop for row from 0 below height
          for i = (+ (bd-top board) row)
          for item = (nth i rows)
          for selected = (eql i index)
          do (push
              (cond ((null item) "")
                    ((eq (first item) :repo)
                     (fit-spans-to-width
                      (list (cons (if selected "▶" " ") nil)
                            (cons (if (member (second item) (bd-folded board) :test #'equal) "▸ " "▾ ") "2")
                            (cons (third item) "1")
                            (cons (format nil "  ~D" (fourth item)) "2"))
                      cols (and selected "7")))
                    (t
                     (let ((trow (second item)))
                       (fit-spans-to-width
                        (append (list (cons (if selected "▶ " "  ") nil)
                                      (cons (if (trow-last trow) "└─ " "├─ ") "2"))
                                (list (cons (fit-to-width (tree-ref trow) ref-width) "1")
                                      (cons " " nil)
                                      (cons (fit-to-width (one-line (trow-title trow) 300) title-width) nil)
                                      (cons "  " nil))
                                (clip-spans (tree-status-spans trow) status-width)
                                (list (cons "  " nil))
                                (tree-agent-spans trow))
                        cols (and selected "7")))))
              lines))
    (nreverse lines)))

(defun tree-title (board)
  (let* ((hosts (tree-hosts board))
         (items (remove nil (mapcar (lambda (host) (cache-get *work-items* host)) hosts)))
         (errors (remove nil (mapcar #'work-items-error items))))
    (format nil " agents · work tree~@[ · by ~A~]   ~:[~;loading GitHub… ~]~@[~A~]~:[~;  · no GitHub repositories among the agents~]"
            (and (bd-order board) (second (assoc (bd-order board) *tree-orders*)))
            (< (length items) (length hosts)) (first errors) (null hosts))))

;;; Screen

(defun board-rows (board)
  (if (eq (bd-view board) :inbox) (inbox-rows board) (tree-rows board)))

(defun board-status (board rows)
  (let ((agent (selected-agent board rows)))
    (cond ((bd-editing board) (format nil " filter: ~A▏  (enter keep, esc drop)" (bd-filter board)))
          ((bd-reply board)
           (format nil " reply to ~A: ~A▏  (enter send, esc cancel)"
                   (and agent (ag-name agent)) (bd-reply board)))
          ((bd-message board) (format nil " ~A" (bd-message board)))
          ((eq (bd-view board) :inbox)
           (format nil "~@[ filter: ~A  ·~] enter jump  r reply  a/n allow/deny  x dismiss  o/i open  p screen  tab all  t tree  ? help  q quit"
                   (and (plusp (length (bd-filter board))) (bd-filter board))))
          (t
           (format nil "~@[ filter: ~A  ·~] enter jump/open  s start agent  o open  O sort  z fold  R refresh  t inbox  ? help  q quit"
                   (and (plusp (length (bd-filter board))) (bd-filter board)))))))

(defun board-draw (board rows)
  (multiple-value-bind (height cols) (terminal-size (bd-terminal board))
    (let* ((now (unix-now))
           (esc (string #\Esc))
           (body-height (max 1 (- height 2)))
           (body (cond ((bd-help board)
                        (mapcar (lambda (text) (fit-to-width (concatenate 'string "  " text) cols))
                                (cons "" (if (eq (bd-view board) :inbox) *inbox-help* *tree-help*))))
                       ((eq (bd-view board) :inbox) (draw-inbox board rows cols body-height now))
                       (t (draw-tree board rows cols body-height)))))
      (with-output-to-string (out)
        (format out "~A[1;1H~A[1m~A~A[0m" esc esc
                (fit-to-width (if (eq (bd-view board) :inbox) (inbox-title board) (tree-title board)) cols)
                esc)
        (loop for row from 2 below height
              for line = (nth (- row 2) body)
              do (format out "~A[~D;1H~A~A[K" esc row (or line "") esc))
        (format out "~A[~D;1H~A[7m~A~A[0m" esc height esc (fit-to-width (board-status board rows) cols) esc)))))

(defun board-render (board rows)
  (let ((screen (board-draw board rows)))
    (unless (equal screen (bd-last-screen board))
      (setf (bd-last-screen board) screen)
      (terminal-write (bd-terminal board) screen)
      (terminal-flush (bd-terminal board)))))

;;; Acting

(defun real-agent (agent)
  (and agent (find-agent (ag-session-id agent))))

(defun mark-seen (agent)
  "Dismiss AGENT's finished turn once the user has gone to look at it."
  (let ((real (real-agent agent)))
    (when (and real (eq (ag-state real) :done))
      (with-agents-lock () (setf (ag-dismissed real) (ag-state-since real))))))

(defun pane-agent (board agent)
  "The agent whose zellij pane AGENT shows in: its session, for a subagent."
  (if (subagent-p agent) (agent-parent agent (bd-agents board)) agent))

(defun board-jump (board agent leave)
  (let* ((pane (and agent (pane-agent board agent)))
         (failure (cond ((null agent) "No agent here")
                        ((null pane) "Its session has ended")
                        (t (jump-to-agent pane)))))
    (if failure
        (setf (bd-message board) failure)
        (progn (mark-seen agent)
               (if leave
                   (setf (bd-chosen board) (ag-name pane))
                   (setf (bd-message board) (format nil "Jumped to ~A" (ag-name pane))))))
    (and leave (null failure))))

(defun permission-pending-p (agent)
  (and agent (eq (ag-state agent) :needs-you)
       (uiop:string-prefix-p "Permission" (or (ag-pending agent) ""))))

(defun board-answer (board agent allow)
  (cond ((not (and agent (eq (ag-state agent) :needs-you)))
         (setf (bd-message board) "This agent is not asking for anything"))
        ((subagent-p agent)
         (setf (bd-message board) "A subagent asks a question: reply with r"))
        (t
         (let ((failure (send-keys-to-agent agent (if allow "Enter" "Esc"))))
           (setf (bd-message board)
                 (or failure (format nil "~:[Denied~;Allowed~] ~A" allow (ag-name agent))))))))

(defun start-agent-on (board row)
  (let ((dir (and row (trow-worktree row))))
    (cond ((null row) (setf (bd-message board) "No item here"))
          ((trow-agents row)
           (setf (bd-message board) (format nil "~A already works on this" (ag-name (first (trow-agents row))))))
          ((null dir)
           (setf (bd-message board)
                 (format nil "No local worktree has ~:[this item's branch~;~:*~A~]; create one (grit w, gh issue develop) first"
                         (trow-branch row))))
          (t
           (let ((prompt (case (trow-kind row)
                           (:issue (format nil "Work on issue ~A: ~A" (trow-url row) (trow-title row)))
                           (:review (format nil "Review pull request ~A: ~A" (trow-url row) (trow-title row)))
                           (t (format nil "Continue on pull request ~A: ~A" (trow-url row) (trow-title row))))))
             (setf (bd-message board)
                   (or (start-agent-pane dir (tree-ref row) prompt)
                       (format nil "Started an agent on ~A in ~A" (tree-ref row) (abbreviate-home dir)))))))))

(defun board-move (board rows delta)
  "Move the cursor DELTA selectable rows."
  (let* ((selectable (remove-if-not (lambda (row) (selectable-p board row)) rows))
         (current (or (position (bd-cursor board) selectable :key #'row-key :test #'equal) 0))
         (target (max 0 (min (1- (length selectable)) (+ current delta)))))
    (when selectable
      (setf (bd-cursor board) (row-key (nth target selectable))))))

(defun line-edit (string key)
  "STRING after KEY; NIL for keys line editing ignores."
  (cond ((eq key :backspace) (subseq string 0 (max 0 (1- (length string)))))
        ((eql key (code-char 21)) "")   ; ^U
        ((and (characterp key) (graphic-char-p key)) (concatenate 'string string (string key)))))

(defun repo-key-of (rows row)
  "Fold key of the repository ROW belongs to in the tree ROWS."
  (let ((key nil))
    (dolist (r rows)
      (when (eq (first r) :repo) (setf key (second r)))
      (when (eq r row) (return key)))))

(defun toggle-fold (board key)
  (setf (bd-folded board) (if (member key (bd-folded board) :test #'equal)
                              (remove key (bd-folded board) :test #'equal)
                              (cons key (bd-folded board)))))

(defun board-key (board key rows)
  "Act on KEY; return true to leave."
  (let* ((row (selected-row board rows))
         (agent (selected-agent board rows))
         (page (max 1 (- (terminal-size (bd-terminal board)) 4)))
         (inbox (eq (bd-view board) :inbox)))
    (setf (bd-message board) nil)
    (case key
      ((:up #\k #.(code-char 16)) (board-move board rows -1) nil)
      ((:down #\j #.(code-char 14)) (board-move board rows 1) nil)
      ((:page-up #.(code-char 2)) (board-move board rows (- page)) nil)
      ((:page-down #.(code-char 6)) (board-move board rows page) nil)
      (:home (board-move board rows most-negative-fixnum) nil)
      (:end (board-move board rows most-positive-fixnum) nil)
      (:enter
       (cond ((eq (first row) :repo) (toggle-fold board (second row)) nil)
             ((or inbox agent) (board-jump board agent t))
             (t (setf (bd-message board) (open-url (and row (trow-url (second row))))) nil)))
      (#\g (board-jump board agent nil) nil)
      (#\o (setf (bd-message board)
                 (open-url (cond ((and (not inbox) (eq (first row) :item)) (trow-url (second row)))
                                 (agent (forge-url (ag-forge agent) :pr (ag-pr agent))))))
       nil)
      (#\i (when agent (setf (bd-message board) (open-url (forge-url (ag-forge agent) :issue (ag-issue agent))))) nil)
      (#\r (cond ((not inbox) nil)
                 ((null agent) (setf (bd-message board) "No agent here"))
                 ((not (let ((pane (pane-agent board agent))) (and pane (agent-placed-p pane))))
                  (setf (bd-message board) "No zellij pane is known for this agent"))
                 (t (setf (bd-reply board) "")))
       nil)
      (#\a (when inbox (board-answer board agent t)) nil)
      (#\n (when inbox (board-answer board agent nil)) nil)
      (#\x (let ((real (real-agent agent)))
             (when (and inbox real)
               (with-agents-lock () (setf (ag-dismissed real) (ag-state-since real)))
               (setf (bd-message board) (format nil "Dismissed ~A until it changes" (ag-name real)))))
       nil)
      (#\p (when inbox
             (setf (bd-preview board) (not (bd-preview board))
                   (bd-preview-at board) 0))
       nil)
      (#\s (unless inbox (start-agent-on board (and (eq (first row) :item) (second row)))) nil)
      (#\z (unless inbox
             (let ((key (repo-key-of rows row)))
               (when key
                 (toggle-fold board key)
                 (setf (bd-cursor board) (list :repo key)))))
       nil)
      (#\R (unless inbox
             (refresh-work-items (tree-hosts board))
             (setf (bd-worktrees-at board) 0)
             (setf (bd-message board) "Fetching from GitHub…"))
       nil)
      (#\O (unless inbox
             (let ((next (or (second (member (bd-order board) *tree-orders* :key #'first))
                             (first *tree-orders*))))
               (setf (bd-order board) (first next)
                     (bd-message board) (format nil "Sorted by ~A" (second next)))))
       nil)
      (#\t (setf (bd-view board) (if inbox :tree :inbox) (bd-cursor board) nil (bd-top board) 0) nil)
      (:tab (if inbox
                (setf (bd-all board) (not (bd-all board)))
                (setf (bd-view board) :inbox (bd-cursor board) nil (bd-top board) 0))
       nil)
      (#\/ (setf (bd-editing board) (bd-filter board)) nil)
      (#\? (setf (bd-help board) t) nil)
      (:escape (if (plusp (length (bd-filter board)))
                   (progn (setf (bd-filter board) "") nil)
                   t))
      ((#\q #.(code-char 3)) t))))

(defun board-text-key (board key rows)
  "Handle KEY while typing a filter or a reply."
  (cond ((bd-editing board)
         (case key
           (:enter (setf (bd-editing board) nil))
           (:escape (setf (bd-filter board) (bd-editing board) (bd-editing board) nil))
           (t (let ((new (line-edit (bd-filter board) key)))
                (when new (setf (bd-filter board) new))))))
        (t
         (case key
           (:enter
            (let ((agent (selected-agent board rows))
                  (text (bd-reply board)))
              (setf (bd-reply board) nil)
              (when (and agent (plusp (length text)))
                (let ((pane (pane-agent board agent)))
                  (setf (bd-message board)
                        (cond ((null pane) "Its session has ended")
                              ;; The session has to know which of its subagents the answer is for.
                              ((subagent-p agent)
                               (or (type-into-agent pane (format nil "[subagent ~A] ~A" (ag-name agent) text))
                                   (format nil "Sent to ~A for subagent ~A" (ag-name pane) (ag-name agent))))
                              (t (or (type-into-agent agent text) (format nil "Sent to ~A" (ag-name agent))))))))))
           (:escape (setf (bd-reply board) nil))
           (t (let ((new (line-edit (bd-reply board) key)))
                (when new (setf (bd-reply board) new))))))))

(defun refresh-preview (board rows)
  (let ((agent (and (bd-preview board) (eq (bd-view board) :inbox) (selected-agent board rows)))
        (now (unix-now)))
    (when (and agent (or (not (equal (bd-preview-for board) (ag-session-id agent)))
                         (>= (- now (bd-preview-at board)) *preview-interval*)))
      (setf (bd-preview-for board) (ag-session-id agent)
            (bd-preview-lines board) (let ((pane (pane-agent board agent))) (and pane (agent-screen pane)))
            (bd-preview-at board) now))))

(defun board-loop (board)
  (loop
    (let ((generation (agents-generation)))
      (unless (eql generation (bd-generation board))
        (setf (bd-generation board) generation
              (bd-agents board) (agent-snapshots))))
    (place-agents (bd-agents board))
    (when (eq (bd-view board) :tree)
      (refresh-board-worktrees board))
    (let ((rows (board-rows board)))
      (unless (and (bd-cursor board) (find (bd-cursor board) rows :key #'row-key :test #'equal))
        (let ((first (find-if (lambda (row) (selectable-p board row)) rows)))
          (setf (bd-cursor board) (and first (row-key first)))))
      (refresh-preview board rows)
      (board-render board rows)
      (let ((key (read-key (bd-terminal board) *board-tick-ms*)))
        (cond ((null key))
              ((bd-help board) (setf (bd-help board) nil))
              ((or (bd-editing board) (bd-reply board)) (board-text-key board key rows))
              ((board-key board key rows) (return)))))))

(defun agents-ui (mode)
  "Browse the agents on the client's terminal, MODE :INBOX or :TREE."
  (let ((board (make-board :view mode)))
    (unwind-protect
         (with-terminal (terminal)
           (setf (bd-terminal board) terminal)
           (board-loop board))
      (setf (bd-closed board) t))
    (when (bd-chosen board)
      (write-line (bd-chosen board)))))
