(in-package #:tool-server-user)

;;; agents -i, -t and --view: views of the agents registry and your GitHub
;;; work on the client's terminal.
;;;
;;; A view is data: its rows, how it draws them, a line of information for
;;; the top bar, and its key bindings. The help screen, the hints in the
;;; status bar and the view bar along the top are all made from the views and
;;; their bindings, so a new view or key shows up in all three. Tab and
;;; Shift-Tab step through the views, and a digit picks one.
;;;
;;; This file holds the framework, the inbox (agents by what needs you, beside
;;; the selected agent's details) and the work tree (your issues, PRs and
;;; review requests by repository, with the agents on each). agents-views.lisp
;;; adds focus, stacks, issues and sessions. Everything redraws when the
;;; registry changes; zellij does the jumping, typing and new panes.

(defparameter *board-tick-ms* 250)
(defparameter *preview-interval* 1 "Seconds between refreshes of the live screen.")
(defparameter *board-worktrees-ttl* 15 "Seconds before re-reading the local worktrees.")

(defparameter *inbox-groups*
  '((:needs-you "NEEDS YOU") (:working "WORKING") (:done "DONE") (:waiting "WAITING")
    (:idle "IDLE") (:gone "ENDED")))

(defparameter *state-colors*
  '((:needs-you . "1;33") (:working . "36") (:done . "32") (:waiting . "35") (:idle . "2") (:gone . "2")))

(defparameter *nudge-text*
  "You have been quiet for a while. In one line, say where you are and what you wait for, then go on."
  "What N types into a quiet agent; the config's :nudge replaces it.")

(defrecord (board (:conc-name bd-))
  terminal (view :inbox) all cursor (top 0)
  (filter "") editing
  help                  ; NIL, or the first line of the help screen shown
  message
  reply                 ; the line being typed as a reply, or NIL
  preview preview-lines (preview-at 0) preview-for
  (folded '()) last-screen
  order                 ; the work tree's sort: NIL or a key of *TREE-ORDERS*
  (agents '()) (generation -1)
  (worktrees (make-hash-table :test 'equal)) ; forge key or repo dir -> ((BRANCH . PATH) ...)
  (worktrees-at 0) worktrees-loading
  chosen closed
  (views '*views*)      ; the symbol whose value lists the board's views
  (title "agents")      ; the name at the left of the top bar
  hosts                 ; the GitHub hosts of its work, or NIL for those of the agents
  choice                ; (TEXT . ((KEY . FUNCTION) ...)): the next key picks one, any other cancels
  input                 ; (LABEL TEXT FUNCTION): a line being typed, FUNCTION called with it on enter
  (options '()))        ; a plist of the views' own settings, such as filters

;;; A row of a list of work: an issue, a PR, a review thread, an issue above
;;; yours, or an agent's branch, with the agents on it. DEPTH nests it under
;;; the row before it with a smaller depth; ITEM-ROWS sets LAST and PREFIX.
(defrecord trow key kind forge number title url pr agents worktree branch last
  (depth 0) (prefix "") thread note note-sgr type
  info)   ; what a view's own drawing needs of the row, such as gh-status's issue

;;; Views and key bindings

(defrecord view
  id label doc
  rows          ; (lambda (board)) -> rows: lists headed :group :header :item :agent or :closed
  draw          ; (lambda (board rows cols height now)) -> the body's lines
  info          ; (lambda (board)) -> text for the right of the top bar, or NIL
  badge         ; (lambda (board)) -> a short count beside the view's name, or NIL
  (bindings '())
  github)       ; whether it shows GitHub work, so the board keeps worktrees fresh

;;; HINT is the status bar's text for the binding: a string, or a function of
;;; the board and the selected row and agent that returns one or NIL, so the
;;; bar offers what applies to the selected row.
(defrecord binding keys label help hint action)

(defmacro bind (keys label help &key hint action)
  "A binding of KEYS, a list, shown as LABEL with HELP. ACTION is called with
the board, the rows, the selected row and agent; it returns true to leave."
  `(make-binding :keys ,keys :label ,label :help ,help :hint ,hint :action ,action))

(defvar *views* '() "The agents board's views, in the order Tab steps through them.")

(defun register-view (view &optional (set '*views*))
  "Add VIEW to the views of SET, a symbol, or replace the one with its id where it stands."
  (let* ((views (symbol-value set))
         (at (position (view-id view) views :key #'view-id)))
    (if at
        (setf (nth at (symbol-value set)) view)
        (setf (symbol-value set) (append views (list view))))
    (view-id view)))

(defun view-ids (&optional (set '*views*)) (mapcar #'view-id (symbol-value set)))

(defun find-view (id &optional (set '*views*)) (find id (symbol-value set) :key #'view-id))

(defun board-views (board) (symbol-value (bd-views board)))

(defun board-view (board)
  (or (find-view (bd-view board) (bd-views board)) (first (board-views board))))

(defun switch-view (board id)
  (unless (eq id (bd-view board))
    (setf (bd-view board) id (bd-cursor board) nil (bd-top board) 0 (bd-preview board) nil)))

(defun step-view (board delta)
  (let* ((ids (view-ids (bd-views board)))
         (at (or (position (bd-view board) ids) 0)))
    (switch-view board (nth (mod (+ at delta) (length ids)) ids))))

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

(defun checks-sgr (checks)
  (cond ((equal checks "✓ ci") "32") ((equal checks "✗ ci") "31") (t "2")))

;;; Rows, the cursor and the selection, common to every view

(defun row-key (row)
  (case (first row)
    (:agent (ag-session-id (second row)))
    (:item (trow-key (second row)))
    (:group (list :group (second row)))
    (:closed (list :closed (closed-session-id (second row))))
    (t nil)))

(defun selectable-p (row)
  (member (first row) '(:agent :item :group :closed)))

(defun cursor-index (board rows)
  "Index of the cursor row in ROWS, keeping it on the same thing as rows move."
  (or (position (bd-cursor board) rows :key #'row-key :test #'equal)
      (position-if #'selectable-p rows)))

(defun selected-row (board rows)
  (let ((index (cursor-index board rows)))
    (and index (nth index rows))))

(defun selected-agent (board rows)
  "The agent under the cursor: the row's, or the first on the item."
  (let ((row (selected-row board rows)))
    (case (first row)
      (:agent (second row))
      (:item (first (trow-agents (second row)))))))

(defun scroll-to (board index height)
  (when index
    (setf (bd-top board) (max 0 (min (bd-top board) index) (- index height -1)))))

;;; Inbox

(defun hidden-in-inbox-p (board agent)
  "Idle agents wait behind A; ended ones stay a while, so you can reopen them."
  (and (not (bd-all board))
       (or (eq (ag-state agent) :idle)
           (eql (ag-dismissed agent) (ag-state-since agent)))))

(defun inbox-rows (board)
  "((:header STATE LABEL COUNT) | (:agent AGENT PREFIX) ...) for the inbox.
A subagent follows its session when both are in the group, with PREFIX \"↳ \";
else PREFIX also names the session."
  (let* ((all (bd-agents board))
         (agents (remove-if (lambda (agent)
                              (let ((parent (subagent-session agent all)))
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
                                                   ((find (ag-in-session agent) members :key #'ag-session-id :test #'equal)
                                                    "↳ ")
                                                   (t (format nil "↳ ~A: " (let ((parent (subagent-session agent all)))
                                                                              (if parent (ag-name parent) "ended")))))))))))

(defun inbox-list-line (agent width selected now &optional prefix)
  (let* ((age (short-age (- now (ag-state-since agent))))
         (stalled (agent-stalled-p agent now))
         (tag (cond (stalled (format nil "quiet ~A" (short-age (agent-quiet-seconds agent now))))
                    (t (case (ag-state agent)
                         (:needs-you (if (permission-pending-p agent) "permission" "question"))
                         (:waiting (and (ag-waiting-on agent) (one-line (ag-waiting-on agent) 12)))
                         (t nil)))))
         (right (format nil "~@[~A ~]~:[~A ~;~*~]" tag stalled age))
         (room (max 1 (- width 4 (display-width right) (display-width (or prefix ""))))))
    (fit-spans-to-width
     (right-aligned (list (cons (if selected "▶" " ") nil)
                          (cons (state-mark (ag-state agent)) (state-color (ag-state agent)))
                          (cons (format nil " ~@[~A~]" prefix) "2")
                          (cons (fit-to-width (one-line (agent-label agent) room) room)
                                (and selected "1")))
                    (list (cons right (if stalled "33" "2")))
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
      (let ((usage (ag-usage agent)))
        (when (and usage (plusp (usage-total-cost usage)))
          (add (cons (format nil "~A" (format-cost (usage-total-cost usage))) "1")
               (cons (format nil " at list prices · context ~A~@[ · ~A~]~:[ · counting…~;~]"
                             (format-tokens (usage-total-context usage)) (usage-total-model usage)
                             (usage-total-caught-up usage))
                     "2"))))
      (let* ((agents (bd-agents board))
             (parent (and (ag-parent agent) (find (ag-parent agent) agents :key #'ag-session-id :test #'equal)))
             (children (agent-children agent agents)))
        (when (or (ag-parent agent) children (ag-started-by agent))
          (add (cons (format nil "~@[started by ~A~]~:[~; · ~]~@[children: ~{~A~^, ~}~]"
                             (cond (parent (agent-display-name parent))
                                   ((ag-parent agent) "an agent that ended")
                                   (t (ag-started-by agent)))
                             (and (or (ag-parent agent) (ag-started-by agent)) children)
                             (mapcar #'agent-display-name children))
                     "2"))))
      (when (ag-messages agent)
        (add (cons (format nil "~D message~:P waiting for it to reach its prompt" (length (ag-messages agent))) "35")))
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
        (let ((pr (pr-details (agent-pr-forge agent) (ag-pr agent))))
          (add (cons (agent-pr-text agent) "1")
               (cons (format nil "~@[ ~A~]" (and pr (pr-info-title pr))) nil)
               (cons (case (ag-pr-source agent)
                       (:session "  (linked in the session)") (:prompt "  (from the first prompt)")
                       (t ""))
                     "2"))
          (when pr
            (let ((checks (checks-text pr))
                  (waiting (length (waiting-threads pr (viewer-login (pr-info-forge pr))))))
              (add (cons "  " nil)
                   (cons (or checks "") (checks-sgr checks))
                   (cons (format nil "~:[~;  ~]~A" checks (review-text pr)) nil)
                   (cons (if (plusp waiting) (format nil "  ~D thread~:P wait~:[~;s~] on you" waiting (= waiting 1)) "")
                         "31")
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
      (when (agent-stalled-p agent now)
        (add (cons (format nil "◐ Quiet for ~A" (short-age (agent-quiet-seconds agent now))) "33")
             (cons "   N nudge · enter jump" "2"))
        (wrapped (if (agent-running-tool agent)
                     (format nil "Still running ~A: a long build is fine; a hung command is not." (agent-running-tool agent))
                     "Nothing new in its transcript or from its hooks.")
                 "2" 3 "  ")
        (blank))
      (case (ag-state agent)
        (:needs-you
         (add (cons "● Needs you" "1;33")
              (cons (cond ((subagent-p agent)
                           (format nil "   r reply · enter jump, in ~A's pane" (if pane (ag-name pane) "its session")))
                          ((permission-pending-p agent) "   a allow · n deny · r reply")
                          (t "   r reply · enter jump"))
                    "2"))
         (wrapped (or (ag-pending agent) "") nil 6 "  ")
         (when (and (ag-last-message agent) (not (permission-pending-p agent)))
           (wrapped (ag-last-message agent) "2" 6 "  "))
         (blank))
        (:waiting
         (add (cons (format nil "◌ Waiting~@[ for ~A~]" (ag-waiting-on agent)) "35"))
         (blank))
        (:gone
         (add (cons "× Ended" "2") (cons "   U reopen it in a new pane" "2"))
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
                                      ((:report :message) "35") (t "2")))
                              (cons text nil))))))))
    (let ((all (nreverse lines)))
      (subseq all 0 (min height (length all))))))

(defun inbox-info (board)
  (let* ((agents (remove :gone (bd-agents board) :key #'ag-state))
         (count (lambda (state) (count state agents :key #'ag-state)))
         (cost (reduce #'+ (bd-agents board) :key (lambda (agent) (or (agent-cost agent) 0)))))
    (format nil "~D live~[~:; + ~:*~D subagents~] · ~D need you · ~D working · ~D done · ~D waiting · ~D idle~:[ (A)~;~]~@[ · ~A so far~]"
            (count-if-not #'subagent-p agents) (count-if #'subagent-p agents)
            (funcall count :needs-you) (funcall count :working)
            (funcall count :done) (funcall count :waiting) (funcall count :idle) (bd-all board)
            (and (plusp cost) (format-cost cost)))))

(defun draw-inbox (board rows cols height now)
  "Body lines of the inbox: the list and the selected agent's details."
  (let* ((list-width (max 24 (min 40 (floor cols 3))))
         (detail-width (max 10 (- cols list-width 3)))
         (index (cursor-index board rows))
         (agent (selected-agent board rows))
         (detail (if agent
                     (agent-detail-lines board agent detail-width height now)
                     (list (list (cons (if (bd-agents board)
                                           "Nothing needs you. A shows idle agents."
                                           "No Claude Code sessions are running.")
                                       "2")))))
         (lines '()))
    (scroll-to board index height)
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

;;; Lists of work: the tree and the views in agents-views.lisp

(defun mark-last-and-prefix (rows)
  "Set each of ROWS' LAST (no later sibling) and PREFIX (the tree lines before it)."
  (let ((n (length rows))
        (vector (coerce rows 'vector)))
    (loop for i from 0 below n
          for depth = (trow-depth (aref vector i))
          do (setf (trow-last (aref vector i))
                   (loop for j from (1+ i) below n
                         for other = (trow-depth (aref vector j))
                         when (<= other depth) return (< other depth)
                         finally (return t))))
    (let ((open (make-array 16 :initial-element nil))) ; depth -> whether a sibling follows there
      (loop for row across vector
            for depth = (min (trow-depth row) 15)
            do (setf (trow-prefix row)
                     (with-output-to-string (out)
                       (loop for d from 0 below depth
                             do (write-string (if (aref open d) "│  " "   ") out))
                       (write-string (if (trow-last row) "└─ " "├─ ") out)))
               (setf (aref open depth) (not (trow-last row)))))
    rows))

(defun filter-items (board label items)
  "ITEMS that match the filter, with the rows above them to keep the tree whole
and the rows below a match to show what it holds."
  (if (or (string= (bd-filter board) "") (matches-filter-p board label))
      items
      (let ((keep (make-hash-table :test 'eq))
            (stack '())          ; (DEPTH . ROW) of the rows above, nearest first
            (matched-depth nil))
        (dolist (row items)
          (let ((depth (trow-depth row)))
            (loop while (and stack (>= (car (first stack)) depth)) do (pop stack))
            (when (and matched-depth (<= depth matched-depth)) (setf matched-depth nil))
            (cond (matched-depth (setf (gethash row keep) t))
                  ((matches-filter-p board (trow-title row) (trow-branch row) (tree-ref row)
                                     (and (trow-pr row) (pr-info-author (trow-pr row)))
                                     (format nil "~{~A~^ ~}" (mapcar #'ag-name (trow-agents row))))
                   (setf (gethash row keep) t matched-depth depth)
                   (dolist (above stack) (setf (gethash (cdr above) keep) t))))
            (push (cons depth row) stack)))
        (remove-if-not (lambda (row) (gethash row keep)) items))))

(defun item-rows (board groups &key sort)
  "((:group KEY LABEL COUNT) | (:item TROW) ...) for GROUPS, ((LABEL KEY TROW ...) ...),
filtered and folded. SORT sorts a flat list of items by the board's order."
  (loop for (label key . items) in groups
        for shown = (let ((kept (filter-items board label items)))
                      (if sort (sort-tree-rows (bd-order board) kept) kept))
        when shown
          append (progn
                   (mark-last-and-prefix shown)
                   (cons (list :group key label
                               (count-if-not (lambda (row) (member (trow-kind row) '(:thread :parent))) shown))
                         (unless (member key (bd-folded board) :test #'equal)
                           (mapcar (lambda (row) (list :item row)) shown))))))

(defun tree-ref (row)
  (case (trow-kind row)
    (:issue (format nil "~@[~A ~]#~D" (trow-type row) (trow-number row)))
    ((:pr :review) (format nil "PR #~D" (trow-number row)))
    (:thread (format nil "💬 ~A" (thread-place (trow-thread row))))
    (:parent (format nil "~@[~A ~]#~D" (trow-type row) (trow-number row)))
    (t (format nil "⎇ ~A" (or (trow-branch row) "?")))))

(defun pr-status-spans (pr &key (with-number nil))
  (let* ((checks (checks-text pr))
         (viewer (viewer-login (pr-info-forge pr)))
         (waiting (length (waiting-threads pr viewer))))
    (list (cons (if with-number (format nil "PR #~D " (pr-info-number pr)) "") nil)
          (cons (if (plusp waiting) (format nil "💬~D " waiting) "") "31")
          (cons (or checks "") (checks-sgr checks))
          (cons (format nil " ~A" (review-text pr)) "2"))))

(defun tree-status-spans (row)
  (let ((pr (trow-pr row)))
    (append
     (and (trow-note row) (list (cons (format nil "~A " (trow-note row)) (or (trow-note-sgr row) "33"))))
     (case (trow-kind row)
       (:thread
        (let* ((thread (trow-thread row))
               (viewer (viewer-login (trow-forge row))))
          (list (cons (thread-state-text thread viewer) (if (thread-waits-p thread viewer) "31" "2")))))
       (:parent '())
       (:review
        (append (list (cons "review asked · " "35"))
                (if pr (pr-status-spans pr) '())))
       (t
        (cond (pr (pr-status-spans pr :with-number (eq (trow-kind row) :issue)))
              ((eq (trow-kind row) :branch) (list (cons "no PR" "2")))
              ((trow-worktree row) (list (cons "worktree, no PR" "2")))
              (t (list (cons "no PR yet" "2")))))))))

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
          ((member (trow-kind row) '(:branch :thread :parent)) (list (cons "" nil)))
          (t (list (cons "! no agent" "33"))))))

(defun draw-items (board rows cols height &optional now)
  "Body lines of a list of work: group headers and nested items."
  (declare (ignore now))
  (let* ((index (cursor-index board rows))
         (ref-width (min 24 (max 10 (loop for row in rows
                                           when (eq (first row) :item)
                                             maximize (display-width (tree-ref (second row)))))))
         (status-width (min 36 (max 18 (floor cols 4))))
         (agent-width (min 34 (max 16 (floor cols 5))))
         (lines '()))
    (scroll-to board index height)
    (loop for row from 0 below height
          for i = (+ (bd-top board) row)
          for item = (nth i rows)
          for selected = (eql i index)
          do (push
              (cond ((null item) "")
                    ((eq (first item) :group)
                     (fit-spans-to-width
                      (list (cons (if selected "▶" " ") nil)
                            (cons (if (member (second item) (bd-folded board) :test #'equal) "▸ " "▾ ") "2")
                            (cons (third item) "1")
                            (cons (format nil "  ~D" (fourth item)) "2"))
                      cols (and selected "7")))
                    (t
                     (let* ((trow (second item))
                            (thread (eq (trow-kind trow) :thread)) ; no agents: its words get their room
                            (lead (+ 2 (display-width (trow-prefix trow))))
                            (title-width (max 10 (- cols lead ref-width status-width
                                                    (if thread 0 agent-width) 5))))
                       (fit-spans-to-width
                        (append (list (cons (if selected "▶ " "  ") nil)
                                      (cons (trow-prefix trow) "2"))
                                (list (cons (fit-to-width (tree-ref trow) ref-width)
                                            (if (eq (trow-kind trow) :thread) nil "1"))
                                      (cons " " nil)
                                      (cons (fit-to-width (one-line (trow-title trow) 300) title-width)
                                            (if (eq (trow-kind trow) :parent) "1" nil))
                                      (cons "  " nil))
                                (clip-spans (tree-status-spans trow) status-width)
                                (and (not thread) (list (cons "  " nil)))
                                (and (not thread) (tree-agent-spans trow)))
                        cols (and selected "7")))))
              lines))
    (nreverse lines)))

;;; Work tree

(defun config-repo-dirs ()
  (loop for dir in (agents-option :repos '())
        when (stringp dir) collect (expand-home dir)))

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

(defun any-worktree (board forge)
  "Some local worktree of FORGE, the first git lists: usually the main checkout."
  (cdr (first (and forge (gethash (forge-key forge) (bd-worktrees board))))))

(defun tree-hosts (board)
  (or (bd-hosts board) (agent-hosts board)))

(defun agent-hosts (board)
  (remove-duplicates
   (remove-if-not #'gh-host-p
                  (remove nil (mapcar (lambda (agent) (first (ag-forge agent))) (bd-agents board))))
   :test #'equal))

(defun board-work-items (board)
  "The work items of every host the board knows, fetched or not."
  (remove nil (mapcar (lambda (host) (cache-get *work-items* host)) (tree-hosts board))))

(defun agent-on-pr-p (agent forge number)
  "Whether AGENT works on PR NUMBER of FORGE."
  (and (eql (ag-pr agent) number) (same-forge-key-p (agent-pr-forge agent) forge)))

(defun same-forge-p (agent forge)
  (and (ag-forge agent) forge (equal (forge-key (ag-forge agent)) (forge-key forge))))

(defun live-agents (board)
  (remove :gone (bd-agents board) :key #'ag-state))

(defun pr-agents (agents pr)
  "Those of AGENTS on PR: working on its number, or on its branch."
  (let ((forge (pr-info-forge pr)))
    (sorted-agents
     (remove-if-not (lambda (agent)
                      (or (agent-on-pr-p agent forge (pr-info-number pr))
                          (and (same-forge-p agent forge) (equal (ag-branch agent) (pr-info-head-ref pr)))))
                    agents))))

(defun repo-label (forge)
  (format nil "~A/~A" (second forge) (third forge)))

(defun pr-trow (board pr agents &key (kind :pr) title (depth 0))
  "A row for PR with the AGENTS on it."
  (let ((forge (pr-info-forge pr)))
    (make-trow :key (list kind (forge-key forge) (pr-info-number pr))
               :kind kind :forge forge :number (pr-info-number pr) :url (pr-info-url pr) :pr pr
               :title (or title
                          (if (eq kind :review)
                              (format nil "~A: ~A" (pr-info-author pr) (pr-info-title pr))
                              (pr-info-title pr)))
               :branch (pr-info-head-ref pr)
               :worktree (worktree-for board forge (list (pr-info-head-ref pr)))
               :agents agents :depth depth)))

(defun thread-trow (board pr thread &key (depth 1))
  (let ((forge (pr-info-forge pr)))
    (make-trow :key (list :thread (forge-key forge) (pr-info-number pr) (thread-id thread))
               :kind :thread :forge forge :number (pr-info-number pr) :url (or (thread-url thread) (pr-info-url pr))
               :pr pr :thread thread :depth depth
               :title (format nil "~A: ~A" (or (thread-first-author thread) "?")
                              (one-line (thread-first-body thread) 300))
               :branch (pr-info-head-ref pr)
               :worktree (worktree-for board forge (list (pr-info-head-ref pr))))))

(defun tree-groups (board)
  "((LABEL FOLD-KEY TROW ...) ...): your work items by repository, with agents."
  (let ((agents (remove-if #'subagent-p (live-agents board)))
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
             (agents-on (forge test &optional pr)
               ;; An agent on PR in FORGE counts, though its own repository is another.
               (let ((found (remove-if-not (lambda (agent)
                                             (or (and (same-forge-p agent forge) (funcall test agent))
                                                 (and pr (agent-on-pr-p agent forge pr))))
                                           agents)))
                 (setf claimed (union claimed found))
                 (sorted-agents found))))
      (dolist (items (board-work-items board))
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
                (add (forge-key forge) (repo-label forge)
                     (make-trow :key (list :issue (forge-key forge) number) :kind :issue :forge forge
                                :number number :title (issue-info-title issue) :url (issue-info-url issue)
                                :pr pr :branch (first branches)
                                :worktree (worktree-for board forge branches)
                                :agents (agents-on forge
                                                   (lambda (agent)
                                                     (or (eql (ag-issue agent) number)
                                                         (member (ag-branch agent) branches :test #'equal)
                                                         (and pr (agent-on-pr-p agent forge (pr-info-number pr)))))
                                                   (and pr (pr-info-number pr))))))))
          (dolist (pr (append (set-difference (work-items-authored items) used-prs)
                              (work-items-reviewing items)))
            (let ((forge (pr-info-forge pr))
                  (review (member pr (work-items-reviewing items))))
              (add (forge-key forge) (repo-label forge)
                   (pr-trow board pr
                            (agents-on forge
                                       (lambda (agent)
                                         (or (agent-on-pr-p agent forge (pr-info-number pr))
                                             (equal (ag-branch agent) (pr-info-head-ref pr))))
                                       (pr-info-number pr))
                            :kind (if review :review :pr)))))))
      ;; Agents on no work item of yours: their PR, else their issue, else their
      ;; branch is the item. Agents on the same PR or issue share its row.
      (let ((rows (make-hash-table :test 'equal)))
        (dolist (agent (sorted-agents (set-difference agents claimed)))
          (let* ((forge (if (ag-pr agent) (agent-pr-forge agent) (ag-forge agent)))
                 (key (if forge (forge-key forge) (or (ag-repo agent) (ag-cwd agent) "")))
                 (label (if forge (repo-label forge) (repo-name agent)))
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
  (item-rows board (tree-groups board) :sort t))

(defun github-info (board &optional extra)
  "Loading, errors and the GraphQL points left, for the top bar of a view of GitHub work."
  (let* ((hosts (tree-hosts board))
         (items (remove nil (mapcar (lambda (host) (cache-get *work-items* host)) hosts)))
         (errors (remove nil (mapcar #'work-items-error items))))
    (format nil "~{~A~^ · ~}"
            (remove nil (list extra
                              (and (< (length items) (length hosts)) "loading GitHub…")
                              (first errors)
                              (and (null hosts) "no GitHub repositories among the agents")
                              (rate-limit-text hosts))))))

(defun tree-info (board)
  (github-info board (and (bd-order board) (format nil "by ~A" (second (assoc (bd-order board) *tree-orders*))))))

;;; Acting

(defun mark-seen (agent)
  "Dismiss AGENT's finished turn once the user has gone to look at it."
  (let ((real (real-agent agent)))
    (when (and real (eq (ag-state real) :done))
      (with-agents-lock () (setf (ag-dismissed real) (ag-state-since real))))))

(defun pane-agent (board agent)
  "The agent whose zellij pane AGENT shows in: its session, for a subagent."
  (if (subagent-p agent) (subagent-session agent (bd-agents board)) agent))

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

(defun board-nudge (board agent)
  (cond ((null agent) (setf (bd-message board) "No agent here"))
        ((eq (ag-state agent) :needs-you)
         (setf (bd-message board) "It asks you something: answer it (a, n, r) rather than nudge"))
        ((not (eq (ag-state agent) :working))
         (setf (bd-message board) "Only a working agent can be nudged; r replies to one at its prompt"))
        ((subagent-p agent) (setf (bd-message board) "A subagent cannot be nudged; its session can"))
        (t (setf (bd-message board)
                 (or (type-into-agent agent (agents-option :nudge *nudge-text*))
                     (format nil "Nudged ~A; Claude Code takes it after its current step" (ag-name agent)))))))

(defun board-reopen (board closed)
  "Reopen CLOSED, a CLOSED-SESSION, or say why not."
  (setf (bd-message board)
        (cond ((null closed) "Nothing ended here to reopen")
              ((find (closed-session-id closed) (live-agents board) :key #'ag-session-id :test #'equal)
               "It runs again already")
              (t (or (reopen-session closed)
                     (format nil "Reopened ~A in a new pane" (or (closed-session-name closed) "the session")))))))

(defun closed-of-agent (agent)
  "The closed session of AGENT, which ended."
  (and agent (eq (ag-state agent) :gone)
       (or (find (ag-session-id agent) (closed-sessions) :key #'closed-session-id :test #'equal)
           (make-closed-session :id (ag-session-id agent) :name (ag-name agent) :title (agent-label agent)
                                :cwd (or (ag-cwd agent) (ag-repo agent))))))

(defparameter *start-prompts*
  '(:issue "Work on issue {url}: {title}"
    :pr "Continue on pull request {url}: {title}"
    :review "Review pull request {url}: {title}"
    :thread "Look at the review thread {url} on {place} of pull request {pr-url} ({pr-title}). {author} wrote last. Read the code there and draft my answer; post nothing without my approval."
    :parent "Look at issue {url}: {title}. Its sub-issues are the work: say what is done, what is left, and who works on what."
    :branch "Continue the work on branch {branch}.")
  "First prompts of the agents S starts, by kind of row. The config's :prompts,
a plist of the same shape, replaces any of them.")

(defun fill-template (template values)
  "TEMPLATE with each {NAME} replaced by the value of :NAME in the plist VALUES."
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length template))
          do (let* ((open (position #\{ template :start i))
                    (close (and open (position #\} template :start open))))
               (cond ((null close) (write-string template out :start i) (return))
                     (t (write-string template out :start i :end open)
                        (let ((value (getf values (intern (string-upcase (subseq template (1+ open) close)) :keyword)
                                           :missing)))
                          (if (eq value :missing)
                              (write-string template out :start open :end (1+ close))
                              (format out "~@[~A~]" value)))
                        (setf i (1+ close))))))))

(defun start-prompt (row)
  (let* ((kind (trow-kind row))
         (template (or (getf (agents-option :prompts '()) kind) (getf *start-prompts* kind)
                       (getf *start-prompts* :pr)))
         (pr (trow-pr row))
         (thread (trow-thread row)))
    (fill-template template
                   (list :url (trow-url row) :title (trow-title row) :number (trow-number row)
                         :branch (trow-branch row)
                         :pr-url (and pr (pr-info-url pr)) :pr-title (and pr (pr-info-title pr))
                         :place (and thread (thread-place thread)) :path (and thread (thread-path thread))
                         :line (and thread (thread-line thread))
                         :author (and thread (thread-last-author thread))
                         :body (and thread (one-line (thread-first-body thread) 500))))))

(defun start-agent-on (board row)
  (let ((dir (and row (or (trow-worktree row)
                          (and (eq (trow-kind row) :parent) (any-worktree board (trow-forge row)))))))
    (cond ((null row) (setf (bd-message board) "No item here"))
          ((and (trow-agents row) (not (eq (trow-kind row) :thread)))
           (setf (bd-message board) (format nil "~A already works on this" (ag-name (first (trow-agents row))))))
          ((null dir)
           (setf (bd-message board)
                 (format nil "No local worktree has ~:[this item's branch~;~:*~A~]; create one (grit w, gh issue develop) first"
                         (trow-branch row))))
          (t
           (setf (bd-message board)
                 (or (start-agent-pane dir (tree-ref row) (start-prompt row))
                     (format nil "Started an agent on ~A in ~A" (tree-ref row) (abbreviate-home dir))))))))

(defun board-move (board rows delta)
  "Move the cursor DELTA selectable rows."
  (let* ((selectable (remove-if-not #'selectable-p rows))
         (current (or (position (bd-cursor board) selectable :key #'row-key :test #'equal) 0))
         (target (max 0 (min (1- (length selectable)) (+ current delta)))))
    (when selectable
      (setf (bd-cursor board) (row-key (nth target selectable))))))

(defun line-edit (string key)
  "STRING after KEY; NIL for keys line editing ignores."
  (cond ((eq key :backspace) (subseq string 0 (max 0 (1- (length string)))))
        ((eql key (code-char 21)) "")   ; ^U
        ((and (characterp key) (graphic-char-p key)) (concatenate 'string string (string key)))))

(defun group-key-of (rows row)
  "Fold key of the group ROW belongs to in ROWS."
  (let ((key nil))
    (dolist (r rows)
      (when (eq (first r) :group) (setf key (second r)))
      (when (eq r row) (return key)))))

(defun toggle-fold (board key)
  (setf (bd-folded board) (if (member key (bd-folded board) :test #'equal)
                              (remove key (bd-folded board) :test #'equal)
                              (cons key (bd-folded board)))))

(defun item-of (row) (and (eq (first row) :item) (second row)))

(defun open-row (board row agent)
  "Open ROW's item on GitHub, or the agent's PR."
  (setf (bd-message board)
        (open-url (cond ((item-of row) (trow-url (item-of row)))
                        (agent (forge-url (agent-pr-forge agent) :pr (ag-pr agent)))))))

;;; Bindings. Every view gets *GLOBAL-BINDINGS* after its own.

(defvar *key* nil "The key being handled, for bindings of several keys.")

(defun page-size (board)
  (max 1 (- (terminal-size (bd-terminal board)) 4)))

(defparameter *global-bindings*
  (list
   (bind '(:up #\k #.(code-char 16) :down #\j #.(code-char 14)) "j k ↑ ↓" "move"
         :action (lambda (board rows row agent)
                   (declare (ignore row agent))
                   (board-move board rows (if (member *key* '(:up #\k #.(code-char 16))) -1 1))
                   nil))
   (bind '(:page-up #.(code-char 2) :page-down #.(code-char 6) :home :end)
         "PgUp PgDn ^B ^F Home End" "move a page, or to the first or last row"
         :action (lambda (board rows row agent)
                   (declare (ignore row agent))
                   (board-move board rows (case *key*
                                            ((:page-up #.(code-char 2)) (- (page-size board)))
                                            ((:page-down #.(code-char 6)) (page-size board))
                                            (:home most-negative-fixnum)
                                            (t most-positive-fixnum)))
                   nil))
   (bind '(:tab :backtab #\t) "tab ⇧tab t" "next or previous view (t: next)"
         :hint "tab views"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (step-view board (if (eq *key* :backtab) -1 1))
                   nil))
   (bind '(#\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9) "1 … 9" "go to that view (the top bar numbers them)"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (let ((view (nth (1- (digit-char-p *key*)) (board-views board))))
                     (when view (switch-view board (view-id view))))
                   nil))
   (bind '(#\/) "/" "filter as you type; enter keeps it, esc drops it" :hint "/ filter"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (setf (bd-editing board) (bd-filter board))
                   nil))
   (bind '(#\R) "R" "fetch your issues, PRs, review threads and issue parents from GitHub again"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (refresh-work-items (tree-hosts board))
                   (setf (bd-worktrees-at board) 0
                         (bd-message board) "Fetching from GitHub…")
                   nil))
   (bind '(#\?) "?" "this help" :hint "? help"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (setf (bd-help board) 0)
                   nil))
   (bind '(#\q :escape #.(code-char 3)) "q esc ^C" "leave (esc clears a filter first)" :hint "q quit"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (if (and (eq *key* :escape) (plusp (length (bd-filter board))))
                       (progn (setf (bd-filter board) "") nil)
                       t)))))

(defparameter *item-bindings*
  (list
   (bind '(:enter) "enter"
         "jump to the item's agent and leave, or open the item on GitHub; on a group, fold or unfold it"
         :hint (lambda (board row agent)
                 (declare (ignore board))
                 (cond ((eq (first row) :group) "enter fold")
                       (agent "enter jump")
                       (t "enter open")))
         :action (lambda (board rows row agent)
                   (declare (ignore rows))
                   (cond ((eq (first row) :group) (toggle-fold board (second row)) nil)
                         (agent (board-jump board agent t))
                         (t (open-row board row agent) nil))))
   (bind '(#\g) "g" "jump to the item's agent and stay"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row))
                   (board-jump board agent nil)
                   nil))
   (bind '(#\o) "o" "open the item on GitHub"
         :hint (lambda (board row agent)
                 (declare (ignore board agent))
                 (and (item-of row) "o open"))
         :action (lambda (board rows row agent)
                   (declare (ignore rows))
                   (open-row board row agent)
                   nil))
   (bind '(#\s) "s" "start an agent on the item in its worktree, in a new zellij pane, with the prompt for its kind (the config's :prompts)"
         :hint (lambda (board row agent)
                 (declare (ignore board))
                 (and (item-of row) (or (null agent) (eq (trow-kind (item-of row)) :thread)) "s start agent"))
         :action (lambda (board rows row agent)
                   (declare (ignore rows agent))
                   (start-agent-on board (item-of row))
                   nil))
   (bind '(#\z) "z" "fold or unfold the group" :hint "z fold"
         :action (lambda (board rows row agent)
                   (declare (ignore agent))
                   (let ((key (group-key-of rows row)))
                     (when key
                       (toggle-fold board key)
                       (setf (bd-cursor board) (list :group key))))
                   nil)))
  "Bindings of every list of work.")

(defparameter *inbox-bindings*
  (list
   (bind '(:enter) "enter" "jump to the agent's zellij pane and leave" :hint "enter jump"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row))
                   (board-jump board agent t)))
   (bind '(#\g) "g" "jump to the agent and stay"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row))
                   (board-jump board agent nil)
                   nil))
   (bind '(#\r) "r" "reply: type a line into the agent's pane (a subagent's goes to its session's, naming it)"
         :hint (lambda (board row agent)
                 (declare (ignore board row))
                 (and agent (member (ag-state agent) '(:needs-you :done :idle :waiting)) "r reply"))
         :action (lambda (board rows row agent)
                   (declare (ignore rows row))
                   (cond ((null agent) (setf (bd-message board) "No agent here"))
                         ((not (let ((pane (pane-agent board agent))) (and pane (agent-placed-p pane))))
                          (setf (bd-message board) "No zellij pane is known for this agent"))
                         (t (setf (bd-reply board) "")))
                   nil))
   (bind '(#\a #\n) "a n" "allow or deny the permission the agent asks for (Enter or Esc in its pane)"
         :hint (lambda (board row agent)
                 (declare (ignore board row))
                 (and (permission-pending-p agent) "a/n allow/deny"))
         :action (lambda (board rows row agent)
                   (declare (ignore rows row))
                   (board-answer board agent (eql *key* #\a))
                   nil))
   (bind '(#\N) "N" "nudge a quiet agent: type the config's :nudge into it, for after its current step"
         :hint (lambda (board row agent)
                 (declare (ignore board row))
                 (and agent (agent-stalled-p agent) "N nudge"))
         :action (lambda (board rows row agent)
                   (declare (ignore rows row))
                   (board-nudge board agent)
                   nil))
   (bind '(#\U) "U" "reopen an ended agent's session in a new pane (claude --resume)"
         :hint (lambda (board row agent)
                 (declare (ignore board row))
                 (and agent (eq (ag-state agent) :gone) "U reopen"))
         :action (lambda (board rows row agent)
                   (declare (ignore rows row))
                   (board-reopen board (closed-of-agent agent))
                   nil))
   (bind '(#\x) "x" "dismiss: hide until the agent changes state"
         :hint (lambda (board row agent)
                 (declare (ignore board row))
                 (and agent (member (ag-state agent) '(:done :gone)) "x dismiss"))
         :action (lambda (board rows row agent)
                   (declare (ignore rows row))
                   (let ((real (real-agent agent)))
                     (when real
                       (with-agents-lock () (setf (ag-dismissed real) (ag-state-since real)))
                       (setf (bd-message board) (format nil "Dismissed ~A until it changes" (ag-name real)))))
                   nil))
   (bind '(#\o #\i) "o i" "open the agent's PR or issue in the browser"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row))
                   (when agent
                     (setf (bd-message board)
                           (open-url (if (eql *key* #\o)
                                         (forge-url (agent-pr-forge agent) :pr (ag-pr agent))
                                         (forge-url (ag-forge agent) :issue (ag-issue agent))))))
                   nil))
   (bind '(#\p) "p" "show the agent's live screen instead of its recent events" :hint "p screen"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (setf (bd-preview board) (not (bd-preview board))
                         (bd-preview-at board) 0)
                   nil))
   (bind '(#\A) "A" "show idle agents too, or hide them again"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (setf (bd-all board) (not (bd-all board)))
                   nil))))

(register-view
 (make-view :id :inbox :label "inbox"
            :doc "agents by what needs you, beside the selected one's work, cost and recent events"
            :rows #'inbox-rows :draw #'draw-inbox :info #'inbox-info
            :badge (lambda (board)
                     (let ((count (count :needs-you (bd-agents board) :key #'ag-state)))
                       (and (plusp count) (format nil "~D●" count))))
            :bindings *inbox-bindings*))

(register-view
 (make-view :id :tree :label "tree"
            :doc "your issues, PRs and review requests by repository, with the agents on each"
            :rows #'tree-rows :draw #'draw-items :info #'tree-info :github t
            :bindings (append *item-bindings*
                              (list (bind '(#\O) "O" "sort by GitHub's order, PR number, issue number, title or author"
                                          :hint "O sort"
                                          :action (lambda (board rows row agent)
                                                    (declare (ignore rows row agent))
                                                    (let ((next (or (second (member (bd-order board) *tree-orders* :key #'first))
                                                                    (first *tree-orders*))))
                                                      (setf (bd-order board) (first next)
                                                            (bd-message board) (format nil "Sorted by ~A" (second next))))
                                                    nil))))))

;;; Screen

(defun all-bindings (view)
  "VIEW's bindings, then the global ones: the first that has a key wins."
  (append (view-bindings view) *global-bindings*))

(defun binding-hint-text (binding board row agent)
  (let ((hint (binding-hint binding)))
    (if (functionp hint) (funcall hint board row agent) hint)))

(defun board-choose (board text choices)
  "Show TEXT in the status bar; the next key runs the function CHOICES, ((KEY
. FUNCTION) ...), pair with it, and any other key cancels."
  (setf (bd-choice board) (cons text choices)))

(defun board-confirm (board question function)
  "Ask QUESTION; run FUNCTION only when the answer is y."
  (board-choose board (format nil "~A  (y/n)" question) (list (cons #\y function))))

(defun board-read-line (board label function)
  "Read a line in the status bar after LABEL; enter calls FUNCTION with it, esc drops it."
  (setf (bd-input board) (list label "" function)))

(defun board-option (board key &optional default)
  (getf (bd-options board) key default))

(defun (setf board-option) (value board key)
  (setf (getf (bd-options board) key) value))

(defun board-status (board rows)
  (let* ((row (selected-row board rows))
         (agent (selected-agent board rows))
         (view (board-view board)))
    (cond ((bd-choice board) (format nil " ~A" (car (bd-choice board))))
          ((bd-input board)
           (destructuring-bind (label text function) (bd-input board)
             (declare (ignore function))
             (format nil " ~A: ~A▏  (enter send, esc cancel)" label text)))
          ((bd-editing board) (format nil " filter: ~A▏  (enter keep, esc drop)" (bd-filter board)))
          ((bd-reply board)
           (format nil " reply to ~A: ~A▏  (enter send, esc cancel)"
                   (and agent (ag-name agent)) (bd-reply board)))
          ((bd-message board) (format nil " ~A" (bd-message board)))
          (t
           (format nil "~@[ filter: ~A  ·~] ~{~A~^  ~}"
                   (and (plusp (length (bd-filter board))) (bd-filter board))
                   (remove nil (mapcar (lambda (binding) (binding-hint-text binding board row agent))
                                       (all-bindings view))))))))

(defun view-bar (board cols)
  "Spans of the top bar: the views, numbered, the current one marked, then the view's information."
  (let* ((current (board-view board))
         (left (append
                (list (cons (format nil " ~A " (bd-title board)) "1"))
                (loop for view in (board-views board)
                      for i from 1
                      for badge = (and (view-badge view) (funcall (view-badge view) board))
                      append (list (cons " " nil)
                                   (cons (format nil "~D ~A" i (view-label view))
                                         (if (eq view current) "1;7" "2"))
                                   (cons (if badge (format nil " ~A" badge) "") "33")))))
         (info (and (view-info current) (funcall (view-info current) board)))
         (room (- cols (spans-width left) 4)))
    (if (and info (> room 8))
        (right-aligned left (list (cons (fit-to-width (one-line info 500) (min room (display-width info))) "2")
                                  (cons " " nil))
                       cols)
        left)))

(defun help-lines (board)
  "The help screen: the views, the current view's keys, and the keys everywhere."
  (let ((view (board-view board)))
    (flet ((key-lines (bindings)
             (loop for binding in bindings
                   append (let ((text (wrap-text (binding-help binding) 64)))
                            (cons (format nil "  ~14A ~A" (binding-label binding) (first text))
                                  (mapcar (lambda (more) (format nil "  ~14A ~A" "" more)) (rest text)))))))
      (append
       (list "" "Views: tab and shift-tab step through them, a digit picks one, and"
             (format nil "`~A --view NAME` opens one." (bd-title board)) "")
       (loop for v in (board-views board)
             for i from 1
             append (let ((text (wrap-text (view-doc v) 76)))
                      (cons (format nil "  ~:[ ~;▶~] ~D ~8A ~A" (eq v view) i (view-label v) (first text))
                            (mapcar (lambda (more) (format nil "  ~13A~A" "" more)) (rest text)))))
       (list "" (format nil "Keys in ~A:" (view-label view)))
       (key-lines (view-bindings view))
       (list "" "Everywhere:")
       (key-lines *global-bindings*)
       (list "" "Marks: ● needs you  ◐ working  ◆ done  ◌ waiting  ○ idle  × ended   💬N threads waiting on you"
             "" "j k space scroll this help; any other key returns.")))))

(defun board-draw (board rows)
  (multiple-value-bind (height cols) (terminal-size (bd-terminal board))
    (let* ((now (unix-now))
           (esc (string #\Esc))
           (body-height (max 1 (- height 2)))
           (view (board-view board))
           (body (if (bd-help board)
                     (let ((lines (help-lines board)))
                       (setf (bd-help board) (max 0 (min (bd-help board) (- (length lines) body-height))))
                       (mapcar (lambda (text) (fit-to-width (concatenate 'string "  " text) cols))
                               (nthcdr (bd-help board) lines)))
                     (funcall (view-draw view) board rows cols body-height now))))
      (with-output-to-string (out)
        (format out "~A[1;1H~A" esc (fit-spans-to-width (view-bar board cols) cols))
        (loop for row from 2 below height
              for line = (nth (- row 2) body)
              do (format out "~A[~D;1H~A~A[K" esc row (or line "") esc))
        (format out "~A[~D;1H~A[7m~A~A[0m" esc height esc
                (fit-to-width (if (bd-help board)
                                  " help · j k space scroll · any other key returns"
                                  (board-status board rows))
                              cols)
                esc)))))

(defun board-render (board rows)
  (let ((screen (board-draw board rows)))
    (unless (equal screen (bd-last-screen board))
      (setf (bd-last-screen board) screen)
      (terminal-write (bd-terminal board) screen)
      (terminal-flush (bd-terminal board)))))

(defun board-key (board key rows)
  "Act on KEY through the current view's bindings, then the global ones;
return true to leave."
  (let* ((row (selected-row board rows))
         (agent (selected-agent board rows))
         (binding (find-if (lambda (binding) (member key (binding-keys binding)))
                           (all-bindings (board-view board)))))
    (setf (bd-message board) nil)
    (when binding
      (let ((*key* key))
        (funcall (binding-action binding) board rows row agent)))))

(defun board-choice-key (board key)
  "Run the function the pending choice pairs with KEY, if any; the choice ends either way."
  (let ((entry (assoc key (cdr (bd-choice board)))))
    (setf (bd-choice board) nil (bd-message board) nil)
    (when entry (funcall (cdr entry)))))

(defun board-text-key (board key rows)
  "Handle KEY while typing a filter, a reply or another line."
  (cond ((bd-input board)
         (destructuring-bind (label text function) (bd-input board)
           (case key
             (:enter (setf (bd-input board) nil) (funcall function text))
             (:escape (setf (bd-input board) nil))
             (t (let ((new (line-edit text key)))
                  (when new (setf (bd-input board) (list label new function))))))))
        ((bd-editing board)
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

(defun help-key (board key)
  (case key
    ((#\j :down) (incf (bd-help board)))
    ((#\k :up) (setf (bd-help board) (max 0 (1- (bd-help board)))))
    ((#\Space :page-down #.(code-char 6)) (incf (bd-help board) (page-size board)))
    ((:page-up #.(code-char 2)) (setf (bd-help board) (max 0 (- (bd-help board) (page-size board)))))
    (t (setf (bd-help board) nil))))

(defun refresh-preview (board rows)
  (let ((agent (and (bd-preview board) (eq (bd-view board) :inbox) (selected-agent board rows)))
        (now (unix-now)))
    (when (and agent (or (not (equal (bd-preview-for board) (ag-session-id agent)))
                         (>= (- now (bd-preview-at board)) *preview-interval*)))
      (setf (bd-preview-for board) (ag-session-id agent)
            (bd-preview-lines board) (let ((pane (pane-agent board agent))) (and pane (agent-screen pane)))
            (bd-preview-at board) now))))

(defun board-rows (board)
  (funcall (view-rows (board-view board)) board))

(defun board-handle-key (board key rows)
  "Act on KEY: in the help, a pending choice, a line being typed, or through
the bindings. Returns true to leave."
  (cond ((bd-help board) (help-key board key) nil)
        ((bd-choice board) (board-choice-key board key) nil)
        ((or (bd-input board) (bd-editing board) (bd-reply board)) (board-text-key board key rows) nil)
        (t (board-key board key rows))))

(defun board-step (board)
  "One pass of the board: catch up, draw, and act on a key if one comes.
Returns true to leave. The loop calls it by name each pass, so a reload
reaches boards that are open."
  (let ((generation (agents-generation)))
    (unless (eql generation (bd-generation board))
      (setf (bd-generation board) generation
            (bd-agents board) (agent-snapshots))))
  (place-agents (bd-agents board))
  (when (view-github (board-view board))
    (refresh-board-worktrees board)
    (when (bd-hosts board) (refresh-stale-github (bd-hosts board))))
  (let ((rows (board-rows board)))
    (unless (and (bd-cursor board) (find (bd-cursor board) rows :key #'row-key :test #'equal))
      (let ((first (find-if #'selectable-p rows)))
        (setf (bd-cursor board) (and first (row-key first)))))
    (refresh-preview board rows)
    (board-render board rows)
    (let ((key (read-key (bd-terminal board) *board-tick-ms*)))
      (and key (board-handle-key board key rows)))))

(defun board-loop (board)
  (loop until (board-step board)))

(defun agents-ui (view &key (views '*views*) (title "agents") hosts folded)
  "Browse the agents on the client's terminal, starting in VIEW, a view id of
VIEWS, the symbol of a list of views. HOSTS are the GitHub hosts of the work
shown, NIL for those of the agents. FOLDED are the keys of groups that start folded."
  (let ((board (make-board :view view :views views :title title :hosts hosts :folded folded)))
    (unwind-protect
         (with-terminal (terminal)
           (setf (bd-terminal board) terminal)
           (board-loop board))
      (setf (bd-closed board) t))
    (when (bd-chosen board)
      (write-line (bd-chosen board)))))
