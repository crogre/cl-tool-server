(in-package #:tool-server-user)

;;; More views of your work, on the framework of agents-ui.lisp:
;;;  - focus: your PRs grouped by what each needs from you next, the review
;;;    threads that wait on your reply under them, then the PRs of others
;;;    that ask your review or hold a thread you wrote in;
;;;  - stacks: your PRs as chains, each on the branch of the one below it;
;;;  - issues: your issues under the epics and features above them;
;;;  - sessions: what each session costs, and the ended ones to reopen.

;;; Focus

(defparameter *focus-groups*
  '((:reply "REPLY TO REVIEWERS") (:changes "MAKE REQUESTED CHANGES") (:ci "FIX CI")
    (:conflicts "RESOLVE CONFLICTS") (:merge "READY TO MERGE") (:draft "DRAFTS TO FINISH")
    (:waiting "WAITING ON REVIEWERS") (:review "REVIEWS ASKED OF YOU") (:threads "THREADS YOU ARE IN"))
  "The focus view's groups, most urgent first. A PR shows in the first that takes it.")

(defun failing-checks-p (pr)
  (member (pr-info-checks pr) '("FAILURE" "ERROR") :test #'equal))

(defun focus-group-of (pr viewer)
  "Which of *FOCUS-GROUPS* your own open PR belongs in."
  (cond ((waiting-threads pr viewer) :reply)
        ((equal (pr-info-review-decision pr) "CHANGES_REQUESTED") :changes)
        ((pr-info-draft pr) :draft)
        ((failing-checks-p pr) :ci)
        ((equal (pr-info-mergeable pr) "CONFLICTING") :conflicts)
        ((equal (pr-info-review-decision pr) "APPROVED") :merge)
        (t :waiting)))

(defun watched-threads (pr viewer)
  "PR's open threads that concern you, those waiting on you first."
  (stable-sort (remove-if-not (lambda (thread) (thread-mine-to-watch-p thread pr viewer)) (threads-of pr))
               (lambda (a b) (and (thread-waits-p a viewer) (not (thread-waits-p b viewer))))))

(defun focus-groups (board)
  "((LABEL KEY TROW ...) ...) for the focus view."
  (let ((agents (live-agents board))
        (groups (mapcar (lambda (group) (list (first group))) *focus-groups*)))
    (flet ((add (group &rest rows)
             (let ((cell (assoc group groups)))
               (setf (cdr cell) (append (cdr cell) rows)))))
      (dolist (items (board-work-items board))
        (let ((viewer (work-items-viewer items)))
          (dolist (pr (work-items-authored items))
            (let ((group (focus-group-of pr viewer)))
              (apply #'add group
                     (pr-trow board pr (pr-agents agents pr))
                     (and (eq group :reply)
                          (mapcar (lambda (thread) (thread-trow board pr thread))
                                  (waiting-threads pr viewer))))))
          (dolist (pr (work-items-reviewing items))
            (apply #'add :review (pr-trow board pr (pr-agents agents pr) :kind :review)
                   (mapcar (lambda (thread) (thread-trow board pr thread))
                           (watched-threads pr viewer))))
          (dolist (pr (work-items-involved items))
            (unless (or (member (pr-info-number pr) (work-items-reviewing items) :key #'pr-info-number)
                        (pr-mine-p pr viewer))
              (let ((threads (watched-threads pr viewer)))
                (when threads
                  (apply #'add :threads
                         (pr-trow board pr (pr-agents agents pr) :kind :review)
                         (mapcar (lambda (thread) (thread-trow board pr thread)) threads)))))))))
    ;; Within a group, the PRs with the most threads waiting come first.
    (loop for (id . rows) in groups
          for label = (second (assoc id *focus-groups*))
          when rows
            collect (list* label (list :focus id) (sort-focus-rows rows)))))

(defun sort-focus-rows (rows)
  "ROWS, PRs each followed by their threads, with the PRs that have most threads first."
  (let ((blocks '()))
    (dolist (row rows)
      (if (zerop (trow-depth row))
          (push (list row) blocks)
          (push row (first blocks))))
    (loop for block in (stable-sort (mapcar #'reverse (nreverse blocks)) #'> :key #'length)
          append block)))

(defun focus-rows (board)
  (item-rows board (focus-groups board)))

(defun focus-badge (board)
  (let ((waiting (loop for items in (board-work-items board)
                       sum (loop for pr in (work-items-authored items)
                                 sum (length (waiting-threads pr (work-items-viewer items)))))))
    (and (plusp waiting) (format nil "💬~D" waiting))))

(register-view
 (make-view :id :focus :label "focus"
            :doc "your PRs by what they need from you next, with the review threads that wait on your reply, then others' PRs that ask your review or hold your threads"
            :rows #'focus-rows :draw #'draw-items :github t
            :info (lambda (board) (github-info board))
            :badge #'focus-badge
            :bindings *item-bindings*))

;;; Stacks

(defun stack-children (pr prs)
  "The PRs of PRS based on PR's branch, oldest first."
  (sort (remove-if-not (lambda (other) (and (not (eq other pr))
                                            (equal (pr-info-base-ref other) (pr-info-head-ref pr))))
                       prs)
        #'< :key #'pr-info-number))

(defun stack-roots (prs)
  "The PRs of PRS, one repository's, that no other PR of PRS is below."
  (sort (remove-if (lambda (pr) (find (pr-info-base-ref pr) prs :key #'pr-info-head-ref :test #'equal)) prs)
        #'< :key #'pr-info-number))

(defun stack-chain (root prs)
  "(PR . DEPTH) for ROOT and the PRs above it, depth first."
  (let ((seen '()))
    (labels ((walk (pr depth)
               (unless (member pr seen)
                 (push pr seen)
                 (cons (cons pr depth)
                       (loop for child in (stack-children pr prs)
                             append (walk child (1+ depth)))))))
      (walk root 0))))

(defun stack-note (pr prs)
  "A warning for the bottom PR of a stack when its base is neither the default
branch nor another open PR's branch: the PR below was merged or closed."
  (let ((base (pr-info-base-ref pr)))
    (and base (pr-info-default-branch pr)
         (not (equal base (pr-info-default-branch pr)))
         (not (find base prs :key #'pr-info-head-ref :test #'equal))
         "⚠ base gone, rebase?")))

(defun stack-groups (board)
  "((LABEL KEY TROW ...) ...): a group per stack of two or more PRs, then one
per repository for the single PRs."
  (let ((agents (live-agents board))
        (stacks '())
        (singles '()))
    (dolist (items (board-work-items board))
      (loop for (key . prs) in (group-by (lambda (pr) (forge-key (pr-info-forge pr))) (work-items-authored items))
            do (dolist (root (stack-roots prs))
                 (let* ((chain (stack-chain root prs))
                        (rows (loop for (pr . depth) in chain
                                    collect (let ((row (pr-trow board pr (pr-agents agents pr) :depth depth))
                                                  (note (and (zerop depth) (stack-note pr prs))))
                                              (when note (setf (trow-note row) note))
                                              row))))
                   (if (rest chain)
                       (push (list* (format nil "~A · stack of ~D: ~A" (repo-label (pr-info-forge root))
                                            (length chain) (one-line (pr-info-title root) 60))
                                    (list :stack key (pr-info-number root))
                                    rows)
                             stacks)
                       (let ((cell (assoc key singles :test #'equal)))
                         (if cell
                             (setf (cddr cell) (append (cddr cell) rows))
                             (push (list* key (repo-label (pr-info-forge root)) rows) singles))))))))
    (append (nreverse stacks)
            (loop for (key label . rows) in (nreverse singles)
                  collect (list* (format nil "~A · single PRs" label) (list :singles key) rows)))))

(defun stacks-rows (board)
  (item-rows board (stack-groups board)))

(register-view
 (make-view :id :stacks :label "stacks"
            :doc "your PRs as stacks, each PR above the one whose branch it builds on; ⚠ marks a stack whose base went away"
            :rows #'stacks-rows :draw #'draw-items :github t
            :info (lambda (board) (github-info board))
            :bindings *item-bindings*))

;;; Issues

(defun chain-path (chain number)
  (append (mapcar #'first chain) (list number)))

(defun full-chains (rows)
  "Hash of (FORGE-KEY . NUMBER) -> the whole chain above each of ROWS, the
topmost first. A chain cut short by the depth fetched goes on through the
links the other chains know."
  (let ((parent (make-hash-table :test 'equal))   ; (FORGE-KEY . NUMBER) -> the entry of its parent
        (chains (make-hash-table :test 'equal)))
    (dolist (row rows)
      (let ((chain (issue-chain (trow-forge row) (trow-number row)))
            (key (forge-key (trow-forge row))))
        (when chain
          (loop for (above below) on (append (issue-chain-chain chain) (list (list (trow-number row))))
                while below
                do (setf (gethash (cons key (first below)) parent) above)))))
    (dolist (row rows chains)
      (let ((key (forge-key (trow-forge row))))
        (setf (gethash (cons key (trow-number row)) chains)
              (loop for entry = (gethash (cons key (trow-number row)) parent)
                      then (gethash (cons key (first entry)) parent)
                    for steps from 0 below 20 ; a cycle in bad data must end
                    while entry
                    collect entry into above
                    finally (return (nreverse above))))))))

(defun issue-groups (board)
  "((LABEL KEY TROW ...) ...): your issues under the issue at the top of their
chain, with the issues between as rows of their own."
  (let* ((issue-rows (loop for (nil nil . rows) in (tree-groups board)
                           append (remove :issue rows :key #'trow-kind :test-not #'eq)))
         (chains (full-chains issue-rows))
         (groups '()))
    (dolist (row issue-rows)
      (let* ((chain (issue-chain (trow-forge row) (trow-number row)))
             (above (gethash (cons (forge-key (trow-forge row)) (trow-number row)) chains))
             (root (first above))
             (key (if root
                      (list :epic (forge-key (trow-forge row)) (first root))
                      (list :loose (forge-key (trow-forge row)))))
             (label (if root
                        (format nil "~@[~A ~]#~D ~A~@[ · ~A~]" (third root) (first root) (second root)
                                (and (fifth root) (plusp (fifth root))
                                     (format nil "~D of ~D done" (or (fourth root) 0) (fifth root))))
                        (format nil "~A · no parent issue" (repo-label (trow-forge row)))))
             (cell (assoc key groups :test #'equal)))
        (when chain (setf (trow-type row) (issue-chain-type chain)))
        (unless cell
          (setf cell (list key label))
          (push cell groups))
        (setf (cddr cell) (append (cddr cell) (list (cons (rest above) row))))))
    ;; An issue of yours at the top of others' chains is their group's header.
    (setf groups (reverse groups))
    (loop for (key label . entries) in groups
          for kept = (if (eq (first key) :loose)
                         (remove-if (lambda (entry)
                                      (assoc (list :epic (forge-key (trow-forge (cdr entry))) (trow-number (cdr entry)))
                                             groups :test #'equal))
                                    entries)
                         entries)
          when kept collect (list* label key (issue-tree-rows kept)))))

(defun issue-tree-rows (entries)
  "Rows for ENTRIES, ((CHAIN-BELOW-ROOT . TROW) ...): each issue under the
issues between it and the root, those shown once, as :PARENT rows."
  (let ((sorted (stable-sort (copy-list entries)
                             (lambda (a b)
                               (let ((pa (chain-path (car a) (trow-number (cdr a))))
                                     (pb (chain-path (car b) (trow-number (cdr b)))))
                                 (loop for x in pa for y in pb
                                       unless (eql x y) return (< x y)
                                       finally (return (< (length pa) (length pb))))))))
        (shown '())
        (rows '()))
    (dolist (entry sorted)
      (destructuring-bind (chain . row) entry
        (loop for (number title type done total) in chain
              for depth from 0
              unless (member number shown)
                do (push number shown)
                   (push (make-trow :key (list :parent (forge-key (trow-forge row)) number) :kind :parent
                                    :forge (trow-forge row) :number number :title title :type type
                                    :url (forge-url (trow-forge row) :issue number) :depth depth
                                    :note (and total (plusp total) (format nil "~D of ~D done" (or done 0) total))
                                    :note-sgr "2")
                         rows))
        (setf (trow-depth row) (length chain))
        (unless (member (trow-number row) shown)
          (push (trow-number row) shown)
          (push row rows))))
    (nreverse rows)))

(defun issues-rows (board)
  (item-rows board (issue-groups board)))

(defun issues-info (board)
  (let ((errors (remove nil (mapcar (lambda (host) (second (cache-get *issue-chains* host)))
                                    (tree-hosts board))))
        (loading (some (lambda (host) (null (cache-get *issue-chains* host))) (tree-hosts board))))
    (github-info board (cond (errors (format nil "issue parents: ~A" (first errors)))
                             (loading "loading issue parents…")))))

(register-view
 (make-view :id :issues :label "issues"
            :doc "your issues under the epics and features above them, each with its PR and agents"
            :rows #'issues-rows :draw #'draw-items :github t :info #'issues-info
            :bindings *item-bindings*))

;;; Sessions

(defun sessions-rows (board)
  "Live and recently ended agents by cost, then the sessions that ended before."
  (let* ((agents (remove-if-not (lambda (agent)
                                  (matches-filter-p board (ag-name agent) (agent-label agent) (agent-where agent)))
                                (bd-agents board)))
         (by-cost (stable-sort (sorted-agents agents) #'> :key (lambda (agent) (or (agent-cost agent) 0))))
         (live-ids (mapcar #'ag-session-id (bd-agents board)))
         (closed (remove-if (lambda (closed)
                              (or (member (closed-session-id closed) live-ids :test #'equal)
                                  (not (matches-filter-p board (closed-session-name closed)
                                                         (closed-session-title closed)
                                                         (closed-session-cwd closed)))))
                            (closed-sessions))))
    (append (and by-cost
                 (cons (list :header nil "SESSIONS" (length by-cost)
                             (reduce #'+ by-cost :key (lambda (agent) (or (agent-cost agent) 0))))
                       (mapcar (lambda (agent) (list :agent agent)) by-cost)))
            (and closed
                 (cons (list :header nil "ENDED BEFORE · U reopens" (length closed)
                             (reduce #'+ closed :key (lambda (c) (or (closed-session-cost c) 0))))
                       (mapcar (lambda (closed) (list :closed closed)) closed))))))

(defun model-short (model)
  (and model (remove-prefix "claude-" model)))

(defun draw-sessions (board rows cols height now)
  (let ((index (cursor-index board rows))
        (lines '())
        (name-width 26) (cost-width 8) (context-width 8) (model-width 14) (age-width 6))
    (scroll-to board index height)
    (loop for row from 0 below height
          for i = (+ (bd-top board) row)
          for item = (nth i rows)
          for selected = (eql i index)
          for label-width = (max 10 (- cols 4 name-width cost-width context-width model-width age-width 6))
          do (push
              (case (first item)
                ((nil) "")
                (:header
                 (fit-spans-to-width
                  (list (cons (format nil " ~A" (third item)) "1")
                        (cons (format nil "  ~D · ~A" (fourth item) (format-cost (fifth item))) "2"))
                  cols))
                (:agent
                 (let* ((agent (second item))
                        (usage (ag-usage agent)))
                   (fit-spans-to-width
                    (list (cons (if selected "▶" " ") nil)
                          (cons (state-mark (ag-state agent)) (state-color (ag-state agent)))
                          (cons " " nil)
                          (cons (fit-to-width (agent-display-name agent) name-width) "1")
                          (cons " " nil)
                          (cons (fit-to-width (one-line (agent-label agent) 300) label-width) nil)
                          (cons " " nil)
                          (cons (fit-to-width (format-cost (agent-cost agent)) cost-width) "33")
                          (cons (fit-to-width (format-tokens (agent-context agent)) context-width) nil)
                          (cons (fit-to-width (or (and usage (model-short (usage-total-model usage))) "")
                                              model-width)
                                "2")
                          (cons (short-age (- now (ag-state-since agent))) "2"))
                    cols (and selected "7"))))
                (:closed
                 (let ((closed (second item)))
                   (fit-spans-to-width
                    (list (cons (if selected "▶" " ") nil)
                          (cons "×" "2")
                          (cons " " nil)
                          (cons (fit-to-width (or (closed-session-name closed) (subseq (closed-session-id closed) 0 8))
                                              name-width)
                                "2")
                          (cons " " nil)
                          (cons (fit-to-width (one-line (or (closed-session-title closed) "") 300) label-width) nil)
                          (cons " " nil)
                          (cons (fit-to-width (format-cost (closed-session-cost closed)) cost-width) "2")
                          (cons (fit-to-width (abbreviate-home (or (closed-session-cwd closed) "")) (+ context-width model-width))
                                "2")
                          (cons (if (closed-session-closed-at closed)
                                    (short-age (- now (closed-session-closed-at closed)))
                                    "")
                                "2"))
                    cols (and selected "7")))))
              lines))
    (nreverse lines)))

(defun selected-closed (board rows)
  (let ((row (selected-row board rows)))
    (case (first row)
      (:closed (second row))
      (:agent (closed-of-agent (second row))))))

(register-view
 (make-view :id :sessions :label "sessions"
            :doc "what each session costs at API list prices and how full its context is, then ended sessions to reopen"
            :rows #'sessions-rows :draw #'draw-sessions
            :info (lambda (board)
                    (format nil "~A for the live ones · cost alerts at ~{$~A~^, ~}"
                            (format-cost (reduce #'+ (live-agents board) :key (lambda (a) (or (agent-cost a) 0))))
                            (agents-option :cost-alerts *cost-alerts*)))
            :bindings
            (list
             (bind '(:enter) "enter" "jump to a live agent and leave; reopen an ended session"
                   :hint (lambda (board row agent)
                           (declare (ignore board))
                           (cond ((eq (first row) :closed) "enter reopen")
                                 ((and agent (eq (ag-state agent) :gone)) "enter reopen")
                                 (agent "enter jump")))
                   :action (lambda (board rows row agent)
                             (if (or (eq (first row) :closed) (and agent (eq (ag-state agent) :gone)))
                                 (progn (board-reopen board (selected-closed board rows)) nil)
                                 (board-jump board agent t))))
             (bind '(#\U) "U" "reopen the selected ended session in a new pane (claude --resume)"
                   :action (lambda (board rows row agent)
                             (declare (ignore row agent))
                             (board-reopen board (selected-closed board rows))
                             nil))
             (bind '(#\g) "g" "jump to the agent and stay"
                   :action (lambda (board rows row agent)
                             (declare (ignore rows row))
                             (board-jump board agent nil)
                             nil)))))
