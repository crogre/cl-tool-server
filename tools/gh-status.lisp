(in-package #:tool-server-user)

;;; gh-status: your GitHub work at a glance, on the agents board's framework
;;; with views of its own. Everything comes from github.lisp's caches, which
;;; the agents board shares, so having both open costs no extra requests.
;;;
;;;  - prs: your open PRs grouped by what each needs next, a line each with its
;;;    review, check counts, threads waiting on you, conflicts, age and issue;
;;;  - issues: your issues under the epics above them, with their state,
;;;    progress and the PRs that close them. Closed epics are left out, and a
;;;    closed issue shows only while the epic nearest above it is open;
;;;  - reviews: PRs that ask your review, yours or your teams', and others'
;;;    PRs with threads that wait on your reply.
;;;
;;; Numbers are links (OSC 8), which Ghostty and other terminals open on a click.

(defvar *gh-views* '() "gh-status's views, in the order Tab steps through them.")

(defparameter *pr-groups* '(:next :reply :changes :ci :conflicts :merge :waiting :draft)
  "The groups of the prs view, in order: what the context file says waits on
you, then the focus view's.")

;;; Cells

(defun link (text sgr url)
  (cons text (link-style sgr url)))

(defun pad-spans (spans width)
  "SPANS cut or padded to WIDTH columns, then a space."
  (append (clip-spans spans width) (list (cons " " nil))))

(defun ref-span (number url &optional (sgr "1"))
  (link (format nil "#~D" number) sgr url))

(defun pr-ref-span (pr)
  "PR's number as a link, dim for a draft."
  (ref-span (pr-info-number pr) (pr-info-url pr) (if (pr-info-draft pr) "2" "1")))

(defun title-span (pr)
  "PR's title, dim for a draft."
  (cons (one-line (pr-info-title pr) 300) (and (pr-info-draft pr) "2")))

(defun age-text (iso now)
  (let ((then (and iso (iso-8601-seconds iso))))
    (if then (short-age (max 0 (- now then))) "")))

(defun review-spans (pr)
  "Where PR's review stands: draft, changes requested, approved (and what
approvals it still lacks), asked of whom, or nobody."
  (let ((decision (pr-info-review-decision pr))
        (approved (reviewers-in pr "APPROVED"))
        (changes (reviewers-in pr "CHANGES_REQUESTED"))
        (lacking (approval-detail pr)))
    (cond ((pr-info-draft pr) (list (cons "◌ draft" "2")))
          ((or (equal decision "CHANGES_REQUESTED") (and changes (not (equal decision "APPROVED"))))
           (list (cons (format nil "✎ ~{~A~^ ~}" (or changes '("changes"))) "31")))
          (lacking
           (cons (cons lacking "33")
                 (and approved (list (cons (format nil " ✔ ~{~A~^ ~}" approved) "32")))))
          ((or approved (pr-ready-p pr))
           (list (cons (format nil "✔ ~{~A~^ ~}" (or approved '("approved"))) "32")))
          ((pr-info-reviewers pr) (list (cons (format nil "? ~{~A~^ ~}" (pr-info-reviewers pr)) "33")))
          (t (list (cons "· no review" "2"))))))

(defun approval-span (pr)
  "One character for how far PR is with the approvals its rules ask for:
○ none, ◔ ◑ ◕ part of the way, ● all; blank while unknown."
  (multiple-value-bind (have need) (pr-approvals pr)
    (cond ((pr-info-draft pr) (cons "◌" "2"))
          ((or (null need) (zerop need)) (cons " " nil))
          ((>= have need) (cons "●" "32"))
          ((zerop have) (cons "○" "33"))
          (t (let ((part (/ have need)))
               (cons (cond ((< part 1/2) "◔") ((= part 1/2) "◑") (t "◕")) "33"))))))

(defun approval-detail (pr)
  "The teams whose approval PR still lacks, for the review cell, or NIL."
  (let ((missing (nth-value 2 (pr-approvals pr))))
    (and missing (format nil "needs ~{~A~^, ~}" missing))))

(defun checks-spans (pr)
  "PR's checks as counts, failures first: ✗2 …4 ✓30."
  (let ((counts (pr-info-check-counts pr)))
    (if counts
        (destructuring-bind (&key passed failed pending &allow-other-keys) counts
          (or (remove nil (list (and (plusp failed) (cons (format nil "✗~D " failed) "31"))
                                (and (plusp pending) (cons (format nil "…~D " pending) "33"))
                                (and (plusp passed) (cons (format nil "✓~D" passed) "32"))))
              (list (cons "skipped" "2"))))
        (let ((text (checks-text pr)))
          (list (cons (or text "–") (checks-sgr text)))))))

(defun threads-span (pr viewer)
  (let ((waiting (length (waiting-threads pr viewer))))
    (cons (if (plusp waiting) (format nil "💬~D" waiting) "") "31")))

(defun conflict-span (pr)
  (if (equal (pr-info-mergeable pr) "CONFLICTING") (cons "⚠" "31") (cons "" nil)))

(defun pr-state-glyph (pr)
  "A glyph and SGR for PR's state: ◌ draft, ● open, ✔ merged, ✗ closed."
  (let ((state (pr-info-state pr)))
    (cond ((equal state "MERGED") (values "✔" "35"))
          ((equal state "CLOSED") (values "✗" "2"))
          ((pr-info-draft pr) (values "◌" "2"))
          (t (values "●" "32")))))

(defun freshest-pr (pr)
  "The cached details of PR if there are any, as they are fresher than an issue's list."
  (or (and (pr-info-forge pr) (pr-details (pr-info-forge pr) (pr-info-number pr))) pr))

(defun pr-list-spans (prs)
  "#N and its state glyph for each of PRS, as links."
  (loop for pr in (mapcar #'freshest-pr prs)
        append (multiple-value-bind (glyph sgr) (pr-state-glyph pr)
                 (list (ref-span (pr-info-number pr) (pr-info-url pr) nil)
                       (cons glyph sgr)
                       (cons " " nil)))))

(defun agent-spans (row)
  "The first agent on ROW, if any, and how many more."
  (let ((agents (trow-agents row)))
    (when agents
      (let ((agent (first agents)))
        (list (cons (state-mark (ag-state agent)) (state-color (ag-state agent)))
              (cons (format nil " ~A" (or (ag-name agent) "agent")) "2")
              (cons (if (rest agents) (format nil " +~D" (length (rest agents))) "") "2"))))))

(defun gh-context (board)
  "The context file's WORK-CONTEXT for BOARD's first host, or NIL."
  (let ((host (first (tree-hosts board))))
    (and host (work-context host))))

(defun note-spans (note &optional activity)
  "What NOTE, a CONTEXT-NOTE, expects of you, to lead an item's title: bold
when it waits on you, dim with whom it waits on otherwise, and marked stale
when written before ACTIVITY, the item's last change on GitHub."
  (when (and note (context-note-next-me note))
    (let ((stale (note-stale-p note activity))
          (mine (note-mine-p note)))
      (append (and stale (list (cons "stale " "33")))
              (unless mine (list (cons (format nil "⧗~A " (or (context-note-waiting-on note) "?")) "2")))
              (list (cons (one-line (context-note-next-me note) 100) (cond ((not mine) "2") (stale "33") (t "1;33")))
                    (cons " · " "2"))))))

(defun columns (cols selected prefix fixed title tail &optional (tail-max 24))
  "A row's line: the cursor and PREFIX, FIXED cells ((SPANS . WIDTH) ...), TITLE
in the room left, then TAIL spans, at most TAIL-MAX wide."
  (let* ((lead (list (cons (if selected "▶ " "  ") nil) (cons (or prefix "") "2")))
         (tail-width (min tail-max (spans-width tail)))
         (room (max 10 (- cols (spans-width lead) (reduce #'+ fixed :key (lambda (cell) (1+ (cdr cell))))
                          tail-width 2))))
    (fit-spans-to-width
     (append lead
             (loop for (spans . width) in fixed append (pad-spans spans width))
             (clip-spans title room)
             (list (cons " " nil))
             (clip-spans tail tail-width))
     cols (and selected "7"))))

(defun draw-gh-rows (board rows cols height line)
  "Body lines: group headers, and each item drawn by LINE, a function of the
row, the width and whether it is selected."
  (let ((index (cursor-index board rows))
        (lines '()))
    (scroll-to board index height)
    (loop for row from 0 below height
          for i = (+ (bd-top board) row)
          for item = (nth i rows)
          for selected = (eql i index)
          do (push (cond ((null item) "")
                         ((eq (first item) :group)
                          (fit-spans-to-width
                           (list (cons (if selected "▶" " ") nil)
                                 (cons (if (member (second item) (bd-folded board) :test #'equal) "▸ " "▾ ") "2")
                                 (cons (third item) "1")
                                 (cons (format nil "  ~D" (fourth item)) "2"))
                           cols (and selected "7")))
                         (t (funcall line (second item) cols selected)))
                   lines))
    (nreverse lines)))

;;; PRs

(defun gh-work-items (board)
  (board-work-items board))

(defun prs-groups (board)
  "((LABEL KEY TROW ...) ...): your open PRs by what each needs next."
  (let ((agents (remove-if #'subagent-p (live-agents board)))
        (context (gh-context board))
        (groups (mapcar #'list *pr-groups*)))
    (dolist (items (gh-work-items board))
      (let ((viewer (work-items-viewer items)))
        (dolist (pr (remove-if-not (lambda (pr) (pr-passes-p board pr)) (work-items-yours items)))
          (let* ((note (context-note context (pr-info-forge pr) (pr-info-number pr)))
                 (cell (assoc (if (note-mine-p note) :next (focus-group-of pr viewer)) groups)))
            (when cell
              (let ((row (pr-trow board pr (pr-agents agents pr))))
                (setf (trow-info row) viewer (trow-note row) note)
                (push row (cdr cell))))))))
    (loop for (id . rows) in groups
          when rows
            collect (list* (or (second (assoc id *focus-groups*)) "NEXT FROM YOU") (list :gh id)
                           (sort (nreverse rows) #'string> :key (lambda (row) (or (pr-info-updated-at (trow-pr row)) "")))))))

(defun prs-rows (board)
  (item-rows board (prs-groups board)))

(defun pr-line (row cols selected)
  (let* ((pr (trow-pr row))
         (now (unix-now))
         (issue (first (pr-info-closing pr))))
    (columns cols selected nil
             (list (cons (list (pr-ref-span pr)) 6)
                   (cons (list (approval-span pr)) 1)
                   (cons (review-spans pr) 26)
                   (cons (checks-spans pr) 13)
                   (cons (list (threads-span pr (trow-info row))) 4)
                   (cons (list (conflict-span pr)) 1)
                   (cons (list (cons (age-text (pr-info-updated-at pr) now) "2")) 4)
                   (cons (if issue
                             (list (ref-span (car issue) (forge-url (pr-info-forge pr) :issue (car issue)) "36"))
                             (list (cons "–" "2")))
                         6))
             (pr-title-spans row pr)
             (agent-spans row))))

(defun pr-title-spans (row pr)
  "ROW's note, then the author when it is someone else's PR, then PR's title."
  (append (note-spans (trow-note row) (pr-info-updated-at pr))
          (list (cons (if (string-equal (or (pr-info-author pr) "") (or (trow-info row) ""))
                          ""
                          (format nil "@~A " (pr-info-author pr)))
                      "36")
                (title-span pr))))

(defun prs-badge (board)
  "How many of your PRs need you: replies, changes, CI or conflicts."
  (let ((count (loop for (nil (nil id) . rows) in (prs-groups board)
                     when (member id '(:reply :changes :ci :conflicts)) sum (length rows))))
    (and (plusp count) (format nil "~D" count))))

;;; Issues

(defun epic-p (type) (equal type "Epic"))

(defun issue-shown-p (issue above)
  "Whether ISSUE, an ISSUE-CHAIN with the chain ABOVE it, belongs in the view:
open ones do; a closed one only while the epic nearest above it is open."
  (cond ((equal (issue-chain-state issue) "OPEN") t)
        ((epic-p (issue-chain-type issue)) nil)
        (t (let ((epic (find-if #'epic-p (reverse above) :key #'third)))
             (and epic (equal (sixth epic) "OPEN"))))))

(defun issue-agents (agents forge number prs)
  "Those of AGENTS on issue NUMBER of FORGE or on one of its PRS."
  (sorted-agents
   (remove-if-not (lambda (agent)
                    (or (and (same-forge-p agent forge) (eql (ag-issue agent) number))
                        (some (lambda (pr) (agent-on-pr-p agent forge (pr-info-number pr))) prs)))
                  agents)))

(defun issue-trow (board issue agents)
  (let* ((forge (issue-chain-forge issue))
         (prs (mapcar #'freshest-pr (issue-chain-prs issue)))
         (branches (remove nil (mapcar #'pr-info-head-ref prs))))
    (make-trow :key (list :issue (forge-key forge) (issue-chain-number issue)) :kind :issue :forge forge
               :number (issue-chain-number issue) :title (issue-chain-title issue) :url (issue-chain-url issue)
               :type (issue-chain-type issue) :info issue :branch (first branches)
               :pr (find "OPEN" prs :key #'pr-info-state :test #'equal)
               :worktree (or (worktree-for board forge branches) (any-worktree board forge))
               :agents (issue-agents agents forge (issue-chain-number issue) prs))))

(defun parent-trow (forge entry depth)
  "A row for ENTRY, (NUMBER TITLE TYPE DONE TOTAL STATE URL), an issue above yours."
  (destructuring-bind (number title type &optional done total state url) entry
    (declare (ignore done total state))
    (make-trow :key (list :parent (forge-key forge) number) :kind :parent :forge forge
               :number number :title title :type type :depth depth :info entry
               :url (or url (forge-url forge :issue number)))))

(defun issues-groups (board)
  "((LABEL KEY TROW ...) ...): your issues under the issue at the top of their
chain, with the issues between as rows of their own."
  (let ((agents (remove-if #'subagent-p (live-agents board)))
        (groups '()))
    (dolist (host (tree-hosts board))
      (let* ((issues (issue-chains-of host))
             (context (gh-context board))
             (rows (mapcar (lambda (issue)
                             (let ((row (issue-trow board issue agents)))
                               (setf (trow-note row) (context-note context (trow-forge row) (trow-number row)))
                               row))
                           issues))
             (chains (full-chains rows))
             (roots (make-hash-table :test 'equal)))
        ;; The issues at the top of a chain, so one of yours there heads its group.
        (loop for row in rows
              do (let ((above (gethash (cons (forge-key (trow-forge row)) (trow-number row)) chains)))
                   (when above (setf (gethash (cons (forge-key (trow-forge row)) (first (first above))) roots) t))))
        (loop for row in rows
              for issue = (trow-info row)
              for forge = (trow-forge row)
              for above = (gethash (cons (forge-key forge) (trow-number row)) chains)
              for heads = (and (null above) (gethash (cons (forge-key forge) (trow-number row)) roots))
              when (and (issue-shown-p issue above) (not heads) (issue-passes-p board issue))
                do (let* ((root (first above))
                          (key (if root (list :epic (forge-key forge) (first root)) (list :loose (forge-key forge))))
                          (cell (assoc key groups :test #'equal)))
                     (unless cell
                       (setf cell (list key (issue-group-label forge root rows)))
                       (push cell groups))
                     (setf (cddr cell) (append (cddr cell) (list (cons (rest above) row))))))))
    ;; Epics first, by number; the issues without one last.
    (loop for (key label . entries) in (stable-sort (reverse groups) #'<
                                                    :key (lambda (group)
                                                           (if (eq (first (first group)) :loose)
                                                               most-positive-fixnum
                                                               (third (first group)))))
          collect (list* label key (issue-rows entries (gh-context board))))))

(defun issue-group-label (forge root rows)
  "The heading of the group under ROOT, a chain entry, or of the issues without one."
  (if root
      (destructuring-bind (number title type &optional done total state url) root
        (declare (ignore url))
        (let ((mine (find number rows :key #'trow-number)))
          (format nil "~A #~D ~A~@[ · ~A~]~:[~; · closed~]~:[~; · yours~]"
                  (type-letter type) number title
                  (and total (plusp total) (format nil "~D/~D done" (or done 0) total))
                  (equal state "CLOSED") mine)))
      (format nil "~A · no epic" (repo-label forge))))

(defun issue-rows (entries &optional context)
  "Rows for ENTRIES, ((CHAIN-BELOW-ROOT . TROW) ...): each issue under the
issues between it and the root, those shown once, in the order of their numbers."
  (let ((sorted (stable-sort (copy-list entries)
                             (lambda (a b)
                               (let ((pa (chain-path (car a) (trow-number (cdr a))))
                                     (pb (chain-path (car b) (trow-number (cdr b)))))
                                 (loop for x in pa for y in pb
                                       unless (eql x y) return (< x y)
                                       finally (return (< (length pa) (length pb))))))))
        (shown '())
        (rows '()))
    (dolist (entry sorted (nreverse rows))
      (destructuring-bind (chain . row) entry
        (loop for parent in chain
              for depth from 0
              unless (member (first parent) shown)
                do (push (first parent) shown)
                   (let ((above (parent-trow (trow-forge row) parent depth)))
                     (setf (trow-note above) (context-note context (trow-forge row) (first parent)))
                     (push above rows)))
        (setf (trow-depth row) (length chain))
        (unless (member (trow-number row) shown)
          (push (trow-number row) shown)
          (push row rows))))))

(defun issues-rows (board)
  (item-rows board (issues-groups board)))

(defun type-letter (type)
  (cond ((null type) "·") ((epic-p type) "E") (t (subseq type 0 1))))

(defun type-sgr (type)
  (cond ((epic-p type) "1;35") ((equal type "Feature") "36") ((equal type "Bug") "31") (t "34")))

(defun issue-flag-spans (issue prs)
  "A hint for ISSUE: ⚑ when it is open and every PR that closes it is merged."
  (and (equal (issue-chain-state issue) "OPEN") prs
       (every (lambda (pr) (equal (pr-info-state pr) "MERGED")) prs)
       (list (cons "⚑ all merged " "33"))))

(defun issue-line (row cols selected)
  (let* ((parent (eq (trow-kind row) :parent))
         (info (trow-info row)))
    (multiple-value-bind (state done total prs)
        (if parent
            (values (sixth info) (fourth info) (fifth info) '())
            (values (issue-chain-state info) (issue-chain-done info) (issue-chain-total info)
                    (mapcar #'freshest-pr (issue-chain-prs info))))
      (let ((closed (equal state "CLOSED")))
        (columns cols selected (trow-prefix row)
                 (list (cons (list (cons (type-letter (trow-type row)) (type-sgr (trow-type row)))) 1)
                       (cons (list (ref-span (trow-number row) (trow-url row) (if parent "2" "1"))) 6)
                       (cons (list (cond ((null state) (cons "" nil))
                                         (closed (cons "✔" "35"))
                                         (t (cons "●" "32"))))
                             1)
                       (cons (list (cons (if (and total (plusp total)) (format nil "~D/~D" (or done 0) total) "")
                                         "2"))
                             5))
                 (append (note-spans (trow-note row))
                         (list (cons (one-line (trow-title row) 300) (cond (closed "2;9") (parent "2")))))
                 (append (and (not parent) (issue-flag-spans info prs))
                         (pr-list-spans prs)
                         (agent-spans row))
                 (max 24 (floor cols 4)))))))

(defun filters-text (board &optional (done t))
  "The active filters, for a view's top bar, such as \"label X · Sprint 15\", or NIL."
  (let* ((sprint (board-option board :sprint))
         (parts (remove nil (list (let ((label (board-option board :label))) (and label (format nil "label ~A" label)))
                                  (cond ((eq sprint :none) "no sprint") (sprint sprint))
                                  (and done (board-option board :hide-done) "done hidden")))))
    (and parts (format nil "~{~A~^ · ~}" parts))))

(defun pr-issues (board pr)
  "Your issues PR is linked to: those it closes, and those that name it as closing them."
  (let ((key (forge-key (pr-info-forge pr))))
    (remove-if-not (lambda (issue)
                     (and (equal (forge-key (issue-chain-forge issue)) key)
                          (or (assoc (issue-chain-number issue) (pr-info-closing pr))
                              (find (pr-info-number pr) (issue-chain-prs issue) :key #'pr-info-number))))
                   (board-issues board))))

(defun pr-passes-p (board pr)
  "Whether PR passes the label and sprint filters: by its own labels or its
issues', and by its issues' sprints."
  (let ((label (board-option board :label))
        (sprint (board-option board :sprint)))
    (or (and (null label) (null sprint))
        (let ((issues (pr-issues board pr)))
          (and (or (null label)
                   (member label (pr-info-labels pr) :test #'string=)
                   (some (lambda (issue) (member label (issue-chain-labels issue) :test #'string=)) issues))
               (cond ((null sprint) t)
                     ((eq sprint :none) (notany #'issue-chain-sprints issues))
                     (t (some (lambda (issue) (member sprint (issue-chain-sprints issue) :key #'first :test #'string=))
                              issues))))))))

(defun prs-info (board)
  (github-info board (filters-text board nil)))

(defun issues-info (board)
  (let* ((hosts (tree-hosts board))
         (errors (remove nil (mapcar (lambda (host) (nth-value 1 (issue-chains-of host))) hosts)))
         (loading (some (lambda (host) (null (cache-get *issue-chains* host))) hosts))
         (filters (filters-text board)))
    (github-info board (let ((parts (remove nil (list filters
                                                      (cond (errors (format nil "issues: ~A" (first errors)))
                                                            (loading "loading issues…"))))))
                         (and parts (format nil "~{~A~^ · ~}" parts))))))

;;; Filters of the issues view: done issues, a label, a sprint

(defun issue-passes-p (board issue)
  "Whether ISSUE passes the issues view's filters."
  (let ((label (board-option board :label))
        (sprint (board-option board :sprint)))
    (and (not (and (board-option board :hide-done) (equal (issue-chain-state issue) "CLOSED")))
         (or (null label) (member label (issue-chain-labels issue) :test #'string=))
         (cond ((null sprint) t)
               ((eq sprint :none) (null (issue-chain-sprints issue)))
               (t (member sprint (issue-chain-sprints issue) :key #'first :test #'string=))))))

(defun board-issues (board)
  (loop for host in (tree-hosts board) append (issue-chains-of host)))

(defun open-label-sets (board)
  "The labels of each open issue of yours, and of each of your open PRs."
  (append (loop for issue in (board-issues board)
                unless (equal (issue-chain-state issue) "CLOSED") collect (issue-chain-labels issue))
          (loop for items in (gh-work-items board)
                append (mapcar #'pr-info-labels (work-items-yours items)))))

(defun popular-labels (label-sets &optional (prefixes (agents-option :priority-label-prefixes '())) (limit 9))
  "((NAME . COUNT) ...) of the labels in LABEL-SETS, the label lists of open
items, worth filtering on: not those every item has; those that start with one
of PREFIXES first (the config's :priority-label-prefixes, such as (\"BW\")),
then the most used."
  (let ((open label-sets)
        (counts (make-hash-table :test 'equal)))
    (dolist (labels open)
      (dolist (label (remove-duplicates labels :test #'equal)) (incf (gethash label counts 0))))
    (let ((labels (loop for label being the hash-keys of counts using (hash-value count)
                        when (< count (length open)) collect (cons label count))))
      (flet ((bw-p (label) (some (lambda (prefix) (uiop:string-prefix-p prefix label)) prefixes)))
        (subseq (sort labels (lambda (a b)
                               (cond ((and (bw-p (car a)) (not (bw-p (car b)))) t)
                                     ((and (bw-p (car b)) (not (bw-p (car a)))) nil)
                                     ((/= (cdr a) (cdr b)) (> (cdr a) (cdr b)))
                                     (t (string< (car a) (car b))))))
                0 (min limit (length labels)))))))

(defun date-seconds (date)
  "Unix time of a YYYY-MM-DD DATE, or NIL."
  (ignore-errors
   (- (encode-universal-time 0 0 0 (parse-integer date :start 8 :end 10) (parse-integer date :start 5 :end 7)
                             (parse-integer date :start 0 :end 4) 0)
      #.(encode-universal-time 0 0 0 1 1 1970 0))))

(defun sprint-when (sprint now)
  "Whether SPRINT, (TITLE START DAYS PROJECT), is :CURRENT, :NEXT (to come) or :PAST at NOW."
  (let ((start (date-seconds (or (second sprint) ""))))
    (cond ((null start) :past)
          ((> start now) :next)
          ((< now (+ start (* 86400 (or (third sprint) 0)))) :current)
          (t :past))))

(defun known-sprints (issues now &optional (limit 8))
  "The sprints of ISSUES, one each by title: the current first, then those to
come, soonest first, then the past, latest first; as (TITLE . WHEN)."
  (let ((sprints '()))
    (dolist (issue issues)
      (dolist (sprint (issue-chain-sprints issue))
        (unless (assoc (first sprint) sprints :test #'string=)
          (push (list (first sprint) (sprint-when sprint now) (or (second sprint) "")) sprints))))
    (let ((ordered (append (remove :current sprints :key #'second :test-not #'eq)
                           (sort (remove :next sprints :key #'second :test-not #'eq) #'string< :key #'third)
                           (sort (remove :past sprints :key #'second :test-not #'eq) #'string> :key #'third))))
      (mapcar (lambda (sprint) (cons (first sprint) (second sprint)))
              (subseq ordered 0 (min limit (length ordered)))))))

(defun choose-label (board)
  (let ((labels (popular-labels (open-label-sets board))))
    (board-choose board
                  (format nil "label: ~{~A~^  ~}  0 any" (loop for (name . count) in labels for i from 1
                                                              collect (format nil "~D ~A (~D)" i name count)))
                  (cons (cons #\0 (lambda () (setf (board-option board :label) nil)))
                        (loop for (name) in labels for i from 1
                              collect (let ((name name))
                                        (cons (digit-char i) (lambda () (setf (board-option board :label) name)))))))))

(defun choose-sprint (board)
  (let ((sprints (known-sprints (board-issues board) (unix-now))))
    (board-choose board
                  (format nil "sprint: ~{~A~^  ~}  n none  0 any"
                          (loop for (title . when) in sprints for i from 1
                                collect (format nil "~D ~A~:[~; (current)~]" i title (eq when :current))))
                  (list* (cons #\0 (lambda () (setf (board-option board :sprint) nil)))
                         (cons #\n (lambda () (setf (board-option board :sprint) :none)))
                         (loop for (title) in sprints for i from 1
                               collect (let ((title title))
                                         (cons (digit-char i) (lambda () (setf (board-option board :sprint) title)))))))))

(defparameter *label-sprint-bindings*
  (list
   (bind '(#\l) "l" "filter on a label: those of :priority-label-prefixes first, then the most used (0 for any)" :hint "l label"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (choose-label board)
                   nil))
   (bind '(#\S) "S" "filter on a sprint: the current one first (n for none, 0 for any)" :hint "S sprint"
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (choose-sprint board)
                   nil)))
  "Keys that filter on a label or a sprint, shared by the views that offer them.")

(defparameter *issue-filter-bindings*
  (list*
   (bind '(#\d) "d" "show or hide done issues"
         :hint (lambda (board row agent)
                 (declare (ignore row agent))
                 (if (board-option board :hide-done) "d show done" "d hide done"))
         :action (lambda (board rows row agent)
                   (declare (ignore rows row agent))
                   (setf (board-option board :hide-done) (not (board-option board :hide-done)))
                   nil))
   *label-sprint-bindings*)
  "Keys of the issues view's filters.")



;;; Reviews

(defun viewer-review (pr viewer)
  "Your latest review of PR: its state and when, or NIL."
  (let ((state (cdr (assoc viewer (pr-info-reviews pr) :test #'string-equal)))
        (at (cdr (assoc viewer (pr-info-reviewed-at pr) :test #'string-equal))))
    (and state (values state at))))

(defun your-review-spans (pr viewer)
  "What you did about PR: nothing yet, or your review and whether commits came after it."
  (multiple-value-bind (state at) (viewer-review pr viewer)
    (let ((newer (and at (pr-info-commit-at pr) (string> (pr-info-commit-at pr) at))))
      (append
       (list (cond ((and (null state) (needs-approval-of-p pr viewer)) (cons "needed" "1;31"))
                   ((null state) (cons "new" "1;33"))
                   ((equal state "APPROVED") (cons "✔ approved" "32"))
                   ((equal state "CHANGES_REQUESTED") (cons "✎ changes" "31"))
                   (t (cons "💬 commented" "2"))))
       (and newer (list (cons " +commits" "33")))))))

(defun size-span (pr)
  (if (pr-info-additions pr)
      (cons (format nil "+~D −~D" (pr-info-additions pr) (or (pr-info-deletions pr) 0)) "2")
      (cons "" nil)))

(defun reviews-groups (board)
  "((LABEL KEY TROW ...) ...): review requests, yours then your teams', then
others' PRs with threads waiting on you."
  (let ((agents (remove-if #'subagent-p (live-agents board)))
        (context (gh-context board))
        (direct '()) (team '()) (drafts '()) (threads '()))
    (dolist (items (gh-work-items board))
      (let ((viewer (work-items-viewer items)))
        (flet ((row (pr)
                 (let ((row (pr-trow board pr (pr-agents agents pr) :kind :review :title (pr-info-title pr))))
                   (setf (trow-info row) viewer
                         (trow-note row) (context-note context (pr-info-forge pr) (pr-info-number pr)))
                   row)))
          (dolist (pr (work-items-reviewing items))
            (cond ((pr-info-draft pr) (push (row pr) drafts))
                  ((member viewer (pr-info-reviewers pr) :test #'string-equal) (push (row pr) direct))
                  (t (push (row pr) team))))
          (dolist (pr (work-items-involved items))
            (unless (or (member (pr-info-number pr) (work-items-reviewing items) :key #'pr-info-number)
                        (pr-mine-p pr viewer)
                        (null (waiting-threads pr viewer)))
              (push (row pr) threads))))))
    (loop for (label key rows) in (list (list "ASKED OF YOU" (list :gh :direct) direct)
                                        (list "ASKED OF YOUR TEAMS" (list :gh :team) team)
                                        (list "THREADS WAITING ON YOU" (list :gh :threads) threads)
                                        (list "DRAFTS ASKING YOUR REVIEW" (list :gh :review-drafts) drafts))
          when rows
            collect (list* label key (sort rows #'string> :key (lambda (row) (or (pr-info-updated-at (trow-pr row)) "")))))))

(defun reviews-rows (board)
  (item-rows board (reviews-groups board)))

(defun review-line (row cols selected)
  (let* ((pr (trow-pr row))
         (viewer (trow-info row))
         (team (unless (member viewer (pr-info-reviewers pr) :test #'string-equal)
                 (format nil "~{~A~^ ~}" (pr-info-review-teams pr)))))
    (columns cols selected nil
             (list (cons (list (pr-ref-span pr)) 6)
                   (cons (list (approval-span pr)) 1)
                   (cons (list (cons (or (pr-info-author pr) "?") (if (pr-info-draft pr) "2" "36"))) 16)
                   (cons (list (cons (or team "") "2")) 12)
                   (cons (list (cons (age-text (pr-info-updated-at pr) (unix-now)) "2")) 4)
                   (cons (checks-spans pr) 13)
                   (cons (list (size-span pr)) 12)
                   (cons (append (list (threads-span pr viewer) (cons " " nil)) (your-review-spans pr viewer)) 22))
             (append (note-spans (trow-note row) (pr-info-updated-at pr)) (list (title-span pr)))
             (agent-spans row))))

(defun reviews-badge (board)
  (let ((count (loop for (nil (nil id) . rows) in (reviews-groups board)
                     when (eq id :direct) sum (length rows))))
    (and (plusp count) (format nil "~D" count))))

;;; Workstreams and decisions, from the context file

(defun context-trow (board agents forge number note &key (depth 0))
  "A row for issue or PR NUMBER of FORGE, as far as it is known, with NOTE."
  (let* ((item (known-item forge number))
         (row (cond ((pr-info-p item) (pr-trow board item (pr-agents agents item)))
                    ((issue-chain-p item) (issue-trow board item agents))
                    (t (make-trow :key (list :item (forge-key forge) number) :kind :item :forge forge :number number
                                  :title "…" :url (forge-url forge :issue number))))))
    (setf (trow-note row) note
          (trow-depth row) depth
          (trow-info row) (if (issue-chain-p item) item (viewer-login forge)))
    row))

(defun context-line (row cols selected)
  "A line for an item of the workstreams or decisions view: kind, number,
repository, state, approvals and checks or progress, the note's age, then
what it expects of you and the title."
  (let* ((pr (and (member (trow-kind row) '(:pr :review)) (trow-pr row)))
         (issue (and (eq (trow-kind row) :issue) (trow-info row)))
         (note (trow-note row)))
    (columns cols selected (trow-prefix row)
             (list (cons (list (cond (pr (cons "P" "35"))
                                     (issue (cons (type-letter (trow-type row)) (type-sgr (trow-type row))))
                                     (t (cons "?" "2"))))
                         1)
                   (cons (list (if pr (pr-ref-span pr) (ref-span (trow-number row) (trow-url row)))) 6)
                   (cons (list (cons (third (trow-forge row)) "2")) 14)
                   (cons (list (cond (pr (multiple-value-bind (glyph sgr) (pr-state-glyph pr) (cons glyph sgr)))
                                     ((null issue) (cons "" nil))
                                     ((equal (issue-chain-state issue) "CLOSED") (cons "✔" "35"))
                                     (t (cons "●" "32"))))
                         1)
                   (cons (cond (pr (cons (approval-span pr) (cons (cons " " nil) (checks-spans pr))))
                               ((and issue (plusp (issue-chain-total issue)))
                                (list (cons (format nil "~D/~D" (issue-chain-done issue) (issue-chain-total issue)) "2")))
                               (t (list (cons "" nil))))
                         15)
                   (cons (list (cons (if note (age-text (context-note-updated note) (unix-now)) "") "2")) 4))
             (append (note-spans note (and pr (pr-info-updated-at pr)))
                     (list (cons (one-line (or (trow-title row) "") 300)
                                 (if (or (and pr (member (pr-info-state pr) '("MERGED" "CLOSED") :test #'equal))
                                         (and issue (equal (issue-chain-state issue) "CLOSED")))
                                     "2" nil))))
             (agent-spans row))))

(defun note-order (a b)
  "Notes that wait on you first, then by number."
  (cond ((and (note-mine-p a) (not (note-mine-p b))) t)
        ((and (note-mine-p b) (not (note-mine-p a))) nil)
        (t (< (context-note-number a) (context-note-number b)))))

(defun workstreams-groups (board)
  "((LABEL KEY TROW ...) ...): each workstream's root on top, then its other items."
  (let ((context (gh-context board))
        (agents (remove-if #'subagent-p (live-agents board))))
    (refresh-context-items context)
    (when context
      (let ((slugs (sort (remove-duplicates
                          (append (mapcar #'workstream-slug (work-context-workstreams context))
                                  (remove nil (mapcar #'context-note-workstream (work-context-notes context))))
                          :test #'equal)
                         #'string<)))
        (loop for slug in slugs
              for stream = (context-workstream context slug)
              for root = (and stream (workstream-root stream))
              for notes = (remove-if-not (lambda (note)
                                           (and (equal (context-note-workstream note) slug)
                                                (not (and root (same-item-p (car root) (cdr root) note)))))
                                         (work-context-notes context))
              for mine = (count-if #'note-mine-p notes)
              collect (list* (format nil "~A~@[ · ~A~]~[~:; · ~:*~D wait on you~]"
                                     slug (and stream (workstream-title stream)) mine)
                             (list :ws slug)
                             (append (and root (list (context-trow board agents (car root) (cdr root)
                                                                   (context-note context (car root) (cdr root)))))
                                     (mapcar (lambda (note)
                                               (context-trow board agents (context-note-forge note) (context-note-number note)
                                                             note :depth (if root 1 0)))
                                             (sort notes #'note-order)))))))))

(defun workstreams-rows (board)
  (item-rows board (workstreams-groups board)))

(defun decisions-groups (board)
  "((LABEL KEY TROW ...) ...): what the context file says waits on you,
decisions and approvals first, newest first."
  (let ((context (gh-context board))
        (agents (remove-if #'subagent-p (live-agents board))))
    (refresh-context-items context)
    (when context
      (let* ((mine (sort (remove-if-not #'note-mine-p (work-context-notes context)) #'string>
                         :key (lambda (note) (or (context-note-updated note) ""))))
             (rows (lambda (notes)
                     (mapcar (lambda (note)
                               (context-trow board agents (context-note-forge note) (context-note-number note) note))
                             notes))))
        (remove nil
                (list (let ((decisions (remove-if-not #'note-decision-p mine)))
                        (and decisions (list* "DECISIONS AND APPROVALS" (list :gh :decisions) (funcall rows decisions))))
                      (let ((rest (remove-if #'note-decision-p mine)))
                        (and rest (list* "OTHER NEXT STEPS OF YOURS" (list :gh :next-steps) (funcall rows rest))))))))))

(defun decisions-rows (board)
  (item-rows board (decisions-groups board)))

(defun decisions-badge (board)
  (let* ((context (gh-context board))
         (count (and context (count-if #'note-decision-p (work-context-notes context)))))
    (and count (plusp count) (format nil "~D" count))))

(defun context-info (board)
  (let* ((path (context-file))
         (context (gh-context board)))
    (github-info board (cond ((null path) "no :context-file in the config")
                             ((null context) (format nil "no ~A yet" (abbreviate-home path)))
                             ((work-context-error context))
                             (t (format nil "context ~A" (age-text (work-context-generated context) (unix-now))))))))

(defun open-ledger (board row)
  "Open the ledger of ROW's item, or of its workstream, with the config's :ledger-command."
  (let* ((context (gh-context board))
         (item (item-of row))
         (path (cond (item (note-ledger context (trow-note item)))
                     ((and (eq (first row) :group) (eq (first (second row)) :ws))
                      (let ((stream (context-workstream context (second (second row)))))
                        (and stream (workstream-ledger stream)))))))
    (if (null path)
        (setf (bd-message board) "No ledger is known for this row")
        (let ((command (append (agents-option :ledger-command '("emacsclient" "-n")) (list (expand-home path)))))
          (setf (bd-message board) (format nil "Opening ~A…" (abbreviate-home path)))
          (make-command-thread
           (lambda ()
             (multiple-value-bind (out ok err) (capture-output command :environment (or *client-environment* (sb-ext:posix-environ)))
               (declare (ignore out))
               (setf (bd-message board)
                     (if ok
                         (format nil "Opened ~A" (abbreviate-home path))
                         (format nil "~A: ~A" (first command) (trim err))))))
           :name "gh-status ledger")))))

(defparameter *ledger-binding*
  (bind '(#\L) "L" "open the ledger the context file names for the item, or for its workstream (the config's :ledger-command, default emacsclient -n)"
        :action (lambda (board rows row agent)
                  (declare (ignore rows agent))
                  (open-ledger board row)
                  nil)))

;;; Acting on PRs: CI, drafts, and subagents through your main session

(defun row-pr (row)
  (let ((item (item-of row))) (and item (trow-pr item))))

(defun mark-work-items-stale (pr)
  "Have the next pass fetch the work items of PR's host again."
  (let ((items (cache-get *work-items* (first (pr-info-forge pr)))))
    (when items (setf (work-items-fetched items) 0))))

(defun trigger-ci-on (board row)
  "Run trigger-ci on the local worktree of ROW's PR, once you say yes."
  (let* ((item (item-of row))
         (pr (row-pr row))
         (dir (and item (trow-worktree item)))
         (branch (and pr (pr-info-head-ref pr))))
    (cond ((null pr) (setf (bd-message board) "No PR here"))
          ((or (null dir) (not (equal (trow-branch item) branch))
               (not (equal dir (worktree-for board (pr-info-forge pr) (list branch)))))
           (setf (bd-message board) (format nil "No local worktree has ~A; create one first (grit w)" branch)))
          (t
           (board-confirm
            board (format nil "trigger-ci on #~D: drop the CI-skip markers of ~A and force-push?" (pr-info-number pr) branch)
            (lambda ()
              (setf (bd-message board) (format nil "trigger-ci on ~A…" branch))
              (make-command-thread
               (lambda ()
                 (multiple-value-bind (done line) (trigger-ci-in (make-worktree :path dir :branch branch))
                   (when done (mark-work-items-stale pr))
                   (setf (bd-message board) (format nil "trigger-ci ~A: ~A" branch line))))
               :name "gh-status trigger-ci")))))))

(defun set-pr-draft (board pr draft)
  "Turn PR into a draft, or with DRAFT NIL mark it ready for review, with gh."
  (destructuring-bind (host owner name) (pr-info-forge pr)
    (setf (bd-message board) (format nil "~:[Marking #~D ready for review~;Turning #~D into a draft~]…"
                                     draft (pr-info-number pr)))
    (make-command-thread
     (lambda ()
       (multiple-value-bind (out ok err)
           (capture-output (append (list "gh" "pr" "ready" (princ-to-string (pr-info-number pr))
                                         "-R" (format nil "~A/~A/~A" host owner name))
                                   (and draft (list "--undo")))
                           :environment (or *client-environment* (sb-ext:posix-environ)))
         (declare (ignore out))
         (when ok
           (setf (pr-info-draft pr) draft)
           (mark-work-items-stale pr))
         (setf (bd-message board)
               (if ok
                   (format nil "#~D is ~:[ready for review~;a draft~] now" (pr-info-number pr) draft)
                   (format nil "gh pr ready: ~A" (trim err))))))
     :name "gh-status pr ready")))

(defun main-agent (board forge)
  "The session to ask for subagents: the config's :main-agent, else the live
agent on FORGE's default branch that was active last."
  (let ((agents (remove-if #'subagent-p (live-agents board)))
        (name (agents-option :main-agent nil)))
    (if name
        (find-if (lambda (agent) (uiop:string-prefix-p name (or (ag-name agent) ""))) agents)
        (first (sort (remove-if-not (lambda (agent)
                                      (and (same-forge-p agent forge) (ag-repo agent) (ag-branch agent)
                                           (equal (ag-branch agent) (default-branch-of (ag-repo agent)))))
                                    agents)
                     #'> :key (lambda (agent) (or (ag-active-at agent) (ag-state-since agent) 0)))))))

(defun subagent-request (row prompt)
  "What the main session is asked to start a subagent on ROW's item with PROMPT."
  (let* ((pr (trow-pr row))
         (issue-p (member (trow-kind row) '(:issue :parent))))
    (format nil "[gh-status] Start a background subagent (Agent tool) on ~:[PR~;issue~] #~D \"~A\" (~A)~@[, branch ~A~]~
                 ~:[; it has no local worktree yet~;~:*, in the worktree ~A~]. Its task: ~A~
                 ~%Tell it to report with agent-status --sub, and keep track of it here."
            issue-p (trow-number row) (one-line (trow-title row) 120) (trow-url row)
            (and pr (not issue-p) (pr-info-head-ref pr)) (trow-worktree row) (one-line prompt 1500))))

(defun ask-for-subagent (board row)
  (let* ((item (item-of row))
         (main (and item (main-agent board (trow-forge item)))))
    (cond ((null item) (setf (bd-message board) "No item here"))
          ((null main) (setf (bd-message board) "No main session found; set :main-agent in the config"))
          (t (board-read-line
              board (format nil "subagent on #~D, asked of ~A" (trow-number item) (agent-display-name main))
              (lambda (text)
                (when (plusp (length (trim text)))
                  (setf (bd-message board)
                        (send-agent-message (or (real-agent main) main) :user (subagent-request item text))))))))))

(defparameter *subagent-binding*
  (bind '(#\a) "a" "ask your main session (the config's :main-agent, else the agent on the repository's main branch) to start a subagent on the item, with a prompt you type"
        :hint (lambda (board row agent)
                (declare (ignore board agent))
                (and (item-of row) "a subagent"))
        :action (lambda (board rows row agent)
                  (declare (ignore rows agent))
                  (ask-for-subagent board row)
                  nil)))

(defparameter *pr-action-bindings*
  (list
   (bind '(#\c) "c" "run trigger-ci on the PR's local worktree: drop its CI-skip markers and force-push (asks first)"
         :hint (lambda (board row agent)
                 (declare (ignore board agent))
                 (and (row-pr row) "c trigger-ci"))
         :action (lambda (board rows row agent)
                   (declare (ignore rows agent))
                   (trigger-ci-on board row)
                   nil))
   (bind '(#\m) "m" "mark a draft PR ready for review (asks first)"
         :hint (lambda (board row agent)
                 (declare (ignore board agent))
                 (let ((pr (row-pr row))) (and pr (pr-info-draft pr) "m ready")))
         :action (lambda (board rows row agent)
                   (declare (ignore rows agent))
                   (let ((pr (row-pr row)))
                     (cond ((null pr) (setf (bd-message board) "No PR here"))
                           ((not (pr-info-draft pr)) (setf (bd-message board) "Not a draft; M turns it into one"))
                           (t (board-confirm board (format nil "Mark #~D ready for review?" (pr-info-number pr))
                                             (lambda () (set-pr-draft board pr nil))))))
                   nil))
   (bind '(#\M) "M" "turn a PR ready for review back into a draft (asks first)"
         :action (lambda (board rows row agent)
                   (declare (ignore rows agent))
                   (let ((pr (row-pr row)))
                     (cond ((null pr) (setf (bd-message board) "No PR here"))
                           ((pr-info-draft pr) (setf (bd-message board) "Already a draft; m marks it ready"))
                           (t (board-confirm board (format nil "Turn #~D, ready for review, back into a draft?"
                                                           (pr-info-number pr))
                                             (lambda () (set-pr-draft board pr t))))))
                   nil)))
  "Keys that act on the PR under the cursor.")

;;; The views and the command

(register-view
 (make-view :id :prs :label "prs"
            :doc "your open PRs, and others' assigned to you (@author), by what each needs next: approvals its rules ask for (○ none ◔ ◑ ◕ some ● all; what is missing beside the review), review, checks (✗ failed … pending ✓ passed), 💬 threads waiting on you, ⚠ conflicts, age, issue"
            :rows #'prs-rows :github t :badge #'prs-badge
            :draw (lambda (board rows cols height now)
                    (declare (ignore now))
                    (draw-gh-rows board rows cols height #'pr-line))
            :info #'prs-info
            :bindings (append *pr-action-bindings* *label-sprint-bindings* (list *subagent-binding* *ledger-binding*) *item-bindings*))
 '*gh-views*)

(register-view
 (make-view :id :issues :label "issues"
            :doc "your issues under the epics above them: type, state (● open ✔ closed), sub-issues done, and the PRs that close them; ⚑ an open issue whose PRs are all merged"
            :rows #'issues-rows :github t :info #'issues-info
            :draw (lambda (board rows cols height now)
                    (declare (ignore now))
                    (draw-gh-rows board rows cols height #'issue-line))
            :bindings (append *issue-filter-bindings* (list *subagent-binding* *ledger-binding*) *item-bindings*))
 '*gh-views*)

(register-view
 (make-view :id :reviews :label "reviews"
            :doc "PRs that ask your review, yours then your teams', drafts (◌, dim) last and folded: approvals (○ ◔ ◑ ◕ ●; needed: your approval would count for a team still missing), author, team, age, checks, size, and your last review (+commits: new since); then others' PRs with threads waiting on you"
            :rows #'reviews-rows :github t :badge #'reviews-badge
            :draw (lambda (board rows cols height now)
                    (declare (ignore now))
                    (draw-gh-rows board rows cols height #'review-line))
            :info (lambda (board) (github-info board))
            :bindings (list* *subagent-binding* *ledger-binding* *item-bindings*))
 '*gh-views*)

(register-view
 (make-view :id :workstreams :label "workstreams"
            :doc "the context file's workstreams: each one's root issue on top, then its issues and PRs in any repository, with state, approvals, checks, the note's age and what each expects of you"
            :rows #'workstreams-rows :github t :info #'context-info
            :draw (lambda (board rows cols height now)
                    (declare (ignore now))
                    (draw-gh-rows board rows cols height #'context-line))
            :bindings (list* *subagent-binding* *ledger-binding* *item-bindings*))
 '*gh-views*)

(register-view
 (make-view :id :decisions :label "decisions"
            :doc "what the context file says waits on you: decisions and approvals first, then your other next steps, newest first"
            :rows #'decisions-rows :github t :badge #'decisions-badge :info #'context-info
            :draw (lambda (board rows cols height now)
                    (declare (ignore now))
                    (draw-gh-rows board rows cols height #'context-line))
            :bindings (list* *subagent-binding* *ledger-binding* *item-bindings*))
 '*gh-views*)

(defun cwd-github-host ()
  "The host of the origin of the repository the client runs in, when gh knows it."
  (let* ((url (git (namestring *default-pathname-defaults*) "remote" "get-url" *remote*))
         (forge (and url (parse-forge (trim url)))))
    (and forge (gh-host-p (first forge)) (first forge))))

(defun gh-status-hosts ()
  "The config's :github-hosts, else the host of the repository here, else NIL
for those of the agents."
  (or (agents-option :github-hosts nil)
      (let ((host (cwd-github-host))) (and host (list host)))))

(defcommand gh-status (&rest args)
  "Your GitHub work at a glance: your PRs, your issues under their epics, and
the reviews asked of you, with the agents on each.
usage: gh-status [[-v|--view] prs|issues|reviews|workstreams|decisions]

Tab and Shift-Tab or a digit switch views, / filters, enter jumps to an
item's agent or opens it, o opens it on GitHub, s starts an agent on it, z
folds a group, R fetches again and ? lists every key. Hosts come from the
config's :github-hosts in ~/.config/tool-server/agents.sexp, else from the
repository you run it in, else from the agents'."
  (let* ((names (remove-if (lambda (arg) (member arg '("-v" "--view") :test #'string=)) args))
         (view (first names)))
    (when (rest names) (fail "usage: gh-status [[-v|--view] prs|issues|reviews|workstreams|decisions]"))
    (let ((id (if view
                  (or (find view (view-ids '*gh-views*) :test #'string-equal)
                      (fail "no view ~A; there are ~{~(~A~)~^, ~}" view (view-ids '*gh-views*)))
                  :prs)))
      (ensure-scanner)
      (agents-ui id :views '*gh-views* :title "gh-status" :hosts (gh-status-hosts)
                    :folded '((:gh :draft) (:gh :review-drafts))))))
