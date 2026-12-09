(in-package #:tool-server-user)

;;; GitHub for the agents board: which PR an agent's branch holds (through
;;; git-worktree-status's *PULL-REQUESTS* cache and batched lookup), the PR's
;;; details, and your work items: issues assigned to you, your open PRs and
;;; review requests. Everything is fetched in background threads, one GraphQL
;;; request per host, and read from caches, so the scanner never waits.

(defparameter *pr-details-ttl* 60 "Seconds before a PR's details are fetched again.")
(defparameter *work-items-ttl* 120 "Seconds before work items are fetched again.")
(defparameter *work-items-limit* 50 "Items fetched per kind of work item.")

(defrecord pr-info
  number title url state draft author head-ref review-decision checks
  reviewers  ; logins or team names asked to review
  reviews    ; ((LOGIN . STATE) ...), each reviewer's latest
  closing    ; ((NUMBER . TITLE) ...), issues the PR closes
  forge fetched)

(defrecord issue-info number title url forge linked-branches)

(defrecord work-items viewer issues authored reviewing fetched error)

(defcache *pr-details* "(FORGE-KEY . NUMBER) -> PR-INFO.")
(defcache *work-items* "Host -> WORK-ITEMS.")
(defcache *gh-hosts* "Host -> (TIME . WHETHER-GH-IS-LOGGED-IN).")

;;; Parsing GitHub's answers (pure, for the tests)

(defparameter *pr-fields*
  "number title url state isDraft author { login } headRefName reviewDecision
   commits(last: 1) { nodes { commit { statusCheckRollup { state } } } }
   reviewRequests(first: 10) { nodes { requestedReviewer { ... on User { login } ... on Team { name } } } }
   latestReviews(first: 10) { nodes { author { login } state } }
   closingIssuesReferences(first: 5) { nodes { number title } }"
  "GraphQL fields of a pull request that PARSE-PR-INFO reads.")

(defun name-with-owner-forge (host name-with-owner)
  (let ((slash (position #\/ name-with-owner)))
    (and slash (list host (subseq name-with-owner 0 slash) (subseq name-with-owner (1+ slash))))))

(defun parse-pr-info (node forge now)
  (make-pr-info
   :number (jget node "number") :title (jget node "title") :url (jget node "url")
   :state (jget node "state") :draft (jget node "isDraft") :author (jget node "author" "login")
   :head-ref (jget node "headRefName") :review-decision (jget node "reviewDecision")
   :checks (jget node "commits" "nodes" 0 "commit" "statusCheckRollup" "state")
   :reviewers (loop for request in (jget node "reviewRequests" "nodes")
                    for who = (or (jget request "requestedReviewer" "login")
                                  (jget request "requestedReviewer" "name"))
                    when who collect who)
   :reviews (loop for review in (jget node "latestReviews" "nodes")
                  collect (cons (jget review "author" "login") (jget review "state")))
   :closing (loop for issue in (jget node "closingIssuesReferences" "nodes")
                  collect (cons (jget issue "number") (jget issue "title")))
   :forge forge :fetched now))

(defun parse-work-items (data host now)
  "WORK-ITEMS from the DATA of a WORK-ITEMS-QUERY reply."
  (flet ((forge-of (node) (name-with-owner-forge host (jget node "repository" "nameWithOwner"))))
    (make-work-items
     :viewer (jget data "viewer" "login")
     :issues (loop for node in (jget data "assigned" "nodes")
                   when (jget node "number")
                     collect (make-issue-info
                              :number (jget node "number") :title (jget node "title")
                              :url (jget node "url") :forge (forge-of node)
                              :linked-branches (loop for link in (jget node "linkedBranches" "nodes")
                                                     for name = (jget link "ref" "name")
                                                     when name collect name)))
     :authored (loop for node in (jget data "authored" "nodes")
                     when (jget node "number") collect (parse-pr-info node (forge-of node) now))
     :reviewing (loop for node in (jget data "reviewing" "nodes")
                      when (jget node "number") collect (parse-pr-info node (forge-of node) now))
     :fetched now)))

;;; Queries

(defun pr-details-query (groups)
  "GraphQL for the PRs in GROUPS, ((FORGE NUMBER ...) ...), aliased r0 p0 ..."
  (with-output-to-string (out)
    (write-string "query { " out)
    (loop for ((nil owner name) . numbers) in groups
          for i from 0
          do (format out "r~D: repository(owner: ~A, name: ~A) { " i (json-string owner) (json-string name))
             (loop for number in numbers
                   for j from 0
                   do (format out "p~D: pullRequest(number: ~D) { ~A } " j number *pr-fields*))
             (write-string "} " out))
    (write-string "}" out)))

(defun work-items-query ()
  (flet ((search-field (alias query fragment)
           (format nil "~A: search(query: ~A, type: ISSUE, first: ~D) { nodes { ~A } } "
                   alias (json-string query) *work-items-limit* fragment)))
    (concatenate
     'string "query { viewer { login } "
     (search-field "assigned" "is:open is:issue assignee:@me archived:false sort:updated-desc"
                   "... on Issue { number title url repository { nameWithOwner }
                      linkedBranches(first: 5) { nodes { ref { name } } } }")
     (search-field "authored" "is:open is:pr author:@me archived:false sort:updated-desc"
                   (format nil "... on PullRequest { ~A repository { nameWithOwner } }" *pr-fields*))
     (search-field "reviewing" "is:open is:pr review-requested:@me archived:false sort:updated-desc"
                   (format nil "... on PullRequest { ~A repository { nameWithOwner } }" *pr-fields*))
     "}")))

(defun github-graphql (host query)
  "The data of GitHub's answer to QUERY on HOST, and an error message or NIL."
  (multiple-value-bind (out ok err)
      (capture-output (list "gh" "api" "graphql" "--hostname" host "-f" (concatenate 'string "query=" query))
                      :environment (or *client-environment* (sb-ext:posix-environ)))
    (let* ((reply (and (plusp (length out)) (ignore-errors (parse-json out))))
           (data (jget reply "data")))
      (values data
              (unless (and ok data)
                (format nil "~A: ~A" host (trim (or (jget reply "errors" 0 "message") err ""))))))))

;;; Fetching in the background, each thing once at a time

(defvar *github-lock* (sb-thread:make-mutex :name "agents github"))
(defvar *github-in-flight* (make-hash-table :test 'equal))

(defun claim (keys)
  "The KEYS no other thread is fetching, now marked as being fetched."
  (sb-thread:with-mutex (*github-lock*)
    (loop for key in keys
          unless (gethash key *github-in-flight*)
            collect (setf (gethash key *github-in-flight*) key))))

(defun release (keys)
  (sb-thread:with-mutex (*github-lock*)
    (dolist (key keys) (remhash key *github-in-flight*))))

(defun fetch-pr-details (wanted)
  "Fetch the PRs WANTED, a list of (FORGE . NUMBER), into *PR-DETAILS*."
  (loop for (host . items) in (group-by #'caar wanted)
        do (loop for batch in (batches items *pr-query-batch*)
                 for groups = (mapcar (lambda (group) (cons (car group) (mapcar #'cdr (cdr group))))
                                      (group-by #'car batch))
                 do (multiple-value-bind (data error) (github-graphql host (pr-details-query groups))
                      (when error (log-message "agents: pull requests: ~A" error))
                      (let ((now (unix-now)))
                        (loop for (forge . numbers) in groups
                              for i from 0
                              for repo = (jget data (format nil "r~D" i))
                              when repo
                                do (loop for number in numbers
                                         for j from 0
                                         for node = (jget repo (format nil "p~D" j))
                                         when node
                                           do (cache-put *pr-details* (cons (forge-key forge) number)
                                                         (parse-pr-info node forge now)))))))))

(defun fetch-work-items (host)
  (multiple-value-bind (data error) (github-graphql host (work-items-query))
    (let ((now (unix-now)))
      (if data
          (let ((items (parse-work-items data host now)))
            (dolist (pr (append (work-items-authored items) (work-items-reviewing items)))
              (when (pr-info-forge pr)
                (cache-put *pr-details* (cons (forge-key (pr-info-forge pr)) (pr-info-number pr)) pr)))
            (cache-put *work-items* host items))
          (let ((old (cache-get *work-items* host)))
            (log-message "agents: work items: ~A" error)
            (cache-put *work-items* host (if old
                                             (progn (setf (work-items-error old) error
                                                          (work-items-fetched old) now)
                                                    old)
                                             (make-work-items :fetched now :error error))))))
    (bump-generation)))

(defun refresh-in-background (pr-questions details hosts)
  "Ask GitHub, in one background thread, about branch PR-QUESTIONS (in
git-worktree-status's format), the PR DETAILS ((FORGE . NUMBER) ...) and the
work items of HOSTS. Anything already being fetched is skipped."
  (let ((details (claim (mapcar (lambda (d) (list :pr (forge-key (car d)) (cdr d) d)) details)))
        (hosts (claim (mapcar (lambda (host) (list :work-items host)) hosts))))
    (when (or pr-questions details hosts)
      (run-in-background
       "agents github"
       (lambda ()
         (unwind-protect
              (progn
                (when pr-questions
                  (dolist (failure (ask-github-all pr-questions :wait t))
                    (log-message "agents: branches: ~A" failure))
                  (bump-generation))
                (when details
                  (fetch-pr-details (mapcar #'fourth details))
                  (bump-generation))
                (dolist (host hosts)
                  (fetch-work-items (second host))))
           (release (append details hosts))))))))

;;; Applying what GitHub said to the agents

(defun default-branch-of (repo)
  "The remote's default branch for the worktree at REPO, read from the ref files."
  (let* ((gitdir (git-dir repo))
         (head (and gitdir (read-trimmed (join (common-dir gitdir)
                                               (format nil "refs/remotes/~A/HEAD" *remote*))))))
    (and head (remove-prefix (format nil "ref: refs/remotes/~A/" *remote*) head))))

(defun remote-sha (repo branch)
  "The remote-tracking commit of BRANCH, or NIL when it is packed or absent."
  (let ((gitdir (git-dir repo)))
    (and gitdir (read-trimmed (join (common-dir gitdir) (format nil "refs/remotes/~A/~A" *remote* branch))))))

(defun pr-details (forge number)
  (and forge number (cache-get *pr-details* (cons (forge-key forge) number))))

(defun viewer-login (forge)
  (let ((items (and forge (cache-get *work-items* (first forge)))))
    (and items (work-items-viewer items))))

(defun linked-issue (forge branch)
  "The issue assigned to you that GitHub links to BRANCH of FORGE, or NIL."
  (let ((items (and forge (cache-get *work-items* (first forge)))))
    (when items
      (loop for issue in (work-items-issues items)
            when (and (equal (forge-key (issue-info-forge issue)) (forge-key forge))
                      (member branch (issue-info-linked-branches issue) :test #'equal))
              return (issue-info-number issue)))))

(defun pending-review-p (pr)
  (and pr (equal (pr-info-state pr) "OPEN") (not (pr-info-draft pr))
       (member (pr-info-review-decision pr) '(nil "REVIEW_REQUIRED") :test #'equal)
       (pr-info-reviewers pr)))

(defun apply-github (agent now)
  "Set AGENT's PR, issue, kind and waiting state from the caches. Returns the
(FORGE . NUMBER) of its PR when its details are missing or stale."
  (let* ((forge (ag-forge agent))
         (branch (ag-branch agent))
         (mapped (and forge branch (cache-get *pull-requests* (pr-key forge branch))))
         (reported (ag-reported-at agent)))
    (unless (eq (ag-pr-source agent) :reported)
      (cond ((and mapped (pr-number mapped))
             (setf (ag-pr agent) (pr-number mapped) (ag-pr-source agent) :branch))
            ((eq (ag-pr-source agent) :branch)  ; left that branch
             (setf (ag-pr agent) nil (ag-pr-source agent) nil))))
    (let* ((pr-forge (agent-pr-forge agent))
           (pr (pr-details pr-forge (ag-pr agent)))
           (viewer (viewer-login forge)))
      (when pr
        ;; Issue: the PR's "Fixes #N" beats GitHub's linked branches. Issues
        ;; are the agent's repository's, so a PR elsewhere names none.
        (unless (or (member (ag-issue-source agent) '(:reported :branch))
                    (not (same-forge-key-p pr-forge forge)))
          (let ((closing (car (first (pr-info-closing pr))))
                (linked (linked-issue forge branch)))
            (cond (closing (setf (ag-issue agent) closing (ag-issue-source agent) :pr))
                  (linked (setf (ag-issue agent) linked (ag-issue-source agent) :linked)))))
        (unless reported
          (when (and viewer (pr-info-author pr))
            (setf (ag-work-kind agent)
                  (if (string-equal viewer (pr-info-author pr)) nil :review)))
          ;; Your own PR, idle, waiting for reviewers: say whom it waits for.
          (if (and viewer (string-equal viewer (or (pr-info-author pr) "")) (pending-review-p pr))
              (progn (setf (ag-waiting-on agent) (format nil "~{~A~^, ~}" (pr-info-reviewers pr)))
                     (when (eq (ag-state agent) :idle) (set-state agent :waiting now)))
              (progn (setf (ag-waiting-on agent) nil)
                     (when (eq (ag-state agent) :waiting) (set-state agent :idle now))))))
      (unless pr
        (let ((linked (and (not (member (ag-issue-source agent) '(:reported :branch :pr)))
                           (linked-issue forge branch))))
          (when linked (setf (ag-issue agent) linked (ag-issue-source agent) :linked))))
      (when (and pr-forge (ag-pr agent)
                 (or (null pr) (> (- now (pr-info-fetched pr)) *pr-details-ttl*)))
        (cons pr-forge (ag-pr agent))))))

(defparameter *gh-host-ttl* 600 "Seconds before asking gh again whether it knows a host.")

(defun gh-host-p (host)
  "Whether gh is logged in to HOST; other forges (Gitea, GitLab) are left alone."
  (let ((known (cache-get *gh-hosts* host))
        (now (unix-now)))
    (if (and known (< (- now (car known)) *gh-host-ttl*))
        (cdr known)
        (let ((ok (nth-value 1 (capture-output (list "gh" "auth" "status" "--hostname" host)
                                               :environment (or *client-environment*
                                                                (sb-ext:posix-environ))))))
          (cache-put *gh-hosts* host (cons now ok))
          ok))))

(defun github-resolver (agents)
  "Resolver for *WORK-RESOLVERS*: apply cached GitHub data and refresh what is stale."
  (let ((now (unix-now)) (questions '()) (details '()) (hosts '()))
    (dolist (agent agents)
      (let ((forge (ag-forge agent))
            (branch (ag-branch agent))
            (repo (ag-repo agent)))
        (when (and forge (gh-host-p (first forge)))
          (pushnew (first forge) hosts :test #'equal)
          (when (and branch repo (not (equal branch (default-branch-of repo))))
            (let* ((sha (remote-sha repo branch))
                   (pr (cache-get *pull-requests* (pr-key forge branch)))
                   (need (pr-need pr sha now nil)))
              (when need
                (pushnew (list forge branch need (and pr (pr-number pr)) sha) questions :test #'equal))))
          (sb-thread:with-recursive-lock (*agents-lock*)
            (let ((stale (apply-github agent now)))
              (when stale (pushnew stale details :test #'equal)))))))
    (refresh-in-background
     questions details
     (remove-if (lambda (host)
                  (let ((items (cache-get *work-items* host)))
                    (and items (< (- now (work-items-fetched items)) *work-items-ttl*))))
                hosts))))

(pushnew 'github-resolver *work-resolvers*)

(defun refresh-work-items (hosts)
  "Fetch the work items of HOSTS now, in the background."
  (refresh-in-background '() '() hosts))

;;; Descriptions for the UIs

(defun checks-text (pr)
  (let ((checks (and pr (pr-info-checks pr))))
    (cond ((null checks) nil)
          ((equal checks "SUCCESS") "✓ ci")
          ((member checks '("FAILURE" "ERROR") :test #'equal) "✗ ci")
          (t "… ci"))))

(defun review-text (pr)
  (when pr
    (let ((decision (pr-info-review-decision pr)))
      (cond ((equal (pr-info-state pr) "MERGED") "merged")
            ((equal (pr-info-state pr) "CLOSED") "closed")
            ((pr-info-draft pr) "draft")
            ((equal decision "APPROVED")
             (format nil "approved~@[ by ~{~A~^, ~}~]"
                     (loop for (who . state) in (pr-info-reviews pr)
                           when (equal state "APPROVED") collect who)))
            ((equal decision "CHANGES_REQUESTED")
             (format nil "changes requested~@[ by ~{~A~^, ~}~]"
                     (loop for (who . state) in (pr-info-reviews pr)
                           when (equal state "CHANGES_REQUESTED") collect who)))
            ((pr-info-reviewers pr) (format nil "review: ~{~A~^, ~}" (pr-info-reviewers pr)))
            (t "no review yet")))))

(defun issue-title (forge number)
  "Title of issue NUMBER of FORGE, if a cached work item or PR names it."
  (when (and forge number)
    (let ((items (cache-get *work-items* (first forge)))
          (key (forge-key forge)))
      (or (and items
               (loop for issue in (work-items-issues items)
                     when (and (eql (issue-info-number issue) number)
                               (equal (forge-key (issue-info-forge issue)) key))
                       return (issue-info-title issue)))
          (loop for (nil . pr) being the hash-values of (tool-server::cache-table *pr-details*)
                when (and (pr-info-forge pr) (equal (forge-key (pr-info-forge pr)) key))
                  do (let ((closing (assoc number (pr-info-closing pr))))
                       (when closing (return (cdr closing)))))))))

(defun forge-url (forge kind number)
  (and forge number
       (format nil "https://~A/~A/~A/~A/~D" (first forge) (second forge) (third forge)
               (if (eq kind :pr) "pull" "issues") number)))
