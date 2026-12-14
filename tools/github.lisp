(in-package #:tool-server-user)

;;; GitHub: your work items (issues assigned to you, your open PRs, review
;;; requests and PRs you take part in), the issues above yours, PR details and
;;; review threads, all kept in caches that the agents board, gh-status and
;;; git-worktree-status read. Fetching happens in background threads, each
;;; thing once at a time, so a reader never waits; GitHub's notifications,
;;; which cost no GraphQL points, bring a fetch sooner when something happens.

(defparameter *pr-details-ttl* 60 "Seconds before a PR's details are fetched again.")
(defparameter *work-items-ttl* 300
  "Seconds before work items are fetched again. GitHub's notifications, which
cost no GraphQL points, bring a fetch sooner when something happens.")
(defparameter *work-items-limit* 50 "Items fetched per kind of work item.")
(defparameter *involved-limit* 20 "PRs of others you commented on or reviewed, fetched per search.")
(defparameter *threads-ttl* 3600
  "Seconds before a PR's review threads are fetched again though it did not
change, as resolving a thread may leave the PR's updatedAt alone.")
(defparameter *threads-batch* 10 "PRs whose review threads are asked for in one request.")
(defparameter *issue-chains-ttl* 1800 "Seconds before the parents of your issues are fetched again.")
(defparameter *notifications-interval* 60 "Least seconds between looks at GitHub's notifications.")

(defrecord pr-info
  number title url state draft author head-ref review-decision checks
  reviewers  ; logins or team names asked to review
  review-teams ; the team names among REVIEWERS
  reviews    ; ((LOGIN . STATE) ...), each reviewer's latest
  closing    ; ((NUMBER . TITLE) ...), issues the PR closes
  base-ref updated-at mergeable default-branch
  forge fetched
  check-counts  ; (:passed N :failed N :pending N :skipped N) of the last commit, or NIL
  additions deletions
  commit-at     ; when the last commit was made, ISO 8601
  reviewed-at   ; ((LOGIN . ISO-8601) ...), when each reviewer's latest review came
  head-oid      ; the commit the PR's branch points at
  assignees     ; logins
  (labels '()))  ; label names

(defrecord issue-info number title url forge linked-branches)

(defrecord work-items viewer issues authored reviewing
  (assigned '())            ; open PRs of others assigned to you
  (involved '())            ; open PRs of others you commented on or reviewed
  rate-remaining rate-limit
  fetched error)

;;; A review thread on a PR, as far as the board needs it: who opened it and
;;; who spoke last. VIEWER-IN says you wrote in it, among the comments fetched.
(defrecord (review-thread (:conc-name thread-))
  id resolved outdated path line url
  (count 0) first-author first-body first-at
  last-author last-at last-url last-pending viewer-in)

(defrecord pr-threads updated-at fetched (threads '()) error)

;;; An issue assigned to you, open or closed, with the chain of issues above
;;; it, the topmost first: ((NUMBER TITLE TYPE DONE TOTAL STATE URL) ...),
;;; DONE and TOTAL counting sub-issues. PRS are the PRs that close it, as
;;; PR-INFOs that hold only their number, state, draft, url and forge.
(defrecord issue-chain number type chain (done 0) (total 0)
  title url state forge (prs '())
  (labels '())    ; label names
  (sprints '()))  ; ((TITLE START-DATE DAYS PROJECT) ...), the iteration of each project board it is on

(defcache *pr-details* "(FORGE-KEY . NUMBER) -> PR-INFO.")
(defcache *work-items* "Host -> WORK-ITEMS.")
(defcache *gh-hosts* "Host -> (TIME . WHETHER-GH-IS-LOGGED-IN).")
(defcache *threads* "(FORGE-KEY . NUMBER) -> PR-THREADS.")
(defcache *issue-chains* "Host -> (FETCHED ERROR . ((FORGE-KEY . NUMBER) . ISSUE-CHAIN) ...).")
(defcache *gh-notifications* "Host -> (CHECKED-AT LAST-MODIFIED INTERVAL NEWEST).")

;;; What a PR needs to merge, as far as reviews go. A branch's rulesets ask
;;; for COUNT approvals from anyone, and per-path rules for approvals from a
;;; team when the PR changes files that match their patterns. GitHub's API
;;; says nothing of how far a PR has come, so it is worked out from the
;;; rules, the teams' members and the PR's files.
(defrecord review-rule team-id patterns (count 1))
(defrecord branch-rules fetched error (count 0) (rules '()))

(defparameter *branch-rules-ttl* 3600 "Seconds before a branch's rules are fetched again.")
(defparameter *team-members-ttl* 21600 "Seconds before a team's members are fetched again.")
(defparameter *pr-files-batch* 20 "PRs whose changed files are asked for in one request.")

(defcache *branch-rules* "(FORGE-KEY . BRANCH) -> BRANCH-RULES.")
(defcache *team-members* "(HOST . TEAM-ID) -> (FETCHED NAME . LOGINS).")
(defcache *pr-files* "(FORGE-KEY . NUMBER) -> (HEAD-OID . PATHS), the files a PR changes.")

;;; Parsing GitHub's answers (pure, for the tests)

(defparameter *pr-fields*
  "number title url state isDraft author { login } headRefName headRefOid baseRefName reviewDecision
   updatedAt mergeable repository { nameWithOwner defaultBranchRef { name } }
   additions deletions assignees(first: 5) { nodes { login } } labels(first: 10) { nodes { name } }
   commits(last: 1) { nodes { commit { committedDate statusCheckRollup { state
     contexts(first: 0) { checkRunCountsByState { state count } statusContextCountsByState { state count } } } } } }
   reviewRequests(first: 10) { nodes { requestedReviewer { ... on User { login } ... on Team { name } } } }
   latestReviews(first: 10) { nodes { author { login } state submittedAt } }
   closingIssuesReferences(first: 5) { nodes { number title } }"
  "GraphQL fields of a pull request that PARSE-PR-INFO reads.")

(defparameter *thread-fields*
  "updatedAt reviewThreads(first: 30) { nodes { id isResolved isOutdated path line
     opener: comments(first: 1) { totalCount nodes { author { login } body url createdAt } }
     recent: comments(last: 5) { nodes { author { login } url createdAt state viewerDidAuthor } } } }"
  "GraphQL fields of a pull request that PARSE-THREADS reads.")

(defun name-with-owner-forge (host name-with-owner)
  (let ((slash (position #\/ name-with-owner)))
    (and slash (list host (subseq name-with-owner 0 slash) (subseq name-with-owner (1+ slash))))))

(defun check-bucket (state)
  "Which count of CHECK-COUNTS a check run or status in STATE adds to."
  (cond ((member state '("SUCCESS" "NEUTRAL" "COMPLETED") :test #'equal) :passed)
        ((member state '("FAILURE" "ERROR" "TIMED_OUT" "CANCELLED" "ACTION_REQUIRED" "STARTUP_FAILURE")
                 :test #'equal)
         :failed)
        ((member state '("SKIPPED" "STALE") :test #'equal) :skipped)
        (t :pending)))

(defun parse-check-counts (contexts)
  "(:passed N :failed N :pending N :skipped N) from a statusCheckRollup's CONTEXTS, or NIL."
  (let ((counts (list :passed 0 :failed 0 :pending 0 :skipped 0)))
    (dolist (entry (append (jget contexts "checkRunCountsByState") (jget contexts "statusContextCountsByState")))
      (incf (getf counts (check-bucket (jget entry "state"))) (or (jget entry "count") 0)))
    (and (some #'plusp (remove-if-not #'numberp counts)) counts)))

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
   :review-teams (loop for request in (jget node "reviewRequests" "nodes")
                       for team = (and (null (jget request "requestedReviewer" "login"))
                                       (jget request "requestedReviewer" "name"))
                       when team collect team)
   :reviews (loop for review in (jget node "latestReviews" "nodes")
                  collect (cons (jget review "author" "login") (jget review "state")))
   :closing (loop for issue in (jget node "closingIssuesReferences" "nodes")
                  collect (cons (jget issue "number") (jget issue "title")))
   :base-ref (jget node "baseRefName") :updated-at (jget node "updatedAt")
   :mergeable (jget node "mergeable")
   :default-branch (jget node "repository" "defaultBranchRef" "name")
   :forge forge :fetched now
   :check-counts (parse-check-counts (jget node "commits" "nodes" 0 "commit" "statusCheckRollup" "contexts"))
   :additions (jget node "additions") :deletions (jget node "deletions")
   :head-oid (jget node "headRefOid")
   :assignees (loop for who in (jget node "assignees" "nodes") when (jget who "login") collect (jget who "login"))
   :labels (loop for label in (jget node "labels" "nodes") when (jget label "name") collect (jget label "name"))
   :commit-at (jget node "commits" "nodes" 0 "commit" "committedDate")
   :reviewed-at (loop for review in (jget node "latestReviews" "nodes")
                      when (jget review "submittedAt")
                        collect (cons (jget review "author" "login") (jget review "submittedAt")))))

(defun parse-threads (node viewer now)
  "PR-THREADS from a pull request NODE with *THREAD-FIELDS*."
  (make-pr-threads
   :updated-at (jget node "updatedAt") :fetched now
   :threads (loop for thread in (jget node "reviewThreads" "nodes")
                  for opener = (jget thread "opener" "nodes" 0)
                  for recent = (jget thread "recent" "nodes")
                  for last = (car (last recent))
                  collect (make-review-thread
                           :id (jget thread "id") :resolved (jget thread "isResolved")
                           :outdated (jget thread "isOutdated")
                           :path (jget thread "path") :line (jget thread "line")
                           :url (jget opener "url")
                           :count (or (jget thread "opener" "totalCount") (length recent))
                           :first-author (jget opener "author" "login") :first-body (jget opener "body")
                           :first-at (jget opener "createdAt")
                           :last-author (jget last "author" "login") :last-at (jget last "createdAt")
                           :last-url (jget last "url") :last-pending (equal (jget last "state") "PENDING")
                           :viewer-in (or (some (lambda (comment) (jget comment "viewerDidAuthor")) recent)
                                          (and viewer (string-equal (or (jget opener "author" "login") "")
                                                                    viewer)))))))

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
     :authored (let ((seen '()))
                 (loop for node in (append (jget data "authored" "nodes") (jget data "authoredOld" "nodes"))
                       for key = (list (jget node "repository" "nameWithOwner") (jget node "number"))
                       when (and (jget node "number") (not (member key seen :test #'equal)))
                         collect (progn (push key seen) (parse-pr-info node (forge-of node) now))))
     :reviewing (loop for node in (jget data "reviewing" "nodes")
                      when (jget node "number") collect (parse-pr-info node (forge-of node) now))
     :assigned (loop for node in (jget data "assignedPrs" "nodes")
                     when (jget node "number") collect (parse-pr-info node (forge-of node) now))
     :involved (let ((seen '()))
                 (loop for node in (append (jget data "commented" "nodes") (jget data "reviewed" "nodes"))
                       for key = (list (jget node "repository" "nameWithOwner") (jget node "number"))
                       when (and (jget node "number") (not (member key seen :test #'equal)))
                         collect (progn (push key seen) (parse-pr-info node (forge-of node) now))))
     :rate-remaining (jget data "rateLimit" "remaining") :rate-limit (jget data "rateLimit" "limit")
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

(defun work-items-queries ()
  "((ALIAS . QUERY) ...): one request per search. Together they take GitHub
longer than it allows one request, and apart they run at once."
  (flet ((search-query (alias query fragment &key (limit *work-items-limit*) (extra ""))
           (cons alias
                 (format nil "query { ~A~A: search(query: ~A, type: ISSUE, first: ~D) { nodes { ~A } } }"
                         extra alias (json-string query) limit fragment))))
    (let ((pr (format nil "... on PullRequest { ~A }" *pr-fields*)))
      (list
       (search-query "assigned" "is:open is:issue assignee:@me archived:false sort:updated-desc"
                     "... on Issue { number title url repository { nameWithOwner }
                        linkedBranches(first: 5) { nodes { ref { name } } } }"
                     :extra "viewer { login } rateLimit { remaining limit } ")
       ;; The newest and the oldest: one search returns at most 100, and 100 PRs time out.
       (search-query "authored" "is:open is:pr author:@me archived:false sort:updated-desc" pr)
       (search-query "authoredOld" "is:open is:pr author:@me archived:false sort:updated-asc" pr)
       (search-query "reviewing" "is:open is:pr review-requested:@me archived:false sort:updated-desc" pr)
       (search-query "assignedPrs" "is:open is:pr assignee:@me -author:@me archived:false sort:updated-desc" pr
                     :limit *involved-limit*)
       (search-query "commented" "is:open is:pr commenter:@me -author:@me archived:false sort:updated-desc" pr
                     :limit *involved-limit*)
       (search-query "reviewed" "is:open is:pr reviewed-by:@me -author:@me archived:false sort:updated-desc" pr
                     :limit *involved-limit*)))))

(defparameter *involved-aliases* '("commented" "reviewed" "assignedPrs")
  "Searches whose failure keeps the last answer rather than failing the fetch.")

(defun fetch-work-items-data (host)
  "The data of every query of WORK-ITEMS-QUERIES on HOST merged into one table,
an error message if a needed one failed, and the aliases of the involved ones that failed."
  (let ((replies (pmap (lambda (entry)
                         (multiple-value-bind (data error) (github-graphql host (cdr entry))
                           (list (car entry) data error)))
                       (work-items-queries)))
        (merged (make-hash-table :test 'equal))
        (error nil)
        (involved-failed nil))
    (loop for (alias data failure) in replies
          do (cond (data (maphash (lambda (key value) (setf (gethash key merged) value)) data))
                   ((member alias *involved-aliases* :test #'equal) (push alias involved-failed)
                    (log-message "agents: ~A: ~A" alias failure))
                   (t (setf error (or error failure)))))
    (values (and (null error) merged) error involved-failed)))

(defun threads-query (groups)
  "GraphQL for the review threads of the PRs in GROUPS, ((FORGE NUMBER ...) ...)."
  (let ((*pr-fields* *thread-fields*))
    (pr-details-query groups)))

(defparameter *chain-variants*
  '(("issueType { name } subIssuesSummary { total completed }"
     . "closedByPullRequestsReferences(first: 5, includeClosedPrs: true) {
          nodes { number state isDraft url repository { nameWithOwner } } }
       labels(first: 20) { nodes { name } }
       projectItems(first: 5) { nodes { project { title }
         sprint: fieldValueByName(name: \"Sprint\") {
           ... on ProjectV2ItemFieldIterationValue { title startDate duration } } } }")
    ("issueType { name }" . "")
    ("" . ""))
  "Fields of every issue and of yours alone, tried in turn, as older GitHub
servers lack the newer ones.")

(defparameter *issues-limit* 100 "Open issues of yours fetched with the issues above them.")

(defparameter *closed-issues-limit* 100
  "Closed issues of yours fetched, most recently updated first: those under an
open epic still belong to your work.")

(defparameter *chain-depth* 4 "Issues above each of yours that are fetched.")

(defun issue-chains-query (variant)
  "GraphQL for your open and closed issues with up to *CHAIN-DEPTH* issues
above each, with the fields of VARIANT, an entry of *CHAIN-VARIANTS*."
  (let* ((level (format nil "number title state url ~A" (car variant)))
         (parents (loop repeat *chain-depth*
                        for inner = level then (format nil "~A parent { ~A }" level inner)
                        finally (return inner)))
         (fields (format nil "nodes { ... on Issue { ~A ~A repository { nameWithOwner } parent { ~A } } }"
                         level (cdr variant) parents)))
    (format nil "query { assigned: search(query: ~A, type: ISSUE, first: ~D) { ~A }
                         closed: search(query: ~A, type: ISSUE, first: ~D) { ~A } }"
            (json-string "is:open is:issue assignee:@me archived:false sort:updated-desc")
            *issues-limit* fields
            (json-string "is:closed is:issue assignee:@me archived:false sort:updated-desc")
            *closed-issues-limit* fields)))

(defun parse-issue-chains (data host)
  "((FORGE-KEY . NUMBER) . ISSUE-CHAIN) for each issue in DATA, open ones first."
  (loop for node in (append (jget data "assigned" "nodes") (jget data "closed" "nodes"))
        for forge = (name-with-owner-forge host (or (jget node "repository" "nameWithOwner") ""))
        when (and forge (jget node "number"))
          collect (cons (cons (forge-key forge) (jget node "number"))
                        (make-issue-chain
                         :number (jget node "number") :type (jget node "issueType" "name")
                         :title (jget node "title") :url (jget node "url") :state (jget node "state")
                         :forge forge
                         :done (or (jget node "subIssuesSummary" "completed") 0)
                         :total (or (jget node "subIssuesSummary" "total") 0)
                         :labels (loop for label in (jget node "labels" "nodes")
                                       when (jget label "name") collect (jget label "name"))
                         :sprints (loop for item in (jget node "projectItems" "nodes")
                                        for sprint = (jget item "sprint")
                                        when (jget sprint "title")
                                          collect (list (jget sprint "title") (jget sprint "startDate")
                                                        (jget sprint "duration") (jget item "project" "title")))
                         :prs (loop for pr in (jget node "closedByPullRequestsReferences" "nodes")
                                    for pr-forge = (name-with-owner-forge
                                                    host (or (jget pr "repository" "nameWithOwner") ""))
                                    when (jget pr "number")
                                      collect (make-pr-info :number (jget pr "number") :state (jget pr "state")
                                                            :draft (jget pr "isDraft") :url (jget pr "url")
                                                            :forge pr-forge))
                         :chain (loop for parent = (jget node "parent") then (jget parent "parent")
                                      while parent
                                      collect (list (jget parent "number") (jget parent "title")
                                                    (jget parent "issueType" "name")
                                                    (jget parent "subIssuesSummary" "completed")
                                                    (jget parent "subIssuesSummary" "total")
                                                    (jget parent "state") (jget parent "url"))
                                        into chain
                                      finally (return (nreverse chain)))))))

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
                                           do (let ((key (cons (forge-key forge) number)))
                                                (cache-put *pr-details* key
                                                           (first (keep-known-mergeable
                                                                   (list (parse-pr-info node forge now))
                                                                   (remove nil (list (cache-get *pr-details* key))))))))))))))

(declaim (ftype function pr-news notify-pr-news thread-news))

(defun work-items-prs (items)
  (append (work-items-authored items) (work-items-assigned items) (work-items-reviewing items)
          (work-items-involved items)))

(defun keep-known-mergeable (prs old-prs)
  "Give each of PRS whose mergeability GitHub has not worked out yet (UNKNOWN,
as after every push to the base branch) what OLD-PRS last said of it."
  (dolist (pr prs prs)
    (when (member (pr-info-mergeable pr) '(nil "UNKNOWN") :test #'equal)
      (let ((before (find (pr-cache-key pr) old-prs :key #'pr-cache-key :test #'equal)))
        (when before (setf (pr-info-mergeable pr) (pr-info-mergeable before)))))))

(defun work-items-yours (items)
  "The open PRs you wrote, then those of others assigned to you."
  (append (work-items-authored items) (work-items-assigned items)))

(defun pr-cache-key (pr)
  (cons (forge-key (pr-info-forge pr)) (pr-info-number pr)))

(defun fetch-work-items (host)
  (multiple-value-bind (data error involved-failed) (fetch-work-items-data host)
    (let ((now (unix-now)))
      (if data
          (let ((items (parse-work-items data host now))
                (old (cache-get *work-items* host)))
            (when old
              (keep-known-mergeable (work-items-prs items) (work-items-prs old))
              (when (intersection involved-failed '("commented" "reviewed") :test #'equal)
                (setf (work-items-involved items) (work-items-involved old)))
              (when (member "assignedPrs" involved-failed :test #'equal)
                (setf (work-items-assigned items) (work-items-assigned old))))
            (dolist (pr (work-items-prs items))
              (when (pr-info-forge pr)
                (cache-put *pr-details* (pr-cache-key pr) pr)))
            (when (and old (work-items-viewer old) (null (work-items-error old)))
              (dolist (pr (work-items-authored items))
                (let ((before (find (pr-info-number pr) (work-items-authored old) :key #'pr-info-number)))
                  (when (and before (equal (forge-key (pr-info-forge before)) (forge-key (pr-info-forge pr))))
                    (notify-pr-news pr (pr-news before pr (work-items-viewer items)))))))
            (cache-put *work-items* host items)
            (fetch-approval-data host (append (work-items-yours items) (work-items-reviewing items)))
            (fetch-threads (stale-thread-prs items now) (work-items-viewer items)
                           (and old (work-items-viewer old) (work-items-authored items))))
          (let ((old (cache-get *work-items* host)))
            (log-message "agents: work items: ~A" error)
            (cache-put *work-items* host (if old
                                             (progn (setf (work-items-error old) error
                                                          (work-items-fetched old) now)
                                                    old)
                                             (make-work-items :fetched now :error error))))))
    (bump-generation)))

(defun stale-thread-prs (items now)
  "The PRs of ITEMS whose review threads are missing, older than the PR, or old."
  (remove-if (lambda (pr)
               (let ((known (cache-get *threads* (pr-cache-key pr))))
                 (and known (null (pr-threads-error known))
                      (equal (pr-threads-updated-at known) (pr-info-updated-at pr))
                      (< (- now (pr-threads-fetched known)) *threads-ttl*))))
             (work-items-prs items)))

(defun fetch-threads (prs viewer notify-for)
  "Fetch the review threads of PRS into *THREADS*. New comments on the PRs in
NOTIFY-FOR, your own, are news."
  (loop for (host . items) in (group-by (lambda (pr) (first (pr-info-forge pr))) prs)
        do (loop for batch in (batches items *threads-batch*)
                 for groups = (mapcar (lambda (group)
                                        (cons (pr-info-forge (second group)) (mapcar #'pr-info-number (cdr group))))
                                      (group-by (lambda (pr) (forge-key (pr-info-forge pr))) batch))
                 do (multiple-value-bind (data error) (github-graphql host (threads-query groups))
                      (when error (log-message "agents: review threads: ~A" error))
                      (let ((now (unix-now)))
                        (loop for (forge . numbers) in groups
                              for i from 0
                              for repo = (jget data (format nil "r~D" i))
                              do (loop for number in numbers
                                       for j from 0
                                       for node = (and repo (jget repo (format nil "p~D" j)))
                                       for key = (cons (forge-key forge) number)
                                       for old = (cache-get *threads* key)
                                       do (if node
                                              (let ((new (parse-threads node viewer now)))
                                                (when (and old (member number notify-for :key #'pr-info-number))
                                                  (notify-pr-news (find number notify-for :key #'pr-info-number)
                                                                  (thread-news (pr-threads-threads old)
                                                                               (pr-threads-threads new) viewer)))
                                                (cache-put *threads* key new))
                                              (cache-put *threads* key
                                                         (make-pr-threads :fetched now :error (or error "no answer")
                                                                          :threads (and old (pr-threads-threads old)))))))))
                    (bump-generation))))

(defun fetch-issue-chains (host)
  "Fetch the issues above yours into *ISSUE-CHAINS*, trying the fields of
*CHAIN-VARIANTS* until the server takes one."
  (let ((now (unix-now)) (last-error nil))
    (dolist (variant *chain-variants*)
      (multiple-value-bind (data error) (github-graphql host (issue-chains-query variant))
        (when data
          (cache-put *issue-chains* host (list* now nil (parse-issue-chains data host)))
          (bump-generation)
          (return-from fetch-issue-chains))
        (setf last-error error)))
    (log-message "agents: issue chains: ~A" last-error)
    (cache-put *issue-chains* host (list* now last-error (cddr (cache-get *issue-chains* host))))
    (bump-generation)))

(defun issue-chain (forge number)
  (let ((entry (and forge (cache-get *issue-chains* (first forge)))))
    (cdr (assoc (cons (forge-key forge) number) (cddr entry) :test #'equal))))

(defun issue-chains-of (host)
  "Your issues on HOST, open and closed, as ISSUE-CHAINs, and the error of the last fetch."
  (let ((entry (cache-get *issue-chains* host)))
    (values (mapcar #'cdr (cddr entry)) (second entry))))

;;; GitHub's notifications: a REST call that costs no GraphQL points and, when
;;; nothing changed, answers 304 without counting against any limit. Anything
;;; new about issues or PRs brings the work items and threads in again.

(defun parse-http-reply (text)
  "The status code, headers ((NAME . VALUE) ...) with names downcased, and body of `gh api -i' output."
  (let* ((split (or (search (format nil "~C~C~C~C" #\Return #\Newline #\Return #\Newline) text)
                    (search (format nil "~C~C" #\Newline #\Newline) text)))
         (head (if split (subseq text 0 split) text))
         (body (if split (string-left-trim '(#\Return #\Newline) (subseq text split)) ""))
         (lines (mapcar (lambda (line) (string-right-trim '(#\Return) line)) (lines head)))
         (status (let ((first (first lines)))
                   (and first (parse-int (second (uiop:split-string first :separator " ")))))))
    (values status
            (loop for line in (rest lines)
                  for colon = (position #\: line)
                  when colon collect (cons (string-downcase (subseq line 0 colon)) (trim (subseq line (1+ colon)))))
            body)))

(defun poll-notifications (host)
  "Ask HOST for new notifications; when there are any, mark the work items
and the threads of the PRs they name stale."
  (destructuring-bind (&optional checked last-modified interval newest) (cache-get *gh-notifications* host)
    (declare (ignore checked))
    (multiple-value-bind (out ok err)
        (capture-output (append (list "gh" "api" "--hostname" host "-i" "notifications")
                                (when last-modified (list "-H" (format nil "If-Modified-Since: ~A" last-modified))))
                        :environment (or *client-environment* (sb-ext:posix-environ)))
      (declare (ignore ok))
      (multiple-value-bind (status headers body) (parse-http-reply out)
        (let ((now (unix-now))
              (interval (or (parse-int (cdr (assoc "x-poll-interval" headers :test #'equal))) interval))
              (modified (or (cdr (assoc "last-modified" headers :test #'equal)) last-modified)))
          (cond ((eql status 200)
                 (let* ((notes (ignore-errors (parse-json body)))
                        (fresh (remove-if-not (lambda (note) (and newest (string> (or (jget note "updated_at") "") newest)))
                                              (if (listp notes) notes '())))
                        (latest (reduce (lambda (a b) (if (string> a b) a b))
                                        (mapcar (lambda (note) (or (jget note "updated_at") "")) (if (listp notes) notes '()))
                                        :initial-value (or newest ""))))
                   (cache-put *gh-notifications* host (list now modified interval latest))
                   (when fresh
                     (let ((items (cache-get *work-items* host)))
                       (when items (setf (work-items-fetched items) 0)))
                     (dolist (note fresh)
                       (let* ((url (or (jget note "subject" "url") ""))
                              (number (parse-int (subseq url (1+ (or (position #\/ url :from-end t) -1)))))
                              (repository (jget note "repository" "full_name"))
                              (forge (and repository (name-with-owner-forge host repository))))
                         (when (and forge number)
                           (cache-remove *threads* (cons (forge-key forge) number))))))))
                ((eql status 304) (cache-put *gh-notifications* host (list now modified interval newest)))
                (t (log-message "agents: notifications: ~A ~A" (or status "") (trim err))
                   (cache-put *gh-notifications* host (list now last-modified interval newest)))))))))

(defun notifications-due-p (host now)
  (destructuring-bind (&optional checked last-modified interval newest) (cache-get *gh-notifications* host)
    (declare (ignore last-modified newest))
    (or (null checked) (>= (- now checked) (max *notifications-interval* (or interval 0))))))

(defun refresh-in-background (pr-questions details hosts &key notification-hosts chain-hosts)
  "Ask GitHub, in one background thread, about branch PR-QUESTIONS (in
git-worktree-status's format), the PR DETAILS ((FORGE . NUMBER) ...) and the
work items of HOSTS. Anything already being fetched is skipped."
  (let ((details (claim (mapcar (lambda (d) (list :pr (forge-key (car d)) (cdr d) d)) details)))
        (hosts (claim (mapcar (lambda (host) (list :work-items host)) hosts)))
        (notification-hosts (claim (mapcar (lambda (host) (list :notifications host)) notification-hosts)))
        (chain-hosts (claim (mapcar (lambda (host) (list :chains host)) chain-hosts))))
    (when (or pr-questions details hosts notification-hosts chain-hosts)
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
                (dolist (host notification-hosts)
                  (poll-notifications (second host)))
                (dolist (host hosts)
                  (fetch-work-items (second host)))
                (dolist (host chain-hosts)
                  (fetch-issue-chains (second host))))
           (release (append details hosts notification-hosts chain-hosts))))))))

;;; Approvals: the rules, the teams and the files they turn on

(defun parse-branch-rules (rules now)
  "BRANCH-RULES from the REST answer RULES of rules/branches/BRANCH."
  (let ((count 0) (team-rules '()))
    (dolist (rule rules)
      (when (equal (jget rule "type") "pull_request")
        (setf count (max count (or (jget rule "parameters" "required_approving_review_count") 0)))
        (dolist (required (jget rule "parameters" "required_reviewers"))
          (when (equal (jget required "reviewer" "type") "Team")
            (pushnew (make-review-rule :team-id (jget required "reviewer" "id")
                                       :patterns (jget required "file_patterns")
                                       :count (or (jget required "minimum_approvals") 1))
                     team-rules
                     :test (lambda (a b) (and (eql (review-rule-team-id a) (review-rule-team-id b))
                                              (equal (review-rule-patterns a) (review-rule-patterns b)))))))))
    (make-branch-rules :fetched now :count count :rules (nreverse team-rules))))

(defun glob-match-p (pattern path &optional (p 0) (i 0))
  "Whether PATH matches the fnmatch PATTERN of a ruleset: * and ? stay within a
directory, **/ spans any number of them and ** anything."
  (let ((plen (length pattern)) (len (length path)))
    (cond ((= p plen) (= i len))
          ((and (< (1+ p) plen) (char= (char pattern p) #\*) (char= (char pattern (1+ p)) #\*))
           (if (and (< (+ p 2) plen) (char= (char pattern (+ p 2)) #\/))
               ;; **/ : here, or after any slash from here on
               (or (glob-match-p pattern path (+ p 3) i)
                   (loop for j from i below len
                         thereis (and (char= (char path j) #\/) (glob-match-p pattern path (+ p 3) (1+ j)))))
               (loop for j from i to len thereis (glob-match-p pattern path (+ p 2) j))))
          ((char= (char pattern p) #\*)
           (loop for j from i to len
                 thereis (glob-match-p pattern path (1+ p) j)
                 while (and (< j len) (char/= (char path j) #\/))))
          ((= i len) nil)
          ((char= (char pattern p) #\?)
           (and (char/= (char path i) #\/) (glob-match-p pattern path (1+ p) (1+ i))))
          (t (and (char= (char pattern p) (char path i)) (glob-match-p pattern path (1+ p) (1+ i)))))))

(defun github-rest (host path)
  "The parsed answer of the REST API at PATH on HOST, and an error message or NIL."
  (multiple-value-bind (out ok err)
      (capture-output (list "gh" "api" "--hostname" host path)
                      :environment (or *client-environment* (sb-ext:posix-environ)))
    (let ((reply (and (plusp (length out)) (ignore-errors (parse-json out)))))
      (if ok
          (values reply nil)
          (values nil (format nil "~A: ~A" host (trim (or (and (hash-table-p reply) (jget reply "message")) err ""))))))))

(defun pr-files-query (groups)
  "GraphQL for the changed files of the PRs in GROUPS, ((FORGE NUMBER ...) ...)."
  (let ((*pr-fields* "headRefOid files(first: 100) { nodes { path } }"))
    (pr-details-query groups)))

(defun branch-rules-of (forge branch)
  (and forge branch (cache-get *branch-rules* (cons (forge-key forge) branch))))

(defun fetch-approval-data (host prs)
  "Fetch what working out PRS' approvals takes, when stale: their branches'
rules, the teams those name, and the files of PRs that per-path rules may cover."
  (let ((now (unix-now)))
    (dolist (base (remove-duplicates (mapcar (lambda (pr) (cons (pr-info-forge pr) (pr-info-base-ref pr))) prs)
                                     :test #'equal))
      (destructuring-bind (forge . branch) base
        (let ((known (branch-rules-of forge branch)))
          (when (and forge branch (or (null known) (> (- now (branch-rules-fetched known)) *branch-rules-ttl*)))
            (multiple-value-bind (rules error)
                (github-rest host (format nil "repos/~A/~A/rules/branches/~A" (second forge) (third forge) branch))
              (when error (log-message "github: rules of ~A: ~A" branch error))
              (cache-put *branch-rules* (cons (forge-key forge) branch)
                         (if error
                             (let ((old (or known (make-branch-rules))))
                               (setf (branch-rules-fetched old) now (branch-rules-error old) error)
                               old)
                             (parse-branch-rules rules now))))))))
    (let ((teams (remove-duplicates
                  (loop for pr in prs
                        for rules = (branch-rules-of (pr-info-forge pr) (pr-info-base-ref pr))
                        when rules append (mapcar #'review-rule-team-id (branch-rules-rules rules))))))
      (dolist (team teams)
        (let ((known (cache-get *team-members* (cons host team))))
          (when (or (null known) (> (- now (first known)) *team-members-ttl*))
            (let ((about (github-rest host (format nil "teams/~D" team)))
                  (members (github-rest host (format nil "teams/~D/members?per_page=100" team))))
              (cache-put *team-members* (cons host team)
                         (list* now (or (jget about "name") (second known) (format nil "team ~D" team))
                                (if members
                                    (remove nil (mapcar (lambda (member) (jget member "login")) members))
                                    (cddr known)))))))))
    (let ((stale (remove-if-not
                  (lambda (pr)
                    (let ((rules (branch-rules-of (pr-info-forge pr) (pr-info-base-ref pr)))
                          (files (cache-get *pr-files* (pr-cache-key pr))))
                      (and rules (branch-rules-rules rules)
                           (or (null files) (not (equal (car files) (pr-info-head-oid pr)))))))
                  prs)))
      (loop for batch in (batches stale *pr-files-batch*)
            for groups = (mapcar (lambda (group) (cons (pr-info-forge (second group)) (mapcar #'pr-info-number (cdr group))))
                                 (group-by (lambda (pr) (forge-key (pr-info-forge pr))) batch))
            do (multiple-value-bind (data error) (github-graphql host (pr-files-query groups))
                 (when error (log-message "github: changed files: ~A" error))
                 (loop for (forge . numbers) in groups
                       for i from 0
                       for repo = (jget data (format nil "r~D" i))
                       do (loop for number in numbers
                                for j from 0
                                for node = (and repo (jget repo (format nil "p~D" j)))
                                when node
                                  do (cache-put *pr-files* (cons (forge-key forge) number)
                                                (cons (jget node "headRefOid")
                                                      (mapcar (lambda (file) (jget file "path"))
                                                              (jget node "files" "nodes")))))))))))

(defun team-name (host team-id)
  (or (second (cache-get *team-members* (cons host team-id))) (format nil "team ~D" team-id)))

(defun team-members (host team-id)
  "The logins of the team, or :UNKNOWN before they are fetched."
  (let ((known (cache-get *team-members* (cons host team-id))))
    (if known (cddr known) :unknown)))

(defun pr-approvals (pr)
  "How far PR has come with the approvals its branch's rules ask for: the
approvals it has and needs, as counts of the rules' units, and the names of
the teams still to approve. NIL while the rules, the files or the teams are
unknown. One approval can meet the count from anyone and a team's at once."
  (let* ((forge (pr-info-forge pr))
         (rules (branch-rules-of forge (pr-info-base-ref pr)))
         (files (and pr (cache-get *pr-files* (pr-cache-key pr))))
         (approvers (remove (pr-info-author pr) (reviewers-in pr "APPROVED") :test #'equal)))
    (when (and rules (null (branch-rules-error rules))
               (or (null (branch-rules-rules rules)) files))
      (let ((have (min (branch-rules-count rules) (length approvers)))
            (need (branch-rules-count rules))
            (missing '()))
        (dolist (rule (branch-rules-rules rules))
          (when (some (lambda (path) (some (lambda (pattern) (glob-match-p pattern path)) (review-rule-patterns rule)))
                      (cdr files))
            (let ((members (team-members (first forge) (review-rule-team-id rule))))
              (when (eq members :unknown) (return-from pr-approvals nil))
              (let ((got (min (review-rule-count rule)
                              (count-if (lambda (who) (member who members :test #'string-equal)) approvers))))
                (incf have got)
                (incf need (review-rule-count rule))
                (when (< got (review-rule-count rule))
                  (pushnew (team-name (first forge) (review-rule-team-id rule)) missing :test #'equal))))))
        (values have need (nreverse missing))))))

(defun pr-ready-p (pr)
  "Whether PR has the approvals it needs: as worked out from its rules, else as GitHub or anyone's approval says."
  (multiple-value-bind (have need) (pr-approvals pr)
    (if (and need (plusp need))
        (>= have need)
        (pr-approved-p pr))))

(defun needs-approval-of-p (pr login)
  "Whether LOGIN's approval would count toward a team PR still lacks."
  (multiple-value-bind (have need missing) (pr-approvals pr)
    (declare (ignore have need))
    (let* ((forge (pr-info-forge pr))
           (rules (branch-rules-of forge (pr-info-base-ref pr))))
      (and missing rules
           (some (lambda (rule)
                   (and (member (team-name (first forge) (review-rule-team-id rule)) missing :test #'equal)
                        (let ((members (team-members (first forge) (review-rule-team-id rule))))
                          (and (listp members) (member login members :test #'string-equal)))))
                 (branch-rules-rules rules))))))

;;; Reading the caches

(defun pr-details (forge number)
  (and forge number (cache-get *pr-details* (cons (forge-key forge) number))))

(defun viewer-login (forge)
  (let ((items (and forge (cache-get *work-items* (first forge)))))
    (and items (work-items-viewer items))))

(defun pending-review-p (pr)
  (and pr (equal (pr-info-state pr) "OPEN") (not (pr-info-draft pr))
       (member (pr-info-review-decision pr) '(nil "REVIEW_REQUIRED") :test #'equal)
       (pr-info-reviewers pr)))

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

(defun refresh-work-items (hosts)
  "Fetch the work items of HOSTS now, with every PR's review threads and the
issues' parents, in the background."
  (dolist (host hosts)
    (let ((items (cache-get *work-items* host)))
      (when items
        (dolist (pr (work-items-prs items))
          (cache-remove *threads* (pr-cache-key pr))))))
  (refresh-in-background '() '() hosts :chain-hosts hosts))

(defun refresh-stale-github (hosts &key pr-questions details)
  "Fetch in the background what is due for HOSTS: work items, notifications
and your issues, along with branch PR-QUESTIONS and PR DETAILS."
  (let ((now (unix-now)))
    (refresh-in-background
     pr-questions details
     (remove-if (lambda (host)
                  (let ((items (cache-get *work-items* host)))
                    (and items (< (- now (work-items-fetched items)) *work-items-ttl*))))
                hosts)
     :notification-hosts (remove-if-not (lambda (host) (notifications-due-p host now)) hosts)
     :chain-hosts (remove-if (lambda (host)
                               (let ((chains (cache-get *issue-chains* host)))
                                 (and chains (< (- now (first chains)) *issue-chains-ttl*))))
                             hosts))))

;;; Descriptions for the UIs

(defun reviewers-in (pr state)
  "Who left PR a latest review in STATE, such as \"APPROVED\"."
  (loop for (who . review) in (pr-info-reviews pr) when (equal review state) collect who))

(defun pr-approved-p (pr)
  "Whether PR is approved: as GitHub decides when the branch requires reviews,
else by anyone's approval."
  (let ((decision (pr-info-review-decision pr)))
    (or (equal decision "APPROVED")
        (and (null decision) (reviewers-in pr "APPROVED") (null (reviewers-in pr "CHANGES_REQUESTED"))))))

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

;;; Review threads, as the views read them

(defun threads-of (pr)
  "The review threads of PR, or NIL before they are fetched."
  (let ((known (and pr (pr-info-forge pr) (cache-get *threads* (pr-cache-key pr)))))
    (and known (pr-threads-threads known))))

(defun pr-mine-p (pr viewer)
  "Whether PR is yours: you wrote it or it is assigned to you."
  (and pr viewer (or (string-equal (or (pr-info-author pr) "") viewer)
                     (member viewer (pr-info-assignees pr) :test #'string-equal))))

(defun thread-waits-p (thread viewer)
  "Whether THREAD, open, has someone else's comment last."
  (and (not (thread-resolved thread)) (other-person-p (thread-last-author thread) viewer)))

(defun thread-mine-to-watch-p (thread pr viewer)
  "Whether THREAD concerns you: any open thread on your PR, else one you wrote in."
  (and (not (thread-resolved thread))
       (or (pr-mine-p pr viewer) (thread-viewer-in thread))))

(defun waiting-threads (pr viewer)
  "PR's open threads that concern you and wait on your reply."
  (remove-if-not (lambda (thread) (and (thread-mine-to-watch-p thread pr viewer) (thread-waits-p thread viewer)))
                 (threads-of pr)))

(defun thread-place (thread)
  "file:line of THREAD, or the file alone."
  (let* ((path (or (thread-path thread) "?"))
         (file (subseq path (1+ (or (position #\/ path :from-end t) -1)))))
    (format nil "~A~@[:~D~]" file (thread-line thread))))

(defun thread-state-text (thread viewer)
  (format nil "~A~:[ · ~A~;~*~]~[~;~:; · ~:*~D comments~]"
          (cond ((thread-resolved thread) "resolved")
                ((thread-waits-p thread viewer) "waits on you")
                ((thread-last-pending thread) "your reply is a draft")
                (t "you replied"))
          (or (not (thread-waits-p thread viewer))
              (equal (thread-last-author thread) (thread-first-author thread)))
          (thread-last-author thread)
          (thread-count thread)))

(defun rate-limit-text (hosts)
  "GitHub's GraphQL points left, as the last fetch of work items saw them."
  (let ((items (remove nil (mapcar (lambda (host) (cache-get *work-items* host)) hosts))))
    (loop for item in items
          when (work-items-rate-remaining item)
            return (format nil "~D/~D pts" (work-items-rate-remaining item) (work-items-rate-limit item)))))
