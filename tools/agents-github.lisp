(in-package #:tool-server-user)

;;; GitHub for the agents board: which PR an agent's branch holds (through
;;; git-worktree-status's *PULL-REQUESTS* cache and batched lookup), the PR's
;;; details, and your work items: issues assigned to you, your open PRs and
;;; review requests. Everything is fetched in background threads, one GraphQL
;;; request per host, and read from caches, so the scanner never waits.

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
  reviews    ; ((LOGIN . STATE) ...), each reviewer's latest
  closing    ; ((NUMBER . TITLE) ...), issues the PR closes
  base-ref updated-at mergeable default-branch
  forge fetched)

(defrecord issue-info number title url forge linked-branches)

(defrecord work-items viewer issues authored reviewing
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

;;; An issue with the chain of issues above it, the topmost first:
;;; ((NUMBER TITLE TYPE DONE TOTAL) ...), DONE and TOTAL counting sub-issues.
(defrecord issue-chain number type chain (done 0) (total 0))

(defcache *pr-details* "(FORGE-KEY . NUMBER) -> PR-INFO.")
(defcache *work-items* "Host -> WORK-ITEMS.")
(defcache *gh-hosts* "Host -> (TIME . WHETHER-GH-IS-LOGGED-IN).")
(defcache *threads* "(FORGE-KEY . NUMBER) -> PR-THREADS.")
(defcache *issue-chains* "Host -> (FETCHED ERROR . ((FORGE-KEY . NUMBER) . ISSUE-CHAIN) ...).")
(defcache *gh-notifications* "Host -> (CHECKED-AT LAST-MODIFIED INTERVAL NEWEST).")

;;; Parsing GitHub's answers (pure, for the tests)

(defparameter *pr-fields*
  "number title url state isDraft author { login } headRefName baseRefName reviewDecision
   updatedAt mergeable repository { nameWithOwner defaultBranchRef { name } }
   commits(last: 1) { nodes { commit { statusCheckRollup { state } } } }
   reviewRequests(first: 10) { nodes { requestedReviewer { ... on User { login } ... on Team { name } } } }
   latestReviews(first: 10) { nodes { author { login } state } }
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
   :base-ref (jget node "baseRefName") :updated-at (jget node "updatedAt")
   :mergeable (jget node "mergeable")
   :default-branch (jget node "repository" "defaultBranchRef" "name")
   :forge forge :fetched now))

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
       (search-query "commented" "is:open is:pr commenter:@me -author:@me archived:false sort:updated-desc" pr
                     :limit *involved-limit*)
       (search-query "reviewed" "is:open is:pr reviewed-by:@me -author:@me archived:false sort:updated-desc" pr
                     :limit *involved-limit*)))))

(defparameter *involved-aliases* '("commented" "reviewed")
  "Searches whose failure keeps the last answer rather than failing the fetch.")

(defun fetch-work-items-data (host)
  "The data of every query of WORK-ITEMS-QUERIES on HOST merged into one table,
an error message if a needed one failed, and whether the involved ones failed."
  (let ((replies (pmap (lambda (entry)
                         (multiple-value-bind (data error) (github-graphql host (cdr entry))
                           (list (car entry) data error)))
                       (work-items-queries)))
        (merged (make-hash-table :test 'equal))
        (error nil)
        (involved-failed nil))
    (loop for (alias data failure) in replies
          do (cond (data (maphash (lambda (key value) (setf (gethash key merged) value)) data))
                   ((member alias *involved-aliases* :test #'equal) (setf involved-failed t)
                    (log-message "agents: ~A: ~A" alias failure))
                   (t (setf error (or error failure)))))
    (values (and (null error) merged) error involved-failed)))

(defun threads-query (groups)
  "GraphQL for the review threads of the PRs in GROUPS, ((FORGE NUMBER ...) ...)."
  (let ((*pr-fields* *thread-fields*))
    (pr-details-query groups)))

(defparameter *chain-variants*
  '("issueType { name } subIssuesSummary { total completed }" "issueType { name }" "")
  "Fields of an issue tried in turn, as older GitHub servers lack the newer ones.")

(defparameter *chain-depth* 4 "Issues above each of yours that are fetched.")

(defun issue-chains-query (extra)
  "GraphQL for your open issues with up to *CHAIN-DEPTH* issues above each,
EXTRA being fields every issue gets."
  (let* ((level (format nil "number title ~A" extra))
         (parents (loop repeat *chain-depth*
                        for inner = level then (format nil "~A parent { ~A }" level inner)
                        finally (return inner))))
    (format nil "query { assigned: search(query: ~A, type: ISSUE, first: ~D) { nodes { ... on Issue { ~A
                 repository { nameWithOwner } parent { ~A } } } } }"
            (json-string "is:open is:issue assignee:@me archived:false sort:updated-desc")
            *work-items-limit* level parents)))

(defun parse-issue-chains (data host)
  "((FORGE-KEY . NUMBER) . ISSUE-CHAIN) for each issue in DATA."
  (loop for node in (jget data "assigned" "nodes")
        for forge = (name-with-owner-forge host (or (jget node "repository" "nameWithOwner") ""))
        when (and forge (jget node "number"))
          collect (cons (cons (forge-key forge) (jget node "number"))
                        (make-issue-chain
                         :number (jget node "number") :type (jget node "issueType" "name")
                         :done (or (jget node "subIssuesSummary" "completed") 0)
                         :total (or (jget node "subIssuesSummary" "total") 0)
                         :chain (loop for parent = (jget node "parent") then (jget parent "parent")
                                      while parent
                                      collect (list (jget parent "number") (jget parent "title")
                                                    (jget parent "issueType" "name")
                                                    (jget parent "subIssuesSummary" "completed")
                                                    (jget parent "subIssuesSummary" "total"))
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
                                           do (cache-put *pr-details* (cons (forge-key forge) number)
                                                         (parse-pr-info node forge now)))))))))

(declaim (ftype function pr-news notify-pr-news thread-news))

(defun work-items-prs (items)
  (append (work-items-authored items) (work-items-reviewing items) (work-items-involved items)))

(defun pr-cache-key (pr)
  (cons (forge-key (pr-info-forge pr)) (pr-info-number pr)))

(defun fetch-work-items (host)
  (multiple-value-bind (data error involved-failed) (fetch-work-items-data host)
    (let ((now (unix-now)))
      (if data
          (let ((items (parse-work-items data host now))
                (old (cache-get *work-items* host)))
            (when (and involved-failed old)
              (setf (work-items-involved items) (work-items-involved old)))
            (dolist (pr (work-items-prs items))
              (when (pr-info-forge pr)
                (cache-put *pr-details* (pr-cache-key pr) pr)))
            (when (and old (work-items-viewer old) (null (work-items-error old)))
              (dolist (pr (work-items-authored items))
                (let ((before (find (pr-info-number pr) (work-items-authored old) :key #'pr-info-number)))
                  (when (and before (equal (forge-key (pr-info-forge before)) (forge-key (pr-info-forge pr))))
                    (notify-pr-news pr (pr-news before pr (work-items-viewer items)))))))
            (cache-put *work-items* host items)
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
    (dolist (extra *chain-variants*)
      (multiple-value-bind (data error) (github-graphql host (issue-chains-query extra))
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
                hosts)
     :notification-hosts (remove-if-not (lambda (host) (notifications-due-p host now)) hosts)
     :chain-hosts (remove-if (lambda (host)
                               (let ((chains (cache-get *issue-chains* host)))
                                 (and chains (< (- now (first chains)) *issue-chains-ttl*))))
                             hosts))))

(pushnew 'github-resolver *work-resolvers*)

(defun refresh-work-items (hosts)
  "Fetch the work items of HOSTS now, with every PR's review threads and the
issues' parents, in the background."
  (dolist (host hosts)
    (let ((items (cache-get *work-items* host)))
      (when items
        (dolist (pr (work-items-prs items))
          (cache-remove *threads* (pr-cache-key pr))))))
  (refresh-in-background '() '() hosts :chain-hosts hosts))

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

;;; Review threads, as the views read them

(defun threads-of (pr)
  "The review threads of PR, or NIL before they are fetched."
  (let ((known (and pr (pr-info-forge pr) (cache-get *threads* (pr-cache-key pr)))))
    (and known (pr-threads-threads known))))

(defun pr-mine-p (pr viewer)
  (and pr viewer (string-equal (or (pr-info-author pr) "") viewer)))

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
