(in-package #:tool-server-user)

;;; Context on your work from outside GitHub: a JSON file another program
;;; keeps (the config's :context-file), saying per issue or PR what is
;;; expected of you next, whom it waits on, which workstream it belongs to and
;;; where its notes are. gh-status shows it beside the items and gathers the
;;; workstreams and the decisions waiting on you.
;;;
;;;   {"version": 1, "generated": ISO,
;;;    "items": {"owner/repo#N": {"next_me": "approve once CI is green",
;;;                               "waiting_on": "me" | "author" | "reviewer:LOGIN" | "ci" | "infra"
;;;                                             | "merge-order:owner/repo#M",
;;;                               "workstream": SLUG, "ledger": PATH, "updated": ISO}},
;;;    "workstreams": {SLUG: {"title": TEXT, "root": "owner/repo#N", "ledger": PATH}}}
;;;
;;; A key may also be "host/owner/repo#N"; without a host it is the default
;;; one's. The file is read again when it changes. Items GitHub has not told us
;;; about otherwise are fetched by number.

(defrecord context-note forge number next-me waiting-on workstream ledger updated)
(defrecord workstream slug title root ledger)  ; ROOT is (FORGE . NUMBER) or NIL
(defrecord work-context (notes '()) (workstreams '()) generated error)

(defcache *work-contexts* "Context file path -> WORK-CONTEXT, stamped with its write date.")
(defcache *item-details* "(FORGE-KEY . NUMBER) -> (FETCHED . PR-INFO or ISSUE-CHAIN), items fetched by number.")

(defparameter *item-details-ttl* 300 "Seconds before an item fetched by number is fetched again.")

(defun parse-item-key (key default-host)
  "(FORGE . NUMBER) from \"owner/repo#N\" or \"host/owner/repo#N\", or NIL."
  (let* ((hash (position #\# key :from-end t))
         (number (and hash (parse-integer key :start (1+ hash) :junk-allowed t)))
         (parts (and hash (uiop:split-string (subseq key 0 hash) :separator "/"))))
    (when (and number (plusp number))
      (case (length parts)
        (2 (cons (list default-host (first parts) (second parts)) number))
        (3 (cons parts number))))))

(defun parse-work-context (json default-host)
  "A WORK-CONTEXT from the parsed context file JSON."
  (flet ((key-of (text) (and (stringp text) (parse-item-key text default-host))))
    (make-work-context
     :generated (jget json "generated")
     :notes (let ((items (jget json "items")))
              (and (hash-table-p items)
                   (loop for key being the hash-keys of items using (hash-value item)
                         for place = (key-of key)
                         when (and place (hash-table-p item))
                           collect (make-context-note :forge (car place) :number (cdr place)
                                                      :next-me (jget item "next_me")
                                                      :waiting-on (jget item "waiting_on")
                                                      :workstream (jget item "workstream")
                                                      :ledger (jget item "ledger")
                                                      :updated (jget item "updated")))))
     :workstreams (let ((streams (jget json "workstreams")))
                    (and (hash-table-p streams)
                         (loop for slug being the hash-keys of streams using (hash-value stream)
                               when (hash-table-p stream)
                                 collect (make-workstream :slug slug :title (jget stream "title")
                                                          :root (key-of (jget stream "root"))
                                                          :ledger (jget stream "ledger"))))))))

(defvar *context-file* nil "The context file's path, when set; else the config's :context-file.")

(defun context-file ()
  (let ((path (or *context-file* (agents-option :context-file nil))))
    (and (stringp path) (expand-home path))))

(defun work-context (default-host)
  "The context file as a WORK-CONTEXT, or NIL when there is none. A file that
does not parse keeps what it last said, with an error."
  (let* ((path (context-file))
         (stamp (and path (ignore-errors (file-write-date path)))))
    (when stamp
      (cached (*work-contexts* path :stamp stamp)
        (let ((json (ignore-errors (parse-json (uiop:read-file-string path)))))
          (if (hash-table-p json)
              (parse-work-context json default-host)
              (let ((old (cdr (gethash path (tool-server::cache-table *work-contexts*)))))
                (make-work-context :notes (and old (work-context-notes old))
                                   :workstreams (and old (work-context-workstreams old))
                                   :error (format nil "~A does not parse" path)))))))))

(defun same-item-p (forge number note)
  (and (eql number (context-note-number note))
       (equal (forge-key forge) (forge-key (context-note-forge note)))))

(defun context-note (context forge number)
  (and context forge number
       (find-if (lambda (note) (same-item-p forge number note)) (work-context-notes context))))

(defun context-workstream (context slug)
  (and context slug (find slug (work-context-workstreams context) :key #'workstream-slug :test #'equal)))

(defun note-mine-p (note)
  (and note (string-equal (or (context-note-waiting-on note) "") "me")))

(defun note-decision-p (note)
  "Whether NOTE asks a decision or an approval of you."
  (and (note-mine-p note)
       (let ((next (string-left-trim " " (or (context-note-next-me note) ""))))
         (or (uiop:string-prefix-p "decide" (string-downcase next))
             (uiop:string-prefix-p "approve" (string-downcase next))))))

(defun note-stale-p (note activity)
  "Whether NOTE was written before ACTIVITY, the item's last change on GitHub (ISO 8601)."
  (let ((written (and note (context-note-updated note) (iso-8601-seconds (context-note-updated note))))
        (changed (and activity (iso-8601-seconds activity))))
    (and written changed (< written changed))))

(defun note-ledger (context note)
  "The ledger of NOTE, else of its workstream."
  (and note (or (context-note-ledger note)
                (let ((stream (context-workstream context (context-note-workstream note))))
                  (and stream (workstream-ledger stream))))))

;;; Items known by number only

(defparameter *issue-detail-fields*
  "number title url state issueType { name } subIssuesSummary { total completed }
   closedByPullRequestsReferences(first: 5, includeClosedPrs: true) {
     nodes { number state isDraft url repository { nameWithOwner } } }"
  "GraphQL fields of an issue fetched by number.")

(defun item-details-query (groups)
  "GraphQL for the issues or PRs in GROUPS, ((FORGE NUMBER ...) ...), aliased r0 i0 ..."
  (with-output-to-string (out)
    (write-string "query { " out)
    (loop for ((nil owner name) . numbers) in groups
          for i from 0
          do (format out "r~D: repository(owner: ~A, name: ~A) { " i (json-string owner) (json-string name))
             (loop for number in numbers
                   for j from 0
                   do (format out "i~D: issueOrPullRequest(number: ~D) { __typename ... on PullRequest { ~A } ... on Issue { ~A } } "
                              j number *pr-fields* *issue-detail-fields*))
             (write-string "} " out))
    (write-string "}" out)))

(defun parse-item-detail (node forge host now)
  "A PR-INFO or an ISSUE-CHAIN from NODE, an issueOrPullRequest."
  (if (equal (jget node "__typename") "PullRequest")
      (parse-pr-info node forge now)
      (make-issue-chain
       :number (jget node "number") :title (jget node "title") :url (jget node "url") :state (jget node "state")
       :type (jget node "issueType" "name") :forge forge
       :done (or (jget node "subIssuesSummary" "completed") 0) :total (or (jget node "subIssuesSummary" "total") 0)
       :prs (loop for pr in (jget node "closedByPullRequestsReferences" "nodes")
                  when (jget pr "number")
                    collect (make-pr-info :number (jget pr "number") :state (jget pr "state") :draft (jget pr "isDraft")
                                          :url (jget pr "url")
                                          :forge (name-with-owner-forge host (or (jget pr "repository" "nameWithOwner") "")))))))

(defun fetch-item-details (host places)
  "Fetch PLACES, ((FORGE . NUMBER) ...) on HOST, into *ITEM-DETAILS*; PRs go into *PR-DETAILS* too."
  (loop for batch in (batches places *pr-query-batch*)
        for groups = (mapcar (lambda (group) (cons (car (first (cdr group))) (mapcar #'cdr (cdr group))))
                             (group-by (lambda (place) (forge-key (car place))) batch))
        do (multiple-value-bind (data error) (github-graphql host (item-details-query groups))
             (when error (log-message "github: items by number: ~A" error))
             (let ((now (unix-now)))
               (loop for (forge . numbers) in groups
                     for i from 0
                     for repo = (jget data (format nil "r~D" i))
                     do (loop for number in numbers
                              for j from 0
                              for node = (and repo (jget repo (format nil "i~D" j)))
                              for key = (cons (forge-key forge) number)
                              do (if node
                                     (let ((item (parse-item-detail node forge host now)))
                                       (when (pr-info-p item) (cache-put *pr-details* key item))
                                       (cache-put *item-details* key (cons now item)))
                                     (cache-put *item-details* key
                                                (cons now (cdr (cache-get *item-details* key)))))))))
           (bump-generation)))

(defun known-item (forge number)
  "What is known of issue or PR NUMBER of FORGE: a PR-INFO or an ISSUE-CHAIN, or NIL."
  (let ((key (cons (forge-key forge) number)))
    (or (let ((items (cache-get *work-items* (first forge))))
          (and items (find-if (lambda (pr) (equal (pr-cache-key pr) key)) (work-items-prs items))))
        (cdr (cache-get *item-details* key))
        (cache-get *pr-details* key)
        (find-if (lambda (issue) (and (eql (issue-chain-number issue) number)
                                      (equal (forge-key (issue-chain-forge issue)) (car key))))
                 (issue-chains-of (first forge))))))

(defun refresh-context-items (context)
  "Fetch, in the background, the items CONTEXT names that are unknown or were
fetched by number too long ago."
  (when context
    (let* ((now (unix-now))
           (places (remove-duplicates
                    (append (mapcar (lambda (note) (cons (context-note-forge note) (context-note-number note)))
                                    (work-context-notes context))
                            (remove nil (mapcar #'workstream-root (work-context-workstreams context))))
                    :test #'equal :key (lambda (place) (cons (forge-key (car place)) (cdr place)))))
           (stale (remove-if (lambda (place)
                               (let ((fetched (cache-get *item-details* (cons (forge-key (car place)) (cdr place)))))
                                 (if fetched
                                     (< (- now (car fetched)) *item-details-ttl*)
                                     (known-item (car place) (cdr place)))))
                             places))
           (claimed (claim (mapcar (lambda (place) (list :item (forge-key (car place)) (cdr place) place)) stale))))
      (when claimed
        (run-in-background
         "github items by number"
         (lambda ()
           (unwind-protect
                (loop for (host . places) in (group-by #'caar (mapcar #'fourth claimed))
                      do (fetch-item-details host places))
             (release claimed))))))))
