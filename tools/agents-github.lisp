(in-package #:tool-server-user)

;;; GitHub for the agents board: which PR and issue each agent works on, from
;;; github.lisp's caches and git-worktree-status's branch lookups, and which
;;; of it to fetch again.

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

(defun linked-issue (forge branch)
  "The issue assigned to you that GitHub links to BRANCH of FORGE, or NIL."
  (let ((items (and forge (cache-get *work-items* (first forge)))))
    (when items
      (loop for issue in (work-items-issues items)
            when (and (equal (forge-key (issue-info-forge issue)) (forge-key forge))
                      (member branch (issue-info-linked-branches issue) :test #'equal))
              return (issue-info-number issue)))))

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
    (refresh-stale-github hosts :pr-questions questions :details details)))

(pushnew 'github-resolver *work-resolvers*)

