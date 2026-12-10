(in-package #:tool-server-user)

;;; Desktop notifications: an agent that needs you, one that went quiet, a
;;; budget alert, and news on your PRs. Which ones come is set in the config:
;;;   (:notify (:needs-you t :github t :budget t :stalled nil :sound "Glass"))
;;; and (:notify nil) turns them all off.

(defparameter *notify-defaults* '(:needs-you t :github t :budget t :stalled nil :sound "Submarine"))

(defvar *notifications-enabled* t "Bound to NIL by the tests, so they never reach the desktop.")
(defvar *notify-baseline* nil "Whether the notifier has seen the registry once since the server started.")

(defun notify-option (key)
  (let ((config (agents-option :notify :default)))
    (cond ((null config) nil)
          ((and (listp config) (member key config)) (getf config key))
          (t (getf *notify-defaults* key)))))

(defun desktop-notify (title message &key subtitle)
  "Show a desktop notification, in the background. Text goes to osascript as
arguments, never into the script, so no quoting can break out of it."
  (log-message "notify~:[ (off)~;~]: ~A: ~A" *notifications-enabled* title message)
  (when *notifications-enabled*
    (let ((sound (notify-option :sound)))
      (run-in-background
       "agents notify"
       (lambda ()
         (cond ((probe-file "/usr/bin/osascript")
                (capture-output
                 (list "/usr/bin/osascript"
                       "-e" "on run argv"
                       "-e" (format nil "display notification (item 2 of argv) with title (item 1 of argv)~
                                         ~:[~; subtitle (item 3 of argv)~]~:[~; sound name (item 4 of argv)~]"
                                    subtitle (and (stringp sound) (plusp (length sound))))
                       "-e" "end run"
                       title message (or subtitle "") (if (stringp sound) sound ""))))
               (t (capture-output (list "notify-send" title
                                        (format nil "~@[~A~%~]~A" subtitle message))))))))))

(defun notify-agent-event (kind agent text)
  "Notify of KIND (:needs-you :stalled :budget) about AGENT, if the config wants it."
  (when (notify-option kind)
    (desktop-notify (format nil "~A~@[ · ~A~]" (agent-display-name agent) (and (ag-forge agent) (repo-name agent)))
                    (one-line text 180)
                    :subtitle (one-line (agent-label agent) 80))))

(defun notify-pass ()
  "After a scan: notify of agents that came to need you or went quiet. The
first pass after a start only takes note, so a restart does not replay."
  (let ((now (unix-now))
        (events '()))
    (with-agents-lock ()
      (loop for agent being the hash-values of *agents*
            do (when (and (eq (ag-state agent) :needs-you)
                          (not (eql (ag-notified agent) (ag-state-since agent))))
                 (setf (ag-notified agent) (ag-state-since agent))
                 (push (list :needs-you agent (or (ag-pending agent) "asks you something")) events))
               (when (and (agent-stalled-p agent now)
                          (not (eql (ag-stall-notified agent) (ag-active-at agent))))
                 (setf (ag-stall-notified agent) (ag-active-at agent))
                 (push (list :stalled agent
                             (format nil "Quiet for ~A~@[, running ~A~]"
                                     (short-age (agent-quiet-seconds agent now)) (agent-running-tool agent)))
                       events))))
    (when *notify-baseline*
      (loop for (kind agent text) in (nreverse events)
            do (notify-agent-event kind agent text)))
    (setf *notify-baseline* t)))

(pushnew 'notify-pass *scan-hooks*)

;;; News on your PRs, from comparing two fetches of your work items

(defun bot-login-p (login)
  (or (null login)
      (let ((login (string-downcase login)))
        (or (search "[bot]" login) (uiop:string-suffix-p login "-bot")
            (member login (agents-option :bots '("github-actions")) :test #'string-equal)))))

(defun other-person-p (login viewer)
  (and login (not (string-equal login (or viewer ""))) (not (bot-login-p login))))

(defun pr-news (old new viewer)
  "What changed on your PR between OLD and NEW, two PR-INFOs, as short phrases."
  (let ((news '()))
    (flet ((approvals (pr) (loop for (who . state) in (pr-info-reviews pr)
                                 when (and (equal state "APPROVED") (other-person-p who viewer)) collect who))
           (changes (pr) (loop for (who . state) in (pr-info-reviews pr)
                               when (and (equal state "CHANGES_REQUESTED") (other-person-p who viewer)) collect who)))
      (let ((approved (set-difference (approvals new) (approvals old) :test #'equal))
            (requested (set-difference (changes new) (changes old) :test #'equal)))
        (when approved (push (format nil "approved by ~{~A~^, ~}" approved) news))
        (when requested (push (format nil "changes requested by ~{~A~^, ~}" requested) news)))
      (when (and (member (pr-info-checks new) '("FAILURE" "ERROR") :test #'equal)
                 (not (member (pr-info-checks old) '("FAILURE" "ERROR") :test #'equal)))
        (push "CI failed" news))
      (when (and (equal (pr-info-mergeable new) "CONFLICTING")
                 (not (pr-info-draft new))   ; a draft's conflicts can wait
                 (not (member (pr-info-mergeable old) '("CONFLICTING" "UNKNOWN" nil) :test #'equal)))
        (push "has conflicts" news)))
    (nreverse news)))

(defun thread-news (old new viewer)
  "Phrases for the review comments in NEW, a PR's threads, that OLD lacked:
comments by others that now wait on you."
  (let ((count 0) (who '()))
    (dolist (thread new)
      (let ((before (find (thread-id thread) old :key #'thread-id :test #'equal)))
        (when (and (not (thread-resolved thread))
                   (other-person-p (thread-last-author thread) viewer)
                   (or (null before)
                       (not (equal (thread-last-url before) (thread-last-url thread)))))
          (incf count)
          (pushnew (thread-last-author thread) who :test #'equal))))
    (and (plusp count)
         (list (format nil "~D new comment~:P by ~{~A~^, ~}" count (nreverse who))))))

(defun notify-pr-news (pr news)
  (when (and news (notify-option :github))
    (desktop-notify (format nil "PR #~D~@[ · ~A~]" (pr-info-number pr) (third (pr-info-forge pr)))
                    (format nil "~{~A~^, ~}" news)
                    :subtitle (one-line (pr-info-title pr) 80))))
