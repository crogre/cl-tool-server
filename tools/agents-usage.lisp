(in-package #:tool-server-user)

;;; What each agent costs: tokens and an estimate in dollars at API list
;;; prices, and how full its context is. A thread of its own reads every
;;; transcript from the start, and the subagents' transcripts beside it, a few
;;; megabytes per pass, so the scanner never waits on a long one. Each budget
;;; threshold alerts once per session: a desktop notification, and a note the
;;; agent gets on its next prompt when the config sets :inject-alerts.

(defparameter *usage-interval* 3 "Seconds between passes over the transcripts.")
(defparameter *usage-chunk* (* 8 1024 1024) "Bytes of one transcript read per pass.")
(defparameter *subagent-list-ttl* 15 "Seconds between looking for new subagent transcripts.")

(defparameter *model-prices*
  '(("claude-fable-5-1" 10.0 50.0 0.25) ("claude-mythos-5-1" 10.0 50.0 0.25)
    ("claude-fable-5" 10.0 50.0 1.0) ("claude-mythos-5" 10.0 50.0 1.0)
    ("claude-opus-5-5" 4.0 20.0 0.20) ("claude-opus-5" 5.0 25.0 0.50)
    ("claude-opus-4-5" 5.0 25.0 0.50) ("claude-opus-4-6" 5.0 25.0 0.50)
    ("claude-opus-4-7" 5.0 25.0 0.50) ("claude-opus-4-8" 5.0 25.0 0.50)
    ("claude-opus-4" 15.0 75.0 1.50)
    ("claude-sonnet-5-5" 2.0 10.0 0.20) ("claude-sonnet-5" 2.0 10.0 0.20)
    ("claude-sonnet-4-6" 3.0 15.0 0.30) ("claude-sonnet-4" 3.0 15.0 0.30)
    ("claude-haiku-5-5" 1.0 5.0 0.10) ("claude-haiku-4-5" 1.0 5.0 0.10))
  "USD per million tokens of input, output and cache reads, by model id prefix;
the longest prefix wins. Cache writes cost 1.25 times input for 5 minutes and
2 times for an hour. These are list prices: on a subscription the figure is
what the API would have charged, not a bill.")

(defparameter *cost-alerts* '(5 15 30) "Dollar thresholds that alert, once each per session.")
(defparameter *context-alerts* '(200000 400000 700000) "Context sizes in tokens that alert.")

(defrecord usage-total
  (cost 0) (input 0) (output 0) (cache-read 0) (cache-write 0)
  (context 0) model
  (messages (make-hash-table :test 'equal)) ; message id -> what it last added: (COST IN OUT READ WRITE)
  (files (make-hash-table :test 'equal))    ; transcript path -> bytes counted
  (listed-at 0)                             ; when the subagent transcripts were last listed
  caught-up                                 ; whether the main transcript was read to its end once
  (alerted-cost 0) (alerted-context 0))     ; the highest thresholds already alerted

(defun model-price (model)
  (let ((best nil))
    (loop for entry in *model-prices*
          when (and (uiop:string-prefix-p (first entry) model)
                    (or (null best) (> (length (first entry)) (length (first best)))))
            do (setf best entry))
    (rest best)))

(defun usage-numbers (model usage)
  "(COST INPUT OUTPUT CACHE-READ CACHE-WRITE) of one API call's USAGE."
  (flet ((n (&rest keys) (let ((value (apply #'jget usage keys))) (if (numberp value) value 0))))
    (let* ((input (n "input_tokens"))
           (output (n "output_tokens"))
           (read (n "cache_read_input_tokens"))
           (write (n "cache_creation_input_tokens"))
           (split (jget usage "cache_creation"))
           (write-1h (if split (n "cache_creation" "ephemeral_1h_input_tokens") 0))
           (write-5m (if split (n "cache_creation" "ephemeral_5m_input_tokens") write))
           (price (model-price (or model "")))
           (cost (if price
                     (destructuring-bind (in out cached) price
                       (/ (+ (* input in) (* output out) (* read cached)
                             (* write-5m in 1.25) (* write-1h in 2.0))
                          1000000))
                     0)))
      (list (if (equal (jget usage "speed") "fast") (* 2 cost) cost) input output read write))))

(defun account-entry (total entry main)
  "Add one transcript ENTRY's API call to TOTAL. MAIN is false for a subagent's
transcript, whose calls cost but do not fill the agent's context. Claude Code
writes a message once per content block, so a message id counts once, at its
latest figures."
  (when (equal (jget entry "type") "assistant")
    (let* ((message (jget entry "message"))
           (usage (jget message "usage"))
           (model (jget message "model"))
           (id (or (jget message "id") (jget entry "requestId"))))
      (when (and (hash-table-p usage) (stringp id) (not (equal model "<synthetic>")))
        (let* ((numbers (usage-numbers model usage))
               (before (gethash id (usage-total-messages total) '(0 0 0 0 0)))
               (delta (mapcar #'- numbers before)))
          (setf (gethash id (usage-total-messages total)) numbers)
          (destructuring-bind (cost input output read write) delta
            (incf (usage-total-cost total) cost)
            (incf (usage-total-input total) input)
            (incf (usage-total-output total) output)
            (incf (usage-total-cache-read total) read)
            (incf (usage-total-cache-write total) write))
          (when (and main (not (jget entry "isSidechain")))
            (destructuring-bind (input read write) (list (second numbers) (fourth numbers) (fifth numbers))
              (setf (usage-total-context total) (+ input read write)))
            (when (stringp model) (setf (usage-total-model total) model))))))))

(defun account-file (total path main &optional (budget *usage-chunk*))
  "Count what is new in the transcript at PATH, at most BUDGET bytes of it.
Returns whether it reached the end."
  (let* ((files (usage-total-files total))
         (offset (gethash path files 0))
         (size (file-size path)))
    (cond ((null size) t)
          ((>= offset size) (when (> offset size) (setf (gethash path files) size)) t)
          (t
           (let* ((end (min size (+ offset budget)))
                  (octets (read-octets path offset end))
                  (newline (position 10 octets :from-end t))
                  ;; A line longer than the budget is skipped: its tail then fails to parse.
                  (span (if newline (1+ newline) (length octets))))
             (when newline
               (let ((text (sb-ext:octets-to-string
                            (coerce (subseq octets 0 span) '(simple-array (unsigned-byte 8) (*)))
                            :external-format '(:utf-8 :replacement #\?))))
                 (dolist (line (lines text))
                   (when (search "\"usage\"" line)
                     (let ((entry (ignore-errors (parse-json line))))
                       (when (hash-table-p entry) (account-entry total entry main)))))))
             (setf (gethash path files) (+ offset span))
             (>= end size))))))

(defun subagent-transcripts (transcript)
  "The subagents' transcripts of the session whose transcript is TRANSCRIPT."
  (let ((dir (concatenate 'string (subseq transcript 0 (- (length transcript) (length ".jsonl"))) "/subagents/")))
    (mapcar #'uiop:native-namestring (directory (concatenate 'string dir "*.jsonl")))))

(defun account-agent (agent total now)
  "Bring TOTAL, AGENT's usage, up to date. Returns whether the main transcript was read to its end."
  (let ((transcript (ag-transcript agent)))
    (when transcript
      (let ((done (account-file total transcript t)))
        (when (> (- now (usage-total-listed-at total)) *subagent-list-ttl*)
          (setf (usage-total-listed-at total) now)
          (dolist (path (subagent-transcripts transcript))
            (unless (gethash path (usage-total-files total))
              (setf (gethash path (usage-total-files total)) 0))))
        (loop for path being the hash-keys of (usage-total-files total)
              unless (equal path transcript)
                do (account-file total path nil))
        done))))

;;; Budget alerts

(defun crossed-threshold (value thresholds already)
  "The highest of THRESHOLDS that VALUE reached and that is above ALREADY, or NIL."
  (let ((reached (remove-if-not (lambda (threshold) (and (>= value threshold) (> threshold already)))
                                thresholds)))
    (and reached (reduce #'max reached))))

(declaim (ftype function notify-agent-event))

(defun budget-alerts (agent total)
  "Alert on the thresholds TOTAL newly crossed. Before the transcript was read
to its end once, thresholds are recorded silently: a server that starts beside
a long session should not alert about its past."
  (let ((cost (crossed-threshold (usage-total-cost total) (agents-option :cost-alerts *cost-alerts*)
                                 (usage-total-alerted-cost total)))
        (context (crossed-threshold (usage-total-context total)
                                    (agents-option :context-alerts *context-alerts*)
                                    (usage-total-alerted-context total))))
    (when cost (setf (usage-total-alerted-cost total) cost))
    (when context (setf (usage-total-alerted-context total) context))
    (when (and (usage-total-caught-up total) (or cost context))
      (let ((text (format nil "~{~A~^ ~}"
                          (append
                           (and cost (list (format nil "This session has cost about ~A at API list prices (alert at $~A)."
                                                   (format-cost (usage-total-cost total)) cost)))
                           (and context (list (format nil "Its context holds ~A tokens (alert at ~A)."
                                                      (format-tokens (usage-total-context total))
                                                      (format-tokens context))))))))
        (with-agents-lock ()
          (setf (ag-budget-note agent)
                (format nil "Budget alert from the user's agents board: ~A Tell the user, and offer ways to cut cost or context, such as /compact or a fresh session." text)))
        (notify-agent-event :budget agent text)))))

;;; The thread

(defun usage-pass ()
  (let ((now (unix-now))
        (agents (sb-thread:with-recursive-lock (*agents-lock*)
                  (loop for agent being the hash-values of *agents*
                        when (ag-transcript agent)
                          do (unless (ag-usage agent) (setf (ag-usage agent) (make-usage-total)))
                          and collect agent))))
    (dolist (agent agents)
      (let* ((total (ag-usage agent))
             (before (list (usage-total-cost total) (usage-total-context total))))
        (when (and (account-agent agent total now) (not (usage-total-caught-up total)))
          (budget-alerts agent total)   ; records what the past crossed, silently
          (setf (usage-total-caught-up total) t))
        (budget-alerts agent total)
        (unless (equal before (list (usage-total-cost total) (usage-total-context total)))
          (bump-generation))))))

(defvar *usage-thread* nil)
(defvar *usage-lock* (sb-thread:make-mutex :name "agents usage"))

(defun ensure-usage-thread ()
  (sb-thread:with-mutex (*usage-lock*)
    (unless (and *usage-thread* (sb-thread:thread-alive-p *usage-thread*))
      (setf *usage-thread*
            (run-in-background "agents usage"
                               (lambda ()
                                 (loop (handler-case (usage-pass)
                                         (error (condition) (log-message "agents usage: ~A" condition)))
                                       (sleep *usage-interval*))))))))

(pushnew 'ensure-usage-thread *scan-hooks*)
