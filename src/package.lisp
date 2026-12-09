(defpackage #:tool-server
  (:use #:cl)
  (:export
   ;; Defining commands
   #:defcommand #:fail #:exit-with #:command-failed
   #:arg-pathname #:arg-directory #:*client-environment* #:client-getenv #:*client-pid*
   #:*backtrace-on-error*
   ;; Caches
   #:defcache #:cached #:cache-get #:cache-put #:cache-remove #:clear-cache
   ;; State
   #:defrecord #:copy-instance #:make-counter #:counter-value
   ;; Utilities
   #:capture-output #:run-streaming #:pmap #:make-command-thread #:run-in-background #:log-message
   #:parse-json #:jget #:json-string #:write-json #:to-json
   ;; Terminal
   #:with-terminal #:terminal-size #:terminal-write #:terminal-flush #:read-key
   #:terminal-closed #:display-width #:fit-to-width #:fit-spans-to-width #:link-style
   #:terminal-suspend #:terminal-resume #:run-on-terminal
   ;; Server
   #:start #:stop #:serve #:detach-from-terminal #:default-socket-path #:server-socket-path
   #:start-slynk #:stop-slynk))

(defpackage #:tool-server-user
  (:use #:cl #:tool-server)
  (:documentation "Home package for tools; commands run with *PACKAGE* bound to it."))
