(defsystem "tool-server"
  :description "Long-running SBCL image that serves CLI commands over a unix socket."
  :depends-on ((:require "sb-bsd-sockets") (:require "sb-posix"))
  :serial t
  :in-order-to ((test-op (test-op "tool-server/tests")))
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "commands")
                             (:file "cache")
                             (:file "util")
                             (:file "record")
                             (:file "json")
                             (:file "terminal")
                             (:file "server")
                             (:file "slynk")
                             (:file "builtins")))
               (:module "tools"
                :serial t
                :components ((:file "files")
                             (:file "git-worktrees")
                             (:file "git-worktrees-ui")
                             (:file "trigger-ci")
                             (:file "grit-git")
                             (:file "grit-log")
                             (:file "grit-ui")
                             (:file "grit-ai")
                             (:file "agents")
                             (:file "github")
                             (:file "agents-usage")
                             (:file "agents-github")
                             (:file "agents-notify")
                             (:file "agents-zellij")
                             (:file "agents-ui")
                             (:file "agents-views")
                             (:file "work-context")
                             (:file "gh-status")
                             (:file "agents-mcp")))))

(defsystem "tool-server/tests"
  :depends-on ("tool-server")
  :components ((:module "tests" :components ((:file "grit-tests") (:file "agents-tests"))))
  :perform (test-op (op system)
             (let ((grit (uiop:symbol-call '#:grit-tests '#:run-tests))
                   (agents (uiop:symbol-call '#:agents-tests '#:run-tests)))
               (unless (and grit agents)
                 (error "tests failed")))))
