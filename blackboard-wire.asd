(defsystem "blackboard-wire"
  :version "0.2.0"
  :description "MCP / A2A / AG-UI adapters over blackboard-protocol for cl-stack"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "blackboard-protocol" "0.7.0") (:version "capability-protocol" "0.6.0") "bordeaux-threads")
  :properties (:cl-repo
               (:provides ("blackboard-wire"
                           "blackboard-wire/mcp"
                           "blackboard-wire/a2a"
                           "blackboard-wire/ag-ui")
                :ci (:with ("blackboard-wire/mcp"
                            "blackboard-wire/a2a"
                            "blackboard-wire/ag-ui"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "protocol"))
  :in-order-to ((test-op (test-op "blackboard-wire/tests"))))

(defsystem "blackboard-wire/mcp"
  :version "0.2.0"
  :description "Capability operations and the sections of a board as MCP tools; a remote board"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("blackboard-wire"
               (:version "mcp-protocol" "0.13.1")
               (:version "sexp-protocol" "0.9.0"))
  :serial t
  :pathname "src/mcp"
  :components ((:file "package")
               (:file "adapter")
               (:file "values")
               (:file "sections")
               (:file "remote"))
  :in-order-to ((test-op (test-op "blackboard-wire/tests"))))

(defsystem "blackboard-wire/a2a"
  :version "0.1.0"
  :description "Project a blackboard run as an A2A task"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("blackboard-wire" "a2a-protocol")
  :serial t
  :pathname "src/a2a"
  :components ((:file "package")
               (:file "adapter"))
  :in-order-to ((test-op (test-op "blackboard-wire/tests"))))

(defsystem "blackboard-wire/ag-ui"
  :version "0.1.0"
  :description "Project KSAR lifecycle and section writes as AG-UI events"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("blackboard-wire" "ag-ui-protocol")
  :serial t
  :pathname "src/ag-ui"
  :components ((:file "package")
               (:file "adapter"))
  :in-order-to ((test-op (test-op "blackboard-wire/tests"))))

(defsystem "blackboard-wire/tests"
  :depends-on ("blackboard-wire"
               "blackboard-wire/mcp"
               "blackboard-wire/a2a"
               "blackboard-wire/ag-ui"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               "rpc-backend-inprocess")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "core-test")
               (:file "mcp-test")
               (:file "refusal-test")
               (:file "sections-test")
               (:file "a2a-test")
               (:file "ag-ui-test")
               (:file "restarts-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
