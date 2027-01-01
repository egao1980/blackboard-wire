(defpackage #:blackboard-wire
  (:use #:cl)
  (:nicknames #:stack-blackboard-wire)
  (:local-nicknames (#:bb #:blackboard-protocol)
                    (#:cap #:capability-protocol)
                    (#:bt2 #:bordeaux-threads))
  (:export #:wire-error
           #:wire-error-message
           #:wire-error-cause
           #:wire-unknown-tool
           #:wire-unknown-tool-name
           #:wire-input-required
           #:wire-input-required-message
           #:call-with-wire-restarts
           #:with-wire-restarts
           #:signal-unknown-tool
           #:invoke-retry
           #:invoke-use-value
           #:invoke-skip
           #:board-of
           #:make-wire-lock
           #:run-in-ksar
           #:invoke-operation-in-ksar
           #:wrap-watcher-handlers
           #:wire-refused
           #:wire-refused-requests
           #:wire-unsupported
           #:wire-unsupported-operation
           #:wire-value-error)
  (:documentation
   "Thin adapters that run work inside a blackboard KSAR so agenda and
    serial-per-workspace policy govern execution."))

(in-package #:blackboard-wire)
