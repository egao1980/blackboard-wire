(defpackage #:blackboard-wire/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:bb #:blackboard-protocol)
                    (#:mcp #:mcp-protocol)
                    (#:wire #:blackboard-wire)
                    (#:wire-mcp #:blackboard-wire/mcp)))

(in-package #:blackboard-wire/tests)
