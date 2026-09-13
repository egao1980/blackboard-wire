(defpackage #:blackboard-wire/mcp
  (:use #:cl #:blackboard-wire)
  (:local-nicknames (#:bb #:blackboard-protocol)
                    (#:cap #:capability-protocol)
                    (#:mcp #:mcp-protocol))
  (:export #:operation-input-schema
           #:tool-name-for
           #:parse-tool-name
           #:catalogue-tools
           #:call-catalogue-tool
           #:make-mcp-server-from-catalogue)
  (:documentation
   "Project capability-protocol operations as MCP tools. tools/call runs
    invoke-operation inside a KSAR."))

(in-package #:blackboard-wire/mcp)
