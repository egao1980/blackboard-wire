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
           #:make-mcp-server-from-catalogue
           ;; sections, serving side
           #:section-tool
           #:call-section-tool
           ;; the spelling of keys and values, for a tool with more ops
           #:section-key-name
           #:section-value-text
           #:parse-section-value
           ;; sections, client side
           #:remote-blackboard
           #:make-remote-blackboard
           #:remote-blackboard-client)
  (:documentation
   "Project capability-protocol operations as MCP tools. tools/call runs
    invoke-operation inside a KSAR. And the sections of a board: one tool that
    serves them through a decide function, and a stand-in for that board in
    another process."))

(in-package #:blackboard-wire/mcp)
