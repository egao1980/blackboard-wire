(in-package #:blackboard-wire/tests)

(deftest catalogue-op-becomes-tool
  (multiple-value-bind (cat cap)
      (make-test-catalogue)
    (declare (ignore cap))
    (let* ((tools (blackboard-wire/mcp:catalogue-tools cat))
           (tool (find "communication/send-message" tools
                       :key #'mcp-protocol:mcp-tool-name :test #'equal)))
      (ok tool "catalogue op is listed as an MCP tool")
      (ok (hash-table-p (mcp-protocol:mcp-tool-input-schema tool)))
      (ok (equal "object"
                 (gethash "type" (mcp-protocol:mcp-tool-input-schema tool))))
      (ok (eq t (gethash "additionalProperties"
                        (mcp-protocol:mcp-tool-input-schema tool))))
      (ok (gethash "to" (gethash "properties"
                                 (mcp-protocol:mcp-tool-input-schema tool))))
      (ok (gethash "body" (gethash "properties"
                                   (mcp-protocol:mcp-tool-input-schema tool)))))))

(deftest call-catalogue-tool-invokes-operation
  (multiple-value-bind (cat cap)
      (make-test-catalogue)
    (let ((bb (blackboard-protocol:make-blackboard)))
      (capability-protocol:register-capability bb cap)
      (ok (equal '(:to "alice" :body "hi")
                 (blackboard-wire/mcp:call-catalogue-tool
                  cat "communication/send-message"
                  (mcp-protocol:json-object "to" "alice" "body" "hi")
                  :blackboard bb))))))

(deftest mcp-server-tools-call
  (multiple-value-bind (cat cap)
      (make-test-catalogue)
    (let* ((bb (blackboard-protocol:make-blackboard))
           (server (blackboard-wire/mcp:make-mcp-server-from-catalogue
                    cat :blackboard bb :name "wire-test")))
      (capability-protocol:register-capability bb cap)
      (ok (= 1 (length (mcp-protocol:list-tools server))))
      (let* ((result (mcp-protocol:call-tool
                      server "communication/send-message"
                      (mcp-protocol:json-object "to" "bob" "body" "yo")))
             (content (and (hash-table-p result) (gethash "content" result)))
             (text (and (vectorp content)
                        (plusp (length content))
                        (gethash "text" (aref content 0)))))
        (ok (hash-table-p result))
        (ok (search "bob" (or text "")))
        (ok (search "yo" (or text "")))))))

(deftest tool-name-roundtrip
  (ok (equal "code-editing/write-file"
             (blackboard-wire/mcp:tool-name-for :code-editing 'write-file)))
  (multiple-value-bind (cap op)
      (blackboard-wire/mcp:parse-tool-name "code-editing/write-file")
    (ok (eq :code-editing cap))
    (ok (equal "write-file" op))))
