(in-package #:blackboard-wire/mcp)

(defun %param-name (param)
  (let ((name (if (consp param) (car param) param)))
    (string-downcase (symbol-name name))))

(defun %param-type (param)
  (and (consp param) (second param)))

(defun %try-schema-emit (type)
  "Soft-use schema-protocol-json when it is already loaded."
  (let ((json (find-package :schema-protocol-json))
        (schema (find-package :schema-protocol)))
    (when (and json schema (symbolp type))
      (let ((emit (find-symbol "EMIT" json))
            (find-schema (find-symbol "FIND-SCHEMA" schema)))
        (when (and emit find-schema)
          (ignore-errors
            (let ((found (funcall find-schema type)))
              (when found (funcall emit found)))))))))

(defun %property-schema (param)
  (or (%try-schema-emit (%param-type param))
      (make-hash-table :test 'equal)))

(defun %params-json-schema (params)
  (let ((props (make-hash-table :test 'equal)))
    (dolist (param params)
      (setf (gethash (%param-name param) props) (%property-schema param)))
    (mcp:json-object "type" "object"
                     "additionalProperties" t
                     "properties" props)))

(defun operation-input-schema (op)
  "JSON Schema hash-table for CAPABILITY-OPERATION-PARAMS.
   Uses schema-protocol-json when loadable for typed params; otherwise
   an object with additionalProperties true and one property per name."
  (check-type op cap:capability-operation)
  (%params-json-schema (cap:capability-operation-params op)))

(defun tool-name-for (cap-name op-name)
  (format nil "~A/~A"
          (string-downcase (symbol-name cap-name))
          (string-downcase (symbol-name op-name))))

(defun parse-tool-name (name)
  "→ (values cap-name-keyword op-name-string)."
  (let* ((text (if (stringp name) name (string name)))
         (slash (position #\/ text)))
    (unless slash
      (let ((value (signal-unknown-tool
                    name "tool name must be capability/operation")))
        (return-from parse-tool-name
          (if (and (consp value) (= 2 (length value)))
              (values (first value) (second value))
              (values value nil)))))
    (values (intern (string-upcase (subseq text 0 slash)) :keyword)
            (string-downcase (subseq text (1+ slash))))))

(defun %arg-get (arguments key)
  (cond
    ((null arguments) nil)
    ((hash-table-p arguments)
     (or (gethash key arguments)
         (gethash (string-downcase key) arguments)
         (gethash (intern (string-upcase key) :keyword) arguments)))
    ((listp arguments)
     (or (getf arguments (intern (string-upcase key) :keyword))
         (cdr (assoc key arguments :test #'equal))
         (cdr (assoc (intern (string-upcase key) :keyword) arguments))))
    (t nil)))

(defun %arguments-for-op (op arguments)
  (loop for param in (cap:capability-operation-params op)
        collect (%arg-get arguments (%param-name param))))

(defun %find-operation (cap op-name)
  (find op-name (cap:capability-operations cap)
        :key (lambda (op)
               (string-downcase (symbol-name (cap:capability-operation-name op))))
        :test #'string=))

(defun call-catalogue-tool (catalogue name arguments &key blackboard workspace)
  "Look up NAME (capability/operation) on CATALOGUE and INVOKE-OPERATION
   inside a KSAR. Returns the invoke-operation result."
  (call-with-wire-restarts
   (lambda ()
     (multiple-value-bind (cap-name op-name) (parse-tool-name name)
       (unless (and cap-name op-name)
         (return-from call-catalogue-tool nil))
       (let ((cap (cap:get-capability catalogue cap-name)))
         (unless cap
           (return-from call-catalogue-tool
             (signal-unknown-tool
              name (format nil "capability ~S is not registered" cap-name))))
         (let ((op (%find-operation cap op-name)))
           (unless op
             (return-from call-catalogue-tool
               (signal-unknown-tool
                name (format nil "operation ~S not on ~S" op-name cap-name))))
           (let ((args (%arguments-for-op op arguments))
                 (board (or blackboard
                            (and workspace (bb:workspace-blackboard workspace))
                            (bb:make-blackboard))))
             (apply #'invoke-operation-in-ksar board cap
                    (cap:capability-operation-name op)
                    args))))))))

(defun catalogue-tools (catalogue &key blackboard workspace)
  "MCP tools for every operation on every capability registered on CATALOGUE."
  (loop for row in (cap:list-capabilities catalogue)
        for cap = (cap:get-capability catalogue (getf row :name))
        when cap
          nconc (loop for op in (cap:capability-operations cap)
                      collect
                      (let ((tool-name (tool-name-for (cap:capability-name cap)
                                                      (cap:capability-operation-name op))))
                        (mcp:make-mcp-tool
                         tool-name
                         :description (or (cap:capability-operation-doc op) "")
                         :input-schema (operation-input-schema op)
                         :handler (lambda (args)
                                    (call-catalogue-tool
                                     catalogue tool-name args
                                     :blackboard blackboard
                                     :workspace workspace)))))))

(defun make-mcp-server-from-catalogue (catalogue &key blackboard workspace
                                                   name version instructions)
  "MCP server whose tools/list and tools/call project CATALOGUE operations."
  (let ((server (make-instance 'mcp:mcp-server
                               :name (or name "blackboard-wire")
                               :version (or version "0.1.0")
                               :instructions instructions)))
    (dolist (tool (catalogue-tools catalogue
                                   :blackboard blackboard
                                   :workspace workspace))
      (mcp:register-tool server tool))
    server))
