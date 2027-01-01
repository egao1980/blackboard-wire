(in-package #:blackboard-wire/mcp)

;;; The sections of a board as one tool with an OP argument.
;;;
;;;   {"op":"list"}                            -> {"keys":[key...]}
;;;   {"op":"read","key":k}                    -> {"key":k,"value":text}, no value: unbound
;;;   {"op":"write","key":k,"value":text}      -> {"ok":true}
;;;   {"op":"remove","key":k}                  -> {"ok":true}
;;;   {"op":"update","changes":[{"op":"write","key":k,"value":text},
;;;                              {"op":"remove","key":k}...]} -> {"ok":true}
;;;   refused                                  -> isError, {"refused":[{"op":o,"key":k}...]}
;;;
;;; The answer is the structuredContent; the text says the same for a model.
;;;
;;; Gate. Every request is decided before the board is touched, in the thread
;;; of the call and outside the board's lock: (funcall decide operation key).
;;; Only the value :PERMIT lets it through. No function, an error in it, any
;;; other value: refused. An update is decided change by change and nothing is
;;; written unless all of them are permitted.
;;;
;;; What a refusal says: the operations and keys the client sent, no more. It
;;; is the same whether a section is bound or not, and it has no value, no old
;;; value and no text of the board's own gates.

(defun %permitted-p (decide operation key)
  (and decide
       (eq :permit
           (handler-case (funcall decide operation key)
             (serious-condition (c)
               (warn "The decide function of a section tool signalled ~S for ~(~A~)~@[ ~A~]: refused."
                     (type-of c) operation key)
               nil)))))

(defun %permitted-key (decide operation name)
  "The section key NAME spells when DECIDE permits OPERATION on it, or NIL.
   No keyword is made for a refused request: a name that is no keyword yet is
   shown to DECIDE as an uninterned symbol."
  (loop
    (let* ((symbol-name (string-upcase name))
           (known (find-symbol symbol-name :keyword)))
      (cond
        ((not (%permitted-p decide operation (or known (make-symbol symbol-name))))
         (return nil))
        (known (return known))
        ;; Reading needs no keyword: no section has this key.
        ((eq operation :read) (return (make-symbol symbol-name)))
        (t
         (multiple-value-bind (key status) (intern symbol-name :keyword)
           ;; Made by another thread since: now it may mean something to
           ;; DECIDE, so ask again.
           (unless status
             (return key))))))))

(defun %bad-arguments (why)
  (error 'wire-error :message (format nil "bad arguments: ~A" why)))

(defun %argument (arguments name)
  (if (hash-table-p arguments)
      (values (gethash name arguments))
      (%bad-arguments "not an object")))

(defun %key-argument (arguments)
  (let ((name (%argument arguments "key")))
    (if (%key-name-p name)
        name
        (%bad-arguments "\"key\" is a section key in lower case, without a colon or a space"))))

(defun %section-result (text &rest content)
  (let ((result (mcp:tool-result (list (mcp:make-text-content text)))))
    (setf (gethash "structuredContent" result)
          (apply #'mcp:json-object content))
    result))

(defun %refused-result (requests)
  "REQUESTS: (operation name), as the client sent them."
  (let ((result (mcp:tool-result
                 (list (mcp:make-text-content
                        (format nil "refused: ~{~{~(~A~)~@[ ~A~]~}~^, ~}~@[. ~A~]"
                                requests
                                (unless (member (first (first requests)) '(:list :read))
                                  "Nothing was changed."))))
                 :is-error t)))
    (setf (gethash "structuredContent" result)
          (mcp:json-object
           "refused"
           (map 'vector
                (lambda (request)
                  (destructuring-bind (operation name) request
                    (let ((op (string-downcase operation)))
                      (if name
                          (mcp:json-object "op" op "key" name)
                          (mcp:json-object "op" op)))))
                requests)))
    result))

(defun %list-op (board decide)
  (if (%permitted-p decide :list nil)
      (let ((names (sort (loop for key in (bb:list-sections board)
                               for name = (section-key-name key)
                               when (and name (%permitted-p decide :read key))
                                 collect name)
                         #'string<)))
        (%section-result (format nil "~:[no sections~;~:*~{~A~^~%~}~]" names)
                         "keys" (coerce names 'vector)))
      (%refused-result '((:list nil)))))

(defun %read-op (board decide name)
  (let ((key (%permitted-key decide :read name)))
    (if (null key)
        (%refused-result (list (list :read name)))
        (let* ((unbound (load-time-value (list nil)))
               (value (bb:read-section board key :default unbound)))
          (if (eq value unbound)
              (%section-result (format nil "~A is not bound" name) "key" name)
              (let ((text (section-value-text value)))
                (%section-result text "key" name "value" text)))))))

(defun %parse-change (change)
  "CHANGE, a JSON object, as (operation name text)."
  (let ((op (%argument change "op")))
    (cond
      ((equal op "write")
       (let ((text (%argument change "value")))
         (unless (stringp text)
           (%bad-arguments "a write needs \"value\", the text of an S-expression"))
         (list :write (%key-argument change) text)))
      ((equal op "remove")
       (list :remove (%key-argument change)))
      (t (%bad-arguments "the \"op\" of a change is \"write\" or \"remove\"")))))

(defun %refused-by-board (condition changes)
  "The CHANGES, as (operation name), that the SECTION-WRITE-REFUSED CONDITION
   objects to. Only what the client sent is named; a refusal that names none
   of it is a refusal of all."
  (let ((keys (loop for change in (bb:section-write-refused-changes condition)
                    collect (section-key-name (bb:section-change-key change)))))
    (flet ((request (change)
             (list (first change) (second change))))
      (or (loop for change in changes
                when (member (second change) keys :test #'equal)
                  collect (request change))
          (mapcar #'request changes)))))

(defun %update-op (board decide update changes)
  "CHANGES: a list of (operation name [text]). All of them or none. UPDATE is
   called with BOARD and the changes as UPDATE-SECTIONS takes them."
  (let* ((keys (loop for (operation name) in changes
                     collect (%permitted-key decide operation name)))
         (refused (loop for (operation name) in changes
                        for key in keys
                        unless key collect (list operation name))))
    (if refused
        (%refused-result refused)
        (let ((permitted (loop for (operation nil text) in changes
                               for key in keys
                               collect (if (eq operation :write)
                                           (list :write key (parse-section-value text))
                                           (list :remove key)))))
          (handler-case
              (progn
                (funcall update board permitted)
                (%section-result "ok" "ok" t))
            (bb:section-write-refused (c)
              (%refused-result (%refused-by-board c changes)))
            ;; A gate or the journal failed. Its text may quote a section.
            (error (c)
              (warn "A section update signalled ~S." (type-of c))
              (error 'wire-error :message "the board could not do the update")))))))

(defun call-section-tool (host arguments &key decide (update #'bb:update-sections))
  "Do one request on the sections of HOST (a blackboard or a workspace) and
   return the tool result. ARGUMENTS is the JSON object of SECTION-TOOL; other
   keys in it are ignored, so a tool of your own with more arguments can pass
   its own on.

   DECIDE is called with the operation (:LIST, :READ, :WRITE or :REMOVE) and
   the section key (NIL for :LIST), before the board is touched, in this
   thread. The request goes through only when it returns :PERMIT. Without
   DECIDE, when it signals an error, or when it returns anything else, T
   included, the request is refused. Each change of an update is decided, and
   one refusal refuses the update. A list has only the keys whose :READ is
   permitted. A key that is no keyword yet comes as an uninterned symbol.

   UPDATE does a permitted write, removal or update: it is called with the
   board and a list of changes, (:write key value) and (:remove key), in the
   order of the request, and its value is not looked at. The default is
   UPDATE-SECTIONS. A SECTION-WRITE-REFUSED out of it is a refusal; another
   error is a WIRE-ERROR that does not say which.

   A refusal is a result with isError. Arguments that make no sense signal
   WIRE-ERROR, which the MCP server makes a tool error."
  (let ((board (board-of host))
        (op (%argument arguments "op")))
    (cond
      ((equal op "list") (%list-op board decide))
      ((equal op "read") (%read-op board decide (%key-argument arguments)))
      ((member op '("write" "remove") :test #'equal)
       (%update-op board decide update (list (%parse-change arguments))))
      ((equal op "update")
       (let ((changes (%argument arguments "changes")))
         (unless (and (typep changes '(or list vector)) (not (stringp changes)))
           (%bad-arguments "\"changes\" is an array"))
         (%update-op board decide update (map 'list #'%parse-change changes))))
      (t (%bad-arguments "\"op\" is list, read, write, remove or update")))))

(defun %section-schema ()
  (flet ((object (&rest plist) (apply #'mcp:json-object plist)))
    (let ((key (object "type" "string"
                       "description" "Section key in lower case, e.g. plan or collab/tasks"))
          (value (object "type" "string"
                         "description" "The value as the text of one S-expression: 42, \"some text\" with its quotes, (:done t)")))
      (object
       "type" "object"
       "properties"
       (object "op" (object "type" "string"
                            "enum" (vector "list" "read" "write" "remove" "update"))
               "key" key
               "value" value
               "changes"
               (object "type" "array"
                       "description" "For update: written together, all or none"
                       "items"
                       (object "type" "object"
                               "properties"
                               (object "op" (object "type" "string"
                                                    "enum" (vector "write" "remove"))
                                       "key" key
                                       "value" value)
                               "required" (vector "op" "key"))))
       "required" (vector "op")))))

(defun section-tool (host &key decide (name "sections"))
  "An MCP tool that serves the sections of HOST, a blackboard or a workspace.
   DECIDE as in CALL-SECTION-TOOL: without it every request is refused.
   Register it with MCP-PROTOCOL:REGISTER-TOOL."
  (let ((board (board-of host)))
    (mcp:make-mcp-tool
     name
     :description "Sections of a shared blackboard. op: list | read (key) | write (key, value) | remove (key) | update (changes: all or none)."
     :input-schema (%section-schema)
     :handler (lambda (arguments)
                (call-section-tool board arguments :decide decide)))))
