(in-package #:blackboard-wire/mcp)

;;; A board in another process, reached through its SECTION-TOOL. It answers
;;; the section operations of blackboard-protocol; what needs the board in
;;; this process signals WIRE-UNSUPPORTED. It is not a subclass of BLACKBOARD:
;;; an operation this file does not know would then work on an empty local
;;; board.

(defclass remote-blackboard ()
  ((client :initarg :client :reader remote-blackboard-client)
   (tool-name :initarg :tool-name :reader %remote-tool-name)
   (arguments :initarg :arguments :reader %remote-arguments)
   (timeout :initarg :timeout :reader %remote-timeout))
  (:documentation
   "Stands for a blackboard that another process serves with SECTION-TOOL."))

(defmethod print-object ((board remote-blackboard) stream)
  (print-unreadable-object (board stream :type t :identity t)
    (format stream "~A" (%remote-tool-name board))))

(defun make-remote-blackboard (client &key (tool-name "sections") arguments timeout)
  "The board whose SECTION-TOOL the MCP server of CLIENT serves as TOOL-NAME.

   READ-SECTION, SECTION-BOUND-P, LIST-SECTIONS, WRITE-SECTION (without
   :MERGE-FN), REMOVE-SECTION and UPDATE-SECTIONS (with a list of changes) work
   on it, each in one call. Other board operations signal WIRE-UNSUPPORTED.

   A refused write signals BLACKBOARD-PROTOCOL:SECTION-WRITE-REFUSED, as on a
   local board; a refused read or list signals WIRE-REFUSED. Restarts: RETRY,
   USE-VALUE.

   ARGUMENTS is a plist of more arguments for each call, such as
   (\"space\" \"home\") for a tool that serves several boards. TIMEOUT: seconds
   for one call; NIL leaves it to CLIENT."
  (make-instance 'remote-blackboard :client client :tool-name tool-name
                                    :arguments arguments :timeout timeout))

(defun %json-list (value)
  "The elements of the JSON array VALUE, or NIL for anything else."
  (typecase value
    (string nil)
    (vector (coerce value 'list))
    (list value)))

(defun %remote-call (board &rest arguments)
  "Call the tool of BOARD. Returns (values CONTENT REFUSED): the structured
   content, or what the other side refused as a list of (op name). Another
   tool error signals WIRE-ERROR."
  (let* ((result (apply #'mcp:call-tool
                        (remote-blackboard-client board)
                        (%remote-tool-name board)
                        ;; The later entry of a name wins: "op" and the rest are ours.
                        (apply #'mcp:json-object
                               (append (%remote-arguments board) arguments))
                        (and (%remote-timeout board)
                             (list :timeout (%remote-timeout board)))))
         (content (and (hash-table-p result)
                       (gethash "structuredContent" result)))
         (refused (and (hash-table-p content) (gethash "refused" content))))
    (cond
      ((and (hash-table-p result) (eq t (gethash "isError" result)))
       (let ((requests (loop for request in (%json-list refused)
                             when (hash-table-p request)
                               collect (list (gethash "op" request)
                                             (gethash "key" request)))))
         (if requests
             (values nil requests)
             (error 'wire-error :message (%error-text result)))))
      ((hash-table-p content) (values content nil))
      (t (error 'wire-error
                :message "the answer is not one of a section tool")))))

(defun %error-text (result)
  (format nil "the other side says: ~{~A~^ ~}"
          (loop for block in (%json-list (gethash "content" result))
                when (and (hash-table-p block) (stringp (gethash "text" block)))
                  collect (gethash "text" block))))

(defun %remote-read (board key)
  "(values VALUE PRESENT-P) of KEY."
  (let ((name (%require-key-name key)))
    (multiple-value-bind (content refused) (%remote-call board "op" "read" "key" name)
      (when refused
        (error 'wire-refused :requests (list (list :read key))))
      (multiple-value-bind (text present) (gethash "value" content)
        (if present
            (values (parse-section-value text) t)
            (values nil nil))))))

(defun %signal-write-refused (changes refused)
  "REFUSED, as (op name), are those of CHANGES the other side named."
  (flet ((named-p (change)
           (member (list (string-downcase (first change)) (section-key-name (second change)))
                   refused :test #'equal)))
    (error 'bb:section-write-refused
           :message "by the process that owns the board"
           :changes (loop for (kind key value)
                            in (or (remove-if-not #'named-p changes) changes)
                          collect (bb:make-section-change kind key :value value)))))

(defun %remote-update (board changes)
  "CHANGES: (:WRITE key value) and (:REMOVE key), sent as one update."
  (multiple-value-bind (content refused)
      (%remote-call
       board "op" "update"
       "changes" (map 'vector
                      (lambda (change)
                        (destructuring-bind (kind key &optional value) change
                          (let ((name (%require-key-name key)))
                            (if (eq kind :write)
                                (mcp:json-object "op" "write" "key" name
                                                 "value" (section-value-text value))
                                (mcp:json-object "op" "remove" "key" name)))))
                      changes))
    (when refused
      (%signal-write-refused changes refused))
    (unless (eq t (gethash "ok" content))
      (error 'wire-error :message "the answer does not confirm the update"))
    t))

(defmethod bb:read-section ((board remote-blackboard) key &key default)
  (with-wire-restarts
    (multiple-value-bind (value present) (%remote-read board key)
      (if present value default))))

(defmethod bb:section-bound-p ((board remote-blackboard) key)
  (with-wire-restarts
    (nth-value 1 (%remote-read board key))))

(defmethod bb:list-sections ((board remote-blackboard))
  (with-wire-restarts
    (multiple-value-bind (content refused) (%remote-call board "op" "list")
      (when refused
        (error 'wire-refused :requests '((:list nil))))
      (loop for name in (%json-list (gethash "keys" content))
            unless (%key-name-p name)
              do (error 'wire-error :message "the answer has a key that is none")
            collect (intern (string-upcase name) :keyword)))))

(defmethod bb:write-section ((board remote-blackboard) key value &key merge-fn)
  (when merge-fn
    (error 'wire-unsupported :operation 'bb:write-section
                             :message ":merge-fn is a function of this process"))
  (with-wire-restarts
    (%remote-update board (list (list :write key value)))
    value))

(defmethod bb:remove-section ((board remote-blackboard) key)
  (with-wire-restarts
    (%remote-update board (list (list :remove key)))
    key))

(defmethod bb:update-sections ((board remote-blackboard) update)
  (error 'wire-unsupported
         :operation 'bb:update-sections
         :message "with a function; give it a list of (:write key value) and (:remove key)"))

(defmethod bb:update-sections ((board remote-blackboard) (changes list))
  (dolist (change changes)
    (unless (and (consp change)
                 (null (cdr (last change)))
                 (case (first change)
                   (:write (= 3 (length change)))
                   (:remove (= 2 (length change)))))
      (error 'bb:blackboard-error
             :message "a listed change is (:write key value) or (:remove key)")))
  (with-wire-restarts
    (or (null changes)
        (%remote-update board changes))))

;;; What needs the board in this process. FIND-ROOT-BB covers the functions
;;; that start at the root: section-write interceptors, the agenda, the error
;;; log.

(macrolet ((unsupported (&rest operations)
             `(progn
                ,@(loop for (name . lambda-list) in operations
                        collect `(defmethod ,name ((board remote-blackboard)
                                                   ,@lambda-list)
                                   (error 'wire-unsupported :operation ',name))))))
  (unsupported (bb:find-root-bb)
               (bb:watch &key &allow-other-keys)
               (bb:unwatch (id t))
               (bb:get-watcher (id t))
               (bb:list-watchers)
               (bb:enqueue-ksar (ksar t))
               (bb:requeue-ksar (ksar t) &key &allow-other-keys)
               (bb:run-scheduler &key &allow-other-keys)
               (bb:fork-workspace (name t) &key &allow-other-keys)
               (bb:list-workspaces &key &allow-other-keys)
               (bb:get-workspace (name t))))
