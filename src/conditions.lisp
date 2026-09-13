(in-package #:blackboard-wire)

(define-condition wire-error (error)
  ((message :initarg :message :reader wire-error-message :initform nil)
   (cause :initarg :cause :reader wire-error-cause :initform nil))
  (:report (lambda (c s)
             (format s "blackboard-wire error~@[: ~A~]~@[: ~A~]"
                     (wire-error-message c)
                     (wire-error-cause c)))))

(define-condition wire-unknown-tool (wire-error)
  ((name :initarg :name :reader wire-unknown-tool-name :initform nil))
  (:report (lambda (c s)
             (format s "unknown catalogue tool ~S~@[: ~A~]"
                     (wire-unknown-tool-name c)
                     (wire-error-message c)))))

(define-condition wire-input-required (condition)
  ((message :initarg :message :reader wire-input-required-message :initform nil))
  (:report (lambda (c s)
             (format s "blackboard-wire input required~@[: ~A~]"
                     (wire-input-required-message c))))
  (:documentation
   "Non-error control. A2A maps this to :input-required. Durable HITL wait is A6."))

(defun call-with-wire-restarts (thunk)
  "Establish RETRY / USE-VALUE around THUNK."
  (tagbody
   :retry
     (return-from call-with-wire-restarts
       (restart-case (funcall thunk)
         (retry ()
           :report "Retry the wire operation"
           (go :retry))
         (use-value (value)
           :report "Use a supplied value instead"
           :interactive (lambda ()
                          (format *query-io* "Value to use: ")
                          (force-output *query-io*)
                          (list (read *query-io*)))
           value)))))

(defmacro with-wire-restarts (&body body)
  `(call-with-wire-restarts (lambda () ,@body)))

(defun signal-unknown-tool (name &optional message)
  "Signal WIRE-UNKNOWN-TOOL. USE-VALUE returns the supplied value; SKIP → NIL."
  (restart-case
      (error 'wire-unknown-tool
             :name name
             :message (or message (format nil "unknown tool ~S" name)))
    (use-value (value)
      :report "Use a supplied tool result"
      value)
    (skip ()
      :report "Skip the unknown tool"
      nil)))

(defun invoke-retry (&optional condition)
  (let ((r (find-restart 'retry condition)))
    (when r (invoke-restart r))))

(defun invoke-use-value (value &optional condition)
  (let ((r (find-restart 'use-value condition)))
    (when r (invoke-restart r value))))

(defun invoke-skip (&optional condition)
  (let ((r (find-restart 'skip condition)))
    (when r (invoke-restart r))))
