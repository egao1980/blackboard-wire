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

;;; Sections of a board in another process (0.2.0).

(define-condition wire-refused (wire-error)
  ((requests :initarg :requests :reader wire-refused-requests :initform nil))
  (:documentation
   "The serving side refused a request on its sections. REQUESTS is a list of
    (operation key): :READ, :WRITE or :REMOVE and the key, or (:LIST NIL). It
    does not say whether a section is bound.")
  (:report (lambda (c s)
             (format s "refused: ~{~{~(~A~)~@[ ~S~]~}~^, ~}"
                     (wire-refused-requests c)))))

(define-condition wire-unsupported (wire-error)
  ((operation :initarg :operation :reader wire-unsupported-operation))
  (:documentation
   "The operation cannot work on a board in another process.")
  (:report (lambda (c s)
             (format s "~S does not work on a remote board~@[: ~A~]"
                     (wire-unsupported-operation c)
                     (wire-error-message c)))))

(define-condition wire-value-error (wire-error) ()
  (:documentation
   "A section key or value that cannot be written to the wire, or text from
    the wire that is not one."))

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
