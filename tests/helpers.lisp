(in-package #:blackboard-wire/tests)

;;; Wave-1 mock coding-agent KS: write :result when :task is written.

(defclass mock-coding-ks (blackboard-protocol:knowledge-source)
  ())

(defmethod blackboard-protocol:ks-execute ((ks mock-coding-ks) board)
  (blackboard-protocol:write-section
   board :result (blackboard-protocol:read-section board :task)))

(defun install-coding-ks (bb &key (name 'coding) (requires '(:task)))
  (blackboard-protocol:register-ks
   bb (make-instance 'mock-coding-ks :name name)
   :requires requires))

(defun drain (bb &key (timeout 8))
  (blackboard-protocol:run-scheduler bb :until-empty t :timeout timeout)
  bb)

(defclass mock-comm (capability-protocol:communication-capability)
  ())

(defmethod capability-protocol:send-message ((cap mock-comm) to body &key)
  (list :to to :body body))

(defun make-test-catalogue (&optional (cap (make-instance 'mock-comm)))
  (let ((cat (capability-protocol:make-catalogue :world)))
    (capability-protocol:register-capability cat cap)
    (values cat cap)))

(defun event-types (events)
  (mapcar #'ag-ui-protocol:ag-ui-event-type events))
