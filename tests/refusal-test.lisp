(in-package #:blackboard-wire/tests)

;;; demiurge#35 / blackboard-protocol#33: the operation runs on a KSAR worker.
;;; A policy chain bound around the call must hold there too.

(defclass counting-comm (mock-comm)
  ((sent :initform 0 :accessor sent-count)))

(defmethod capability-protocol:send-message :before ((cap counting-comm) to body &key)
  (declare (ignore to body))
  (incf (sent-count cap)))

(defun call-denied (function)
  "Call FUNCTION (catalogue capability board) under a chain that denies all.
Returns the number of bodies that ran and the kinds on record."
  (multiple-value-bind (catalogue cap)
      (make-test-catalogue (make-instance 'counting-comm))
    (let ((board (blackboard-protocol:make-blackboard))
          (chain (capability-protocol:make-policy-chain
                  :interceptors (list (capability-protocol:make-interceptor
                                       :name :deny
                                       :pre (lambda (invocation)
                                              (declare (ignore invocation))
                                              (capability-protocol:make-decision :deny :reason "no")))))))
      (capability-protocol:register-capability board cap)
      (capability-protocol:with-policy-chain chain
        (handler-case (funcall function catalogue cap board)
          (blackboard-wire:wire-error () nil)))
      (list (sent-count cap)
            (mapcar #'capability-protocol:decision-kind
                    (capability-protocol:policy-chain-log chain))))))

(deftest denied-operation-does-not-run-in-a-ksar
  (testing "invoke-operation-in-ksar"
    (ok (equal '(0 (:deny))
               (call-denied (lambda (catalogue cap board)
                              (declare (ignore catalogue))
                              (blackboard-wire:invoke-operation-in-ksar
                               board cap 'capability-protocol:send-message "bob" "yo"))))))
  (testing "call-catalogue-tool"
    (ok (equal '(0 (:deny))
               (call-denied (lambda (catalogue cap board)
                              (declare (ignore cap))
                              (blackboard-wire/mcp:call-catalogue-tool
                               catalogue "communication/send-message"
                               (mcp-protocol:json-object "to" "bob" "body" "yo")
                               :blackboard board))))))
  (testing "MCP tools/call"
    (ok (equal '(0 (:deny))
               (call-denied (lambda (catalogue cap board)
                              (declare (ignore cap))
                              (mcp-protocol:call-tool
                               (blackboard-wire/mcp:make-mcp-server-from-catalogue
                                catalogue :blackboard board :name "wire-test")
                               "communication/send-message"
                               (mcp-protocol:json-object "to" "bob" "body" "yo"))))))))
