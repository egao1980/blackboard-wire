(in-package #:blackboard-wire/tests)

(deftest board-of-workspace-and-blackboard
  (let* ((bb (blackboard-protocol:make-blackboard))
         (ws (blackboard-protocol:fork-workspace bb "job")))
    (ok (eq bb (blackboard-wire:board-of bb)))
    (ok (eq (blackboard-protocol:workspace-blackboard ws)
            (blackboard-wire:board-of ws)))
    (ok (signals (blackboard-wire:board-of :nope) 'blackboard-wire:wire-error))))

(deftest run-in-ksar-executes-thunk
  (let* ((bb (blackboard-protocol:make-blackboard))
         (got nil))
    (multiple-value-bind (value ksar)
        (blackboard-wire:run-in-ksar
         bb
         (lambda (board ksar)
           (declare (ignore ksar))
           (blackboard-protocol:write-section board :ran t)
           (setf got :ok)
           42))
      (ok (eql 42 value))
      (ok (eq :completed (blackboard-protocol:ksar-status ksar)))
      (ok (eq :ok got))
      (ok (eq t (blackboard-protocol:read-section bb :ran))))))

(deftest invoke-operation-in-ksar
  (let* ((bb (blackboard-protocol:make-blackboard))
         (cap (make-instance 'mock-comm)))
    (capability-protocol:register-capability bb cap)
    (ok (equal '(:to "alice" :body "hi")
               (blackboard-wire:invoke-operation-in-ksar
                bb cap 'capability-protocol:send-message "alice" "hi")))))

(deftest mock-coding-ks-writes-result
  (let ((bb (blackboard-protocol:make-blackboard)))
    (install-coding-ks bb)
    (blackboard-protocol:write-section bb :task "fix foo")
    (drain bb)
    (ok (equal "fix foo" (blackboard-protocol:read-section bb :result)))))
