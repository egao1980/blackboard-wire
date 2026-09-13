(in-package #:blackboard-wire/tests)

(deftest ksar-status-to-a2a
  (ok (eq :submitted (blackboard-wire/a2a:ksar-status-to-a2a :pending)))
  (ok (eq :working (blackboard-wire/a2a:ksar-status-to-a2a :running)))
  (ok (eq :completed (blackboard-wire/a2a:ksar-status-to-a2a :completed)))
  (ok (eq :failed (blackboard-wire/a2a:ksar-status-to-a2a :failed)))
  (ok (eq :input-required (blackboard-wire/a2a:ksar-status-to-a2a :input-required))))

(deftest board-run-completed-with-artifact
  (let ((bb (blackboard-protocol:make-blackboard)))
    (install-coding-ks bb)
    (let ((task (blackboard-wire/a2a:board-run-as-a2a-task
                 bb
                 :sections '(:result)
                 :trigger-key :task
                 :trigger-value "done")))
      (ok (eq :completed (a2a-protocol:a2a-task-state task)))
      (ok (plusp (length (a2a-protocol:a2a-task-artifacts task))))
      (let* ((art (first (a2a-protocol:a2a-task-artifacts task)))
             (part (first (a2a-protocol:a2a-artifact-parts art))))
        (ok (equal "result" (a2a-protocol:a2a-artifact-name art)))
        (ok (equal "done" (a2a-protocol:a2a-part-text part))))
      (ok (equal "done" (blackboard-protocol:read-section bb :result))))))

(deftest board-run-input-required
  (let ((bb (blackboard-protocol:make-blackboard)))
    (blackboard-protocol:watch
     bb :id 'ask :requires '(:task)
     :handler (lambda (board ksar)
                (declare (ignore board ksar))
                (signal 'blackboard-wire:wire-input-required
                        :message "need a human")))
    (let ((task (blackboard-wire/a2a:board-run-as-a2a-task
                 bb :trigger-key :task :trigger-value t
                 :sections '())))
      (ok (eq :input-required (a2a-protocol:a2a-task-state task))))))
