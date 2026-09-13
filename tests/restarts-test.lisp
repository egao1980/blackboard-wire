(in-package #:blackboard-wire/tests)

(deftest unknown-tool-signals
  (let ((cat (capability-protocol:make-catalogue :world)))
    (ok (signals (blackboard-wire/mcp:call-catalogue-tool
                  cat "nope/op" nil)
                 'blackboard-wire:wire-unknown-tool))
    (ok (signals (blackboard-wire/mcp:call-catalogue-tool
                  cat "communication/send-message" nil)
                 'blackboard-wire:wire-unknown-tool))))

(deftest unknown-tool-use-value
  (let ((cat (capability-protocol:make-catalogue :world))
        (got nil))
    (handler-bind ((blackboard-wire:wire-unknown-tool
                    (lambda (c)
                      (use-value :fallback c))))
      (setf got (blackboard-wire/mcp:call-catalogue-tool
                 cat "communication/send-message" nil)))
    (ok (eq :fallback got))))

(deftest unknown-tool-skip
  (let ((cat (capability-protocol:make-catalogue :world))
        (got :unset))
    (handler-bind ((blackboard-wire:wire-unknown-tool
                    (lambda (c)
                      (blackboard-wire:invoke-skip c))))
      (setf got (blackboard-wire/mcp:call-catalogue-tool
                 cat "communication/send-message" nil)))
    (ok (null got))))

(deftest parse-tool-name-use-value
  (multiple-value-bind (cap op)
      (handler-bind ((blackboard-wire:wire-unknown-tool
                      (lambda (c)
                        (use-value (list :echo "ping") c))))
        (blackboard-wire/mcp:parse-tool-name "nonesuch"))
    (ok (eq :echo cap))
    (ok (equal "ping" op))))
