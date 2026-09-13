(in-package #:blackboard-wire/tests)

(deftest ag-ui-collects-run-step-and-delta
  (let ((bb (blackboard-protocol:make-blackboard)))
    (install-coding-ks bb)
    (let* ((events (blackboard-wire/ag-ui:run-board-as-ag-ui-events
                    bb
                    (lambda (board)
                      (blackboard-protocol:write-section board :task "x")
                      (drain board))
                    :watch '(:result)
                    :thread-id "t1"
                    :run-id "r1"))
           (types (event-types events)))
      (ok (equal "RUN_STARTED" (first types)))
      (ok (equal "RUN_FINISHED" (car (last types))))
      (ok (find "STEP_STARTED" types :test #'equal))
      (ok (find "STEP_FINISHED" types :test #'equal))
      (ok (find "STATE_DELTA" types :test #'equal))
      (let ((delta (find-if (lambda (ev)
                              (equal "STATE_DELTA"
                                     (ag-ui-protocol:ag-ui-event-type ev)))
                            events)))
        (ok delta)
        (let* ((patch (aref (ag-ui-protocol:state-delta-patch delta) 0)))
          (ok (equal "add" (ag-ui-protocol:param patch "op")))
          (ok (equal "/result" (ag-ui-protocol:param patch "path")))
          (ok (equal "x" (ag-ui-protocol:param patch "value")))))
      (let ((json (ag-ui-protocol:decode-json
                   (ag-ui-protocol:encode-ag-ui-event (first events)))))
        (ok (equal "t1" (gethash "threadId" json))
            "RUN_STARTED encodes camelCase keys")))))
