(in-package #:blackboard-wire/ag-ui)

(defun make-section-patch (key value &key (op "add"))
  "One JSON Patch object {op, path, value} for a section write.
   ag-ui-protocol STATE_DELTA stores these as a vector of hash-tables."
  (ag-ui:json-object "op" op
                     "path" (format nil "/~A" (string-downcase (symbol-name key)))
                     "value" value))

(defun %snapshot (board keys)
  (loop for key in keys
        collect (cons key (if (bb:section-bound-p board key)
                              (bb:read-section board key)
                              :absent))))

(defun %step-name (ksar watcher)
  (let ((id (or (and ksar (bb:ksar-watcher-id ksar))
                (and watcher (bb:watcher-id watcher))
                :ksar)))
    (if (stringp id)
        id
        (string-downcase (princ-to-string id)))))

(defun run-board-as-ag-ui-events (host thunk &key
                                            (watch '(:result))
                                            thread-id
                                            run-id
                                            timeout)
  "Collect AG-UI events for a board run.

   THUNK is (lambda (board) ...) and should write trigger sections then
   drain the scheduler. Watched section writes during a KSAR emit
   STATE_DELTA. RUN_STARTED / STEP_* / RUN_FINISHED always fire.

   Event objects are ag-ui-protocol subclasses (key-style camel on the
   schema; do not invent local event classes)."
  (call-with-wire-restarts
   (lambda ()
     (let* ((board (board-of host))
            (root (bb:find-root-bb board))
            (events (make-array 0 :adjustable t :fill-pointer 0))
            (lock (make-wire-lock "wire-ag-ui"))
            (thread-id (or thread-id "thread-board"))
            (run-id (or run-id (format nil "run-~A" (random 100000000))))
            (watched (or watch '(:result))))
       (labels ((emit (event)
                  (bt2:with-lock-held (lock)
                    (vector-push-extend event events))))
         (emit (ag-ui:make-run-started-event :thread-id thread-id :run-id run-id))
         (wrap-watcher-handlers
          board
          (lambda (inner watcher)
            (lambda (b ksar)
              (let ((step (%step-name ksar watcher))
                    (before (%snapshot b watched)))
                (emit (ag-ui:make-step-started-event :step-name step))
                (unwind-protect
                     (prog1 (funcall inner b ksar)
                       (dolist (key watched)
                         (let ((new (if (bb:section-bound-p b key)
                                        (bb:read-section b key)
                                        :absent))
                               (old (cdr (assoc key before))))
                           (unless (equal old new)
                             (emit (ag-ui:make-state-delta-event
                                    :delta (list (make-section-patch key new))))))))
                  (emit (ag-ui:make-step-finished-event :step-name step)))))))
         (if thunk
             (funcall thunk board)
             (bb:run-scheduler root :until-empty t :timeout (or timeout 10)))
         (emit (ag-ui:make-run-finished-event
                :thread-id thread-id
                :run-id run-id
                :result (bb:read-section board :result :default nil)))
         (coerce events 'list))))))
