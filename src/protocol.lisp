(in-package #:blackboard-wire)

(defun make-wire-lock (&optional name)
  "Portable lock: BT2 uses &key NAME; classic BT uses an optional name."
  (handler-case (apply #'bt2:make-lock (and name (list :name name)))
    (error ()
      (if name (bt2:make-lock name) (bt2:make-lock)))))

(defun board-of (host)
  "Blackboard for HOST (workspace or blackboard)."
  (cond
    ((typep host 'bb:workspace) (bb:workspace-blackboard host))
    ((typep host 'bb:blackboard) host)
    (t (error 'wire-error
              :message (format nil "not a blackboard or workspace: ~S" host)))))

(defun %workspace-of (host workspace)
  (or workspace (when (typep host 'bb:workspace) host)))

(defun wrap-watcher-handlers (bb wrapper)
  "Replace each watcher handler H with (FUNCALL WRAPPER H WATCHER).
   WRAPPER receives the previous handler and the watcher. Must run before
   the write that enqueues KSARs — enqueue snapshots the handler."
  (let ((board (board-of bb)))
    (dolist (w (bb:list-watchers board))
      (let ((inner (bb:watcher-handler w)))
        (when inner
          (setf (bb:watcher-handler w) (funcall wrapper inner w)))))
    board))

(defun run-in-ksar (host thunk &key workspace timeout)
  "Enqueue THUNK as a KSAR on HOST and drain the agenda.
   THUNK is (lambda (board ksar) ...). Returns (values result ksar).
   Errors inside the handler still fail the KSAR (board policy); the
   original cause is re-signaled here after the scheduler joins."
  (check-type thunk function)
  (call-with-wire-restarts
   (lambda ()
     (let* ((ws (%workspace-of host workspace))
            (board (board-of (or ws host)))
            (root (bb:find-root-bb board))
            (box (list :unset nil))
            (lock (make-wire-lock "wire-ksar"))
            (ksar (bb:make-ksar
                   :watcher-id :wire
                   :workspace ws
                   :blackboard board
                   :handler (lambda (board ksar)
                              (handler-bind
                                  ((wire-input-required
                                    (lambda (c)
                                      (bt2:with-lock-held (lock)
                                        (setf (first box) :input-required
                                              (second box) c))))
                                   (error
                                    (lambda (c)
                                      (unless (typep c 'bb:ksar-handler-error)
                                        (bt2:with-lock-held (lock)
                                          (setf (first box) :error
                                                (second box) c))))))
                                (let ((value (funcall thunk board ksar)))
                                  (bt2:with-lock-held (lock)
                                    (when (eq (first box) :unset)
                                      (setf (first box) :ok
                                            (second box) value)))
                                  value))))))
       (bb:enqueue-ksar root ksar)
       (bb:run-scheduler root :until-empty t :timeout (or timeout 10))
       (let ((status (bt2:with-lock-held (lock) (first box)))
             (payload (bt2:with-lock-held (lock) (second box))))
         (ecase status
           (:unset
            (error 'wire-error :message "KSAR did not run"))
           (:ok
            (values payload ksar))
           (:input-required
            (signal payload)
            (values payload ksar))
           (:error
            (error 'wire-error
                   :message (princ-to-string payload)
                   :cause payload))))))))

(defun invoke-operation-in-ksar (host cap op-name &rest args)
  "INVOKE-OPERATION on CAP inside a KSAR so board policy applies.
   HOST is a blackboard or workspace. CAP is a capability instance or name."
  (let* ((board (board-of host))
         (capability (cond
                       ((typep cap 'cap:capability) cap)
                       (t (or (cap:get-capability board cap)
                              (cap:get-capability host cap)
                              (cap:require-capability board cap))))))
    (run-in-ksar host
                 (lambda (board ksar)
                   (declare (ignore board ksar))
                   (apply #'cap:invoke-operation capability op-name args))
                 :workspace (%workspace-of host nil))))
