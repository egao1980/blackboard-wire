(in-package #:blackboard-wire/a2a)

(defun ksar-status-to-a2a (status)
  "Map a blackboard KSAR/workspace status keyword to an A2A task state."
  (case status
    ((:pending :queued :submitted) :submitted)
    ((:running :working) :working)
    (:completed :completed)
    ((:failed :error) :failed)
    ((:input-required :input_required) :input-required)
    ((:canceled :cancelled) :canceled)
    ((:rejected) :rejected)
    (otherwise :submitted)))

(defun section-artifact (bb key)
  "A2A artifact for section KEY, or NIL when the section is unbound."
  (when (bb:section-bound-p bb key)
    (let ((value (bb:read-section bb key)))
      (a2a:make-a2a-artifact
       :name (string-downcase (symbol-name key))
       :parts (list (if (or (stringp value) (symbolp value) (numberp value))
                        (a2a:make-text-part value)
                        (a2a:make-data-part value)))))))

(defun board-run-as-a2a-task (host &key workspace
                                     (sections '(:result))
                                     task-id
                                     trigger-key
                                     trigger-value
                                     (run t)
                                     timeout)
  "Run the board agenda as an A2A task.

   Optional TRIGGER-KEY / TRIGGER-VALUE writes a section (typically :task)
   after handlers are wrapped, then drains the scheduler. Section values
   named in SECTIONS become task artifacts.

   `input_required` sets the A2A state; durable HITL wait is A6."
  (call-with-wire-restarts
   (lambda ()
     (let* ((ws (or workspace (when (typep host 'bb:workspace) host)))
            (board (board-of (or ws host)))
            (root (bb:find-root-bb board))
            (task (a2a:make-a2a-task :id task-id :state :submitted))
            (lock (make-wire-lock "wire-a2a"))
            (input-required nil)
            (failed nil)
            (last-status :submitted))
       (labels ((set-state (state)
                  (bt2:with-lock-held (lock)
                    (setf last-status state)
                    (setf (a2a:a2a-task-state task) state)))
                (note-input (c)
                  (bt2:with-lock-held (lock)
                    (setf input-required c))
                  (set-state :input-required))
                (note-fail (c)
                  (unless (typep c 'bb:ksar-handler-error)
                    (bt2:with-lock-held (lock)
                      (setf failed c))
                    (set-state :failed))))
         (set-state :working)
         (wrap-watcher-handlers
          board
          (lambda (inner watcher)
            (declare (ignore watcher))
            (lambda (b ksar)
              (set-state (ksar-status-to-a2a :running))
              (handler-bind ((wire-input-required #'note-input)
                             (error #'note-fail))
                (funcall inner b ksar))
              (set-state (ksar-status-to-a2a (bb:ksar-status ksar))))))
         (when trigger-key
           (bb:write-section board trigger-key trigger-value))
         (when run
           (bb:run-scheduler root :until-empty t :timeout (or timeout 10)))
         (setf (a2a:a2a-task-artifacts task)
               (remove nil (mapcar (lambda (key) (section-artifact board key))
                                   sections)))
         (cond
           (input-required (set-state :input-required))
           (failed (set-state :failed))
           ((eq last-status :failed) (set-state :failed))
           (t (set-state :completed)))
         task)))))
