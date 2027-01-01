(in-package #:blackboard-wire/tests)

;;; Issue #4: SECTION-TOOL and REMOTE-BLACKBOARD, over the in-process transport.

(defun permit-all (operation key)
  (declare (ignore operation key))
  :permit)

(defun serve-board (board &key decide (tool-name "sections"))
  "An MCP client connected to a server that serves the sections of BOARD."
  (let* ((server (make-instance 'mcp:mcp-server :name "board" :version "0"))
         (transport (rpc-backend-inprocess:make-inprocess-rpc-transport))
         (client (make-instance 'mcp:mcp-client :transport transport)))
    (mcp:register-tool server (wire-mcp:section-tool board :decide decide
                                                           :name tool-name))
    (mcp:serve-mcp server :transport transport)
    (mcp:mcp-initialize client)
    client))

(defun remote-of (board &key (decide #'permit-all))
  (wire-mcp:make-remote-blackboard (serve-board board :decide decide)))

(defun raw-call (client &rest arguments)
  (mcp:call-tool client "sections" (apply #'mcp:json-object arguments)))

(defun result-error-p (result)
  (eq t (gethash "isError" result)))

(defun result-text (result)
  "Everything RESULT says: its text and its structured content."
  (labels ((walk (x)
             (typecase x
               (string x)
               (hash-table (format nil "~{~A ~}"
                                   (loop for key being the hash-keys of x
                                           using (hash-value value)
                                         collect key collect (walk value))))
               ((or cons vector) (format nil "~{~A ~}" (map 'list #'walk x)))
               (t (princ-to-string x)))))
    (walk result)))

(defun sorted-keys (board)
  (sort (bb:list-sections board) #'string<))

(defun change-keys (condition)
  (mapcar #'bb:section-change-key (bb:section-write-refused-changes condition)))

(defmacro condition-of (type &body body)
  "The condition of TYPE that BODY signals, or NIL."
  `(handler-case (progn ,@body nil)
     (,type (c) c)))

;;; The section operations, the same on a local board and on its stand-in.

(deftest-parametrize section-operations
    ((remotep) :ids ("local" "remote") (nil) (t))
  (let* ((local (bb:make-blackboard))
         (board (if remotep (remote-of local) local)))
    (ok (null (bb:list-sections board)))
    (ok (null (bb:read-section board :plan)))
    (ok (eq :none (bb:read-section board :plan :default :none)))
    (ng (bb:section-bound-p board :plan))
    (ok (equal '(1 "two" :three) (bb:write-section board :plan '(1 "two" :three))))
    (ok (equal '(1 "two" :three) (bb:read-section board :plan)))
    (ok (bb:section-bound-p board :plan))
    ;; Bound to NIL is bound.
    (ok (null (bb:write-section board :collab/tasks nil)))
    (ok (bb:section-bound-p board :collab/tasks))
    (ok (null (bb:read-section board :collab/tasks :default :none)))
    (ok (equal '(:collab/tasks :plan) (sorted-keys board)))
    (ok (eq :plan (bb:remove-section board :plan)))
    (ok (eq :absent (bb:remove-section board :absent)))
    (ng (bb:section-bound-p board :plan))
    (ok (bb:update-sections board '((:write :a 1) (:write :b 2)
                                    (:remove :collab/tasks) (:write :a 3))))
    (ok (bb:update-sections board '()))
    (ok (equal '(:a :b) (sorted-keys board)))
    (ok (eql 3 (bb:read-section board :a)))
    (ok (signals (bb:update-sections board '((:write :ok 1) (:set :a 1)))
                 'bb:blackboard-error))
    (ng (bb:section-bound-p board :ok))
    ;; The owner has the same board.
    (ok (equal '(:a :b) (sorted-keys local)))))

(deftest-parametrize section-operations-on-a-refused-write
    ((remotep) :ids ("local" "remote") (nil) (t))
  ;; A gate on the board itself refuses, as it does for local code.
  (let* ((local (bb:make-blackboard))
         (board (if remotep (remote-of local) local)))
    (bb:write-section local :space/manifest "old secret")
    (bb:add-section-write-interceptor
     local 'gate
     (lambda (on changes)
       (declare (ignore on))
       (let ((refused (remove :space/manifest changes
                              :key #'bb:section-change-key :test-not #'eq)))
         (when refused
           (error 'bb:section-write-refused
                  :changes refused
                  :message (format nil "was ~S" (bb:section-change-old-value
                                                 (first refused))))))))
    (let ((refused (condition-of bb:section-write-refused
                     (bb:update-sections board '((:write :a 1)
                                                 (:write :space/manifest 2))))))
      (ok refused)
      (ok (equal '(:space/manifest) (change-keys refused)))
      (ok (eql 2 (bb:section-change-value
                  (first (bb:section-write-refused-changes refused))))))
    (ng (bb:section-bound-p board :a))
    (ok (equal "old secret" (bb:read-section board :space/manifest)))))

(deftest-parametrize section-values-cross-the-wire
    ((value)
     (nil) (t) (:some/keyword) (42) (-7/3) (1.5) (2.5d0) (#\a) (#\Newline)
     ("") ("two
 lines, \"quotes\" and λ")
     ('(1 (2 . 3) (("a" . 1) ("b" . 2)) . :end)) (#(1 #(2) "x"))
     ('(:|Mixed Case| :done t)) ((loop for i below 20000 collect i)))
  (let* ((local (bb:make-blackboard))
         (remote (remote-of local)))
    (bb:write-section remote :v value)
    (ok (equalp value (bb:read-section local :v)))
    (ok (equalp value (bb:read-section remote :v)))))

(defstruct a-struct)

(deftest-parametrize section-values-that-do-not-cross
    ((value)
     ('car) (''(:a :b)) ((make-hash-table)) ((make-a-struct)) ((list 1 (make-hash-table)))
     (#'car) ((let ((x (list 1))) (setf (cdr x) x)))
     ((let ((x nil)) (dotimes (i 5000 x) (setf x (list x))))))
  (let* ((local (bb:make-blackboard))
         (remote (remote-of local)))
    (ok (signals (bb:write-section remote :v value) 'wire:wire-value-error))
    (ng (bb:section-bound-p local :v))
    (bb:write-section local :v value)
    (ok (signals (bb:read-section remote :v) 'wire:wire-error))))

(deftest-parametrize section-keys-that-do-not-cross
    ((key) (:|Mixed|) (:|a b|) (:||) (:|:A|) ('car) ("plan"))
  (ok (signals (bb:read-section (remote-of (bb:make-blackboard)) key)
               'wire:wire-value-error)))

(deftest section-list-leaves-out-keys-with-no-wire-name
  (let ((local (bb:make-blackboard)))
    (bb:write-section local :|Mixed| 1)
    (bb:write-section local :plain 1)
    (ok (equal '(:plain) (bb:list-sections (remote-of local))))))

;;; What does not work on a board in another process.

(deftest remote-board-refuses-what-needs-the-board-here
  (let ((remote (remote-of (bb:make-blackboard))))
    (macrolet ((unsupported (&rest forms)
                 `(progn ,@(loop for form in forms
                                 collect `(ok (signals ,form
                                                  'wire:wire-unsupported))))))
      (unsupported
       (bb:update-sections remote (lambda (update) update))
       (bb:write-section remote :a 1 :merge-fn #'+)
       (bb:add-section-write-interceptor remote 'x #'list)
       (bb:remove-section-write-interceptor remote 'x)
       (bb:list-section-write-interceptors remote)
       (bb:watch remote :id 'x :requires '(:a) :handler #'list)
       (bb:unwatch remote 'x)
       (bb:get-watcher remote 'x)
       (bb:list-watchers remote)
       (bb:fork-workspace remote "w")
       (bb:get-workspace remote "w")
       (bb:list-workspaces remote)
       (bb:run-scheduler remote :until-empty t)))
    (ok (search "UPDATE-SECTIONS"
                (princ-to-string (condition-of wire:wire-unsupported
                                   (bb:update-sections remote #'list)))))))

;;; The gate.

(defparameter *requests*
  '(("op" "list") ("op" "read" "key" "a") ("op" "read" "key" "unbound")
    ("op" "write" "key" "a" "value" "2") ("op" "remove" "key" "a")
    ("op" "update" "changes" :changes))
  "Every operation of the tool.")

(defun call-request (client request)
  (apply #'raw-call client
         (substitute (vector (mcp:json-object "op" "write" "key" "a" "value" "2")
                             (mcp:json-object "op" "remove" "key" "b"))
                     :changes request)))

(deftest-parametrize section-tool-fails-closed
    ((decide) :ids ("none" "nil" "t" "ask" "forbid" "values" "error" "deep")
     (nil)
     ((constantly nil))
     ((constantly t))
     ((constantly :ask))
     ((constantly :forbid))
     ((lambda (operation key) (values operation key :permit)))
     ((lambda (operation key) (error "broken on ~S ~S" operation key)))
     ((lambda (operation) operation)))
  (let* ((board (bb:make-blackboard))
         (client (serve-board board :decide decide)))
    (bb:write-section board :a "hidden")
    (dolist (request *requests*)
      (handler-bind ((warning #'muffle-warning))
        (let ((result (call-request client request)))
          (ok (result-error-p result))
          (ng (search "hidden" (result-text result)))
          (ok (search "refused" (result-text result))))))
    (ok (equal "hidden" (bb:read-section board :a)))
    (ok (equal '(:a) (bb:list-sections board)))))

(defun only-public (operation key)
  "Permits what touches :PUBLIC/... and the listing."
  (cond ((eq operation :list) :permit)
        ((eql 0 (search "PUBLIC/" (symbol-name key))) :permit)))

(deftest section-list-hides-what-reading-refuses
  (let* ((local (bb:make-blackboard))
         (remote (remote-of local :decide #'only-public)))
    (bb:write-section local :public/a 1)
    (bb:write-section local :secret/b 2)
    (ok (equal '(:public/a) (bb:list-sections remote)))
    (ng (search "secret" (result-text (raw-call (wire-mcp:remote-blackboard-client
                                                 remote)
                                                "op" "list"))))))

(deftest section-read-refusal-does-not-say-whether-it-is-bound
  (let* ((local (bb:make-blackboard))
         (client (serve-board local :decide #'only-public))
         (unbound (result-text (raw-call client "op" "read" "key" "secret/b"))))
    (bb:write-section local :secret/b "contents")
    (ok (equal unbound
               (result-text (raw-call client "op" "read" "key" "secret/b"))))
    (let ((remote (wire-mcp:make-remote-blackboard client)))
      (ok (equal '((:read :secret/b))
                 (wire:wire-refused-requests
                  (condition-of wire:wire-refused
                    (bb:read-section remote :secret/b)))))
      (ok (signals (bb:section-bound-p remote :secret/b) 'wire:wire-refused)))))

(deftest section-refused-list-is-a-condition
  (let ((remote (remote-of (bb:make-blackboard) :decide (constantly nil))))
    (ok (equal '((:list nil))
               (wire:wire-refused-requests
                (condition-of wire:wire-refused (bb:list-sections remote)))))))

(deftest section-update-is-all-or-nothing-with-one-refused-change
  (let* ((local (bb:make-blackboard))
         (remote (remote-of local :decide #'only-public))
         (fired 0))
    (bb:write-section local :public/a 1)
    (bb:write-section local :secret/b "old contents")
    (bb:add-section-write-interceptor
     local 'count (lambda (board changes)
                    (declare (ignore board changes))
                    (incf fired)))
    (let ((refused (condition-of bb:section-write-refused
                     (bb:update-sections remote '((:write :public/a 2)
                                                  (:write :secret/b 3)
                                                  (:remove :public/c)
                                                  (:remove :secret/d))))))
      (ok (equal '(:secret/b :secret/d) (change-keys refused)))
      (ng (search "contents" (princ-to-string refused))))
    (ok (zerop fired))
    (ok (eql 1 (bb:read-section local :public/a)))
    (ok (equal "old contents" (bb:read-section local :secret/b)))))

(deftest section-refusal-names-only-what-the-client-sent
  ;; The board's own gate names another section and quotes a value.
  (let* ((local (bb:make-blackboard))
         (client (serve-board local :decide #'permit-all)))
    (bb:add-section-write-interceptor
     local 'gate
     (lambda (board changes)
       (declare (ignore board changes))
       (error 'bb:section-write-refused
              :changes (list (bb:make-section-change :write :hidden-key
                                                     :value "contents"))
              :message "contents")))
    (let* ((result (raw-call client "op" "write" "key" "a" "value" "1"))
           (text (result-text result)))
      (ok (result-error-p result))
      (ok (search "write a" text))
      (ng (search "hidden-key" text))
      (ng (search "contents" text)))
    (ok (null (bb:list-sections local)))))

(deftest section-update-that-breaks-says-nothing-about-the-board
  (let* ((local (bb:make-blackboard))
         (client (serve-board local :decide #'permit-all)))
    (bb:add-section-write-interceptor
     local 'broken (lambda (board changes)
                     (declare (ignore board changes))
                     (error "contents")))
    (handler-bind ((warning #'muffle-warning))
      (let ((result (raw-call client "op" "write" "key" "a" "value" "1")))
        (ok (result-error-p result))
        (ng (search "contents" (result-text result))))
      (ok (signals (bb:write-section (wire-mcp:make-remote-blackboard client) :a 1)
                   'wire:wire-error)))
    (ok (null (bb:list-sections local)))))

(deftest section-decide-sees-the-keyword-and-a-refusal-makes-none
  (let* ((seen '())
         (client (serve-board (bb:make-blackboard)
                              :decide (lambda (operation key)
                                        (push (list operation key) seen)
                                        nil)))
         (name "no-such-keyword/in-this-image"))
    (raw-call client "op" "write" "key" "plan" "value" ":never-a-keyword-5e1")
    (raw-call client "op" "read" "key" name)
    (ok (equal '(:write :plan) (second seen)))
    (ok (eq :read (first (first seen))))
    (ok (string= (string-upcase name) (symbol-name (second (first seen)))))
    (ng (find-symbol (string-upcase name) :keyword))
    (ng (find-symbol (string-upcase "never-a-keyword-5e1") :keyword))))

(deftest section-decide-may-ask-a-person
  ;; An MCP question in DECIDE goes to the client; it is not a refusal.
  (let ((board (bb:make-blackboard))
        (arguments (mcp:json-object "op" "write" "key" "a" "value" "1")))
    (flet ((ask (operation key)
             (declare (ignore operation key))
             (mcp:request-elicitation (mcp:make-mcp-elicit-request "Write it?"))
             :permit))
      (ok (condition-of mcp:mcp-input-required
            (wire-mcp:call-section-tool board arguments :decide #'ask)))
      (ok (null (bb:list-sections board))))))

(deftest section-write-of-a-new-key-makes-the-keyword
  (let* ((local (bb:make-blackboard))
         (client (serve-board local :decide #'permit-all)))
    (ng (result-error-p (raw-call client "op" "write" "key" "fresh-key-77c"
                                         "value" ":fresh-value-77c")))
    (let ((key (first (bb:list-sections local))))
      (ok (eq key (find-symbol "FRESH-KEY-77C" :keyword)))
      (ok (eq (bb:read-section local key)
              (find-symbol "FRESH-VALUE-77C" :keyword))))))

;;; Arguments from a client that is not ours.

(deftest-parametrize section-tool-bad-arguments
    ((arguments)
     ('("op" "read")) ('("op" "read" "key" "")) ('("op" "read" "key" "Secret"))
     ('("op" "read" "key" ":a")) ('("op" "read" "key" "a b"))
     ((list "op" "read" "key" (make-string 300 :initial-element #\a)))
     ('("op" "write" "key" "a"))
     ('("op" "write" "key" "a" "value" ""))
     ('("op" "write" "key" "a" "value" "(1"))
     ('("op" "write" "key" "a" "value" "1 2"))
     ('("op" "write" "key" "a" "value" "car"))
     ('("op" "write" "key" "a" "value" "cl:car"))
     ('("op" "write" "key" "a" "value" "#.(error \"evaluated\")"))
     ((list "op" "write" "key" "a" "value"
            (make-string 5000 :initial-element #\()))
     ((list "op" "update" "changes"
            (vector (mcp:json-object "op" "write" "key" "ok" "value" "1")
                    (mcp:json-object "op" "write" "key" "a" "value" "#.1"))))
     ((list "op" "update" "changes"
            (vector (mcp:json-object "op" "write" "key" "ok" "value" "1")
                    (mcp:json-object "op" "read" "key" "a"))))
     ('("op" "update" "changes" "all")) ('("op" "drop")) ('()))
  (let* ((board (bb:make-blackboard))
         (arguments (apply #'mcp:json-object arguments)))
    (ok (signals (wire-mcp:call-section-tool board arguments
                                             :decide #'permit-all)
                 'wire:wire-error))
    (ok (null (bb:list-sections board)))))

(deftest section-tool-through-a-tool-of-your-own
  ;; One tool for several boards: an argument more on each call.
  (let* ((boards (list (cons "home" (bb:make-blackboard))
                       (cons "work" (bb:make-blackboard))))
         (server (make-instance 'mcp:mcp-server :name "spaces" :version "0"))
         (transport (rpc-backend-inprocess:make-inprocess-rpc-transport))
         (client (make-instance 'mcp:mcp-client :transport transport)))
    (mcp:register-tool
     server
     (mcp:make-mcp-tool
      "space"
      :handler (lambda (arguments)
                 (wire-mcp:call-section-tool
                  (cdr (assoc (gethash "space" arguments) boards :test #'equal))
                  arguments :decide #'permit-all))))
    (mcp:serve-mcp server :transport transport)
    (mcp:mcp-initialize client)
    (bb:write-section (wire-mcp:make-remote-blackboard
                       client :tool-name "space" :arguments '("space" "work")
                              :timeout 10)
                      :a 1)
    (ok (null (bb:list-sections (cdr (first boards)))))
    (ok (equal '(:a) (bb:list-sections (cdr (second boards)))))))

(deftest section-tool-with-an-update-of-your-own
  (let* ((board (bb:make-blackboard))
         (seen '())
         (refuse nil))
    (flet ((call (&rest arguments)
             (wire-mcp:call-section-tool
              board (apply #'mcp:json-object arguments)
              :decide (lambda (operation key)
                        (unless (eq key :secret) (permit-all operation key)))
              :update (lambda (host changes)
                        (push changes seen)
                        (when refuse
                          (error 'bb:section-write-refused
                                 :changes (list (bb:make-section-change :write :b :value 1))))
                        (bb:update-sections host changes)))))
      (testing "it gets the permitted changes and does the update"
        (ok (not (result-error-p (call "op" "write" "key" "a" "value" "(1 2)"))))
        (ok (equal '((:write :a (1 2))) (first seen)))
        (ok (equal '(1 2) (bb:read-section board :a)))
        (call "op" "remove" "key" "a")
        (ok (equal '((:remove :a)) (first seen)))
        (ok (not (bb:section-bound-p board :a))))
      (testing "a refused request does not reach it"
        (setf seen '())
        (ok (result-error-p (call "op" "write" "key" "secret" "value" "1")))
        (ok (null seen)))
      (testing "its refusal is a refusal"
        (setf refuse t)
        (let ((result (call "op" "write" "key" "b" "value" "1")))
          (ok (result-error-p result))
          (ok (search "refused" (result-text result))))))))

(deftest section-spelling-is-public
  (ok (equal "collab/tasks" (wire-mcp:section-key-name :collab/tasks)))
  (ok (null (wire-mcp:section-key-name :|Mixed|)))
  (ok (equal "(:DONE \"x\")" (wire-mcp:section-value-text '(:done "x"))))
  (ok (equal '(:done "x") (wire-mcp:parse-section-value "(:done \"x\")")))
  (ok (signals (wire-mcp:parse-section-value "#.(+ 1 2)") 'wire:wire-value-error))
  (ok (signals (wire-mcp:section-value-text (make-hash-table)) 'wire:wire-value-error)))

(deftest section-tool-on-a-workspace
  (let* ((board (bb:make-blackboard))
         (workspace (bb:fork-workspace board "draft")))
    (bb:write-section board :a 1)
    (let ((remote (remote-of workspace)))
      (ok (eql 1 (bb:read-section remote :a)))
      (bb:write-section remote :a 2)
      (ok (eql 1 (bb:read-section board :a)))
      (bb:merge-workspace workspace)
      (ok (eql 2 (bb:read-section board :a))))))

(deftest section-remote-write-fires-the-watchers
  (let ((board (bb:make-blackboard)))
    (install-coding-ks board)
    (bb:write-section (remote-of board) :task "fix")
    (drain board)
    (ok (bb:section-bound-p board :result))))

;;; Restarts.

(deftest section-remote-restarts
  (let* ((permit nil)
         (local (bb:make-blackboard))
         (remote (remote-of local :decide (lambda (operation key)
                                            (declare (ignore operation key))
                                            (and permit :permit)))))
    (bb:write-section local :a 1)
    (let ((value (handler-bind ((wire:wire-refused
                                  (lambda (c) (use-value :instead c))))
                   (bb:read-section remote :a))))
      (ok (eq :instead value)))
    (let ((value (handler-bind ((bb:section-write-refused
                                  (lambda (c)
                                    (setf permit t)
                                    (wire:invoke-retry c))))
                   (bb:write-section remote :a 2))))
      (ok (eql 2 value)))
    (ok (eql 2 (bb:read-section local :a)))))
