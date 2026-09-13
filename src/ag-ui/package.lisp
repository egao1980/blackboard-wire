(defpackage #:blackboard-wire/ag-ui
  (:use #:cl #:blackboard-wire)
  (:local-nicknames (#:bb #:blackboard-protocol)
                    (#:ag-ui #:ag-ui-protocol)
                    (#:bt2 #:bordeaux-threads))
  (:export #:make-section-patch
           #:run-board-as-ag-ui-events)
  (:documentation
   "KSAR start/finish → STEP_*/RUN_* events; watched section writes →
    STATE_DELTA. Events come from ag-ui-protocol constructors (camel keys)."))

(in-package #:blackboard-wire/ag-ui)
