(defpackage #:blackboard-wire/a2a
  (:use #:cl #:blackboard-wire)
  (:local-nicknames (#:bb #:blackboard-protocol)
                    (#:a2a #:a2a-protocol)
                    (#:bt2 #:bordeaux-threads))
  (:export #:ksar-status-to-a2a
           #:section-artifact
           #:board-run-as-a2a-task)
  (:documentation
   "A blackboard run is an A2A task. KSAR status maps to TaskStatus;
    section values become artifacts."))

(in-package #:blackboard-wire/a2a)
