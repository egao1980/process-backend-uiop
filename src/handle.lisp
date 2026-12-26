(in-package #:process-backend-uiop)

(defclass uiop-process-handle (process-protocol:process-handle)
  ((info :initarg :info :reader handle-info)
   (command :initarg :command :initform nil :reader handle-command)
   (pid :initarg :pid :initform nil :reader handle-pid)
   (process-group :initarg :process-group :initform nil :reader handle-process-group-p
                  :documentation "T when launched with :PROCESS-GROUP T (Unix: PID is the group id).")
   (job :initarg :job :initform nil :reader handle-job
        :documentation "Windows (SBCL): the job object holding the child's tree, or NIL.")
   (reap-lock :initform (stack-concurrency:make-lock :name "process reap")
              :reader handle-reap-lock
              :documentation "Held while reaping (%REAP, #24).")
   (group-alive :initform t :accessor handle-group-alive%
                :documentation "Unix, :PROCESS-GROUP T: NIL once the group had no member
left when the child was reaped. Its id may then belong to another group (#40).")
   (text-streams :initform nil :accessor handle-text-streams%
                 :documentation "Character pipes (#65): (STDIN STDOUT STDERR), each an
encoding-protocol text stream over the octet pipe or NIL; NIL for octet pipes.")
   (launch-time :initform (get-internal-real-time) :reader handle-launch-time)
   (exit-code :initform nil :accessor handle-exit-code%)))

(defstruct (feed (:constructor %new-feed ()))
  "A thread writing a child's stdin, and the flag that tells it to stop."
  (thread nil)
  (stop nil))
