(in-package #:process-backend-uiop)

;;; The child behind a handle (HANDLE-INFO). UIOP's process-info, except on
;;; ABCL (abcl.lisp): UIOP's pipes there are character streams whatever
;;; :ELEMENT-TYPE says (#73), and its process object is private (#57).

#-abcl
(progn
  (defun %child-start (command &rest keys)
    "Start COMMAND. KEYS: as UIOP:LAUNCH-PROGRAM. -> the child."
    (apply #'uiop:launch-program command keys))

  (defun %child-wait (child)
    "Wait until CHILD has exited. -> its exit code."
    (uiop:wait-process child))

  (defun %child-alive-p (child)
    (uiop:process-alive-p child))

  (defun %child-kill (child urgent)
    (uiop:terminate-process child :urgent urgent))

  (defun %child-pid (child)
    (uiop:process-info-pid child))

  (defun %child-stdin (child)
    (uiop:process-info-input child))

  (defun %child-stdout (child)
    (uiop:process-info-output child))

  (defun %child-stderr (child)
    (uiop:process-info-error-output child))

  (defun %child-close-streams (child)
    (uiop:close-streams child)))
