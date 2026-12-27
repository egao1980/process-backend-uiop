(in-package #:process-backend-uiop)

;;; Process groups on Unix, over the Lisp's %GETPGID (pid -> group id, or -1)
;;; and %KILLPG (group, signal -> 0 or -1, errno).

(defconstant +esrch+ 3
  "ESRCH: the same number on Linux, macOS and the BSDs.")

(defun %group-signal-supported-p () t)

(defun %process-group-id (pid)
  "getpgid(2) of PID, or -1 when PID is gone."
  (%getpgid pid))

(defun %group-has-members-p (pgid)
  "True while process group PGID has a member (killpg(2) with signal 0)."
  (eql (%killpg pgid 0) 0))

(defun %send-group-signal (pid signum)
  "killpg(2) PID's process group with SIGNUM. → NIL when sent, :GONE when the
group no longer exists (ESRCH), else errno."
  (multiple-value-bind (result errno) (%killpg pid signum)
    (cond ((eql result 0) nil)
          ((eql errno +esrch+) :gone)
          (t errno))))
