(in-package #:process-backend-uiop)

;;; Per-Lisp choices that need no FFI, and the fallbacks for what
;;; sbcl-unix.lisp and sbcl-windows.lisp define. Each top-level form here is
;;; one choice; backend.lisp has no reader conditionals.

;;; Not SBCL on Unix

#-(and sbcl (not (or win32 windows)))
(progn
  (defun %group-signal-supported-p () nil)

  (defun %process-group-id (pid)
    (declare (ignore pid))
    nil)

  (defun %group-has-members-p (pgid)
    (declare (ignore pgid))
    t)

  (defun %kill-status (result)
    "RESULT of kill(2) → NIL on success, else T (no errno reader)."
    (if (eql result 0) nil t))

  (defun %send-group-signal (pid signum)
    (declare (ignore pid signum))
    (error 'process-protocol:process-not-supported
           :message "process-group signal delivery is unsupported on this platform"))

  (defun %feed-stops-itself-p () nil)

  (defun %feed-stream (stream octets feed)
    (declare (ignore feed))
    (write-sequence octets stream))

  (defun %restrict-file (path)
    "Unix: make PATH readable and writable by its owner only (0600), before
anything is written to it (process-protocol#29). Elsewhere: nothing (the temp
directory is the user's own)."
    (when (uiop:os-unix-p)
      (uiop:run-program (list "chmod" "600" (uiop:native-namestring path))
                        :ignore-error-status t))
    path)

  (defun %chdir-efault-p (condition)
    (declare (ignore condition))
    nil))

;;; Not SBCL on Windows

#-(and sbcl (or win32 windows))
(progn
  (defun %attach-job (handle)
    handle)

  (defun %end-handle-job (handle)
    (declare (ignore handle))
    nil)

  (defun %call-with-private-std-handles (specs thunk)
    (declare (ignore specs))
    (funcall thunk)))

#-sbcl
(defun %group-supported-p ()
  "Windows: taskkill /T. Other Unix Lisps: their run-program does not promise a
new group."
  (process-protocol:windows-p))

;;; Child signals: kill(2) on Unix SBCL (sbcl-unix.lisp), ECL and CCL

#+(and ecl (not (or win32 windows)))
(defun %send-pid-signal (pid signum)
  "Send SIGNUM to PID with ECL's killpid. → NIL when sent, else T (ECL gives no
errno)."
  (%kill-status (si:killpid pid signum)))

#+(and ccl (not (or win32 windows)))
(defun %send-pid-signal (pid signum)
  "kill(2) PID with SIGNUM. → NIL when sent, else T (CCL exports no errno reader)."
  (%kill-status (ccl:external-call "kill" :int pid :int signum :int)))

#-(and (or sbcl ecl ccl) (not (or win32 windows)))
(defun %send-pid-signal (pid signum)
  (declare (ignore pid signum))
  (error 'process-protocol:process-not-supported
         :message "child signal delivery is unsupported on this platform"))

#+(and (or ecl ccl) (not (or win32 windows)))
(defun %signal-delivery-supported-p () t)

#-(and (or sbcl ecl ccl) (not (or win32 windows)))
(defun %signal-delivery-supported-p () nil)

;;; Exec failure: these Lisps report it as an ordinary child exit on Unix.

(defun %exec-failure-is-exit-p ()
  #+(or ccl ecl) t
  #-(or ccl ecl) nil)

;;; Windows: Lisps whose CreateProcess takes UIOP's command line verbatim, so
;;; cmd.exe and batch command lines can be built here (#17, #40).

(defun %verbatim-command-line-p ()
  #+(or sbcl ecl clasp) t
  #-(or sbcl ecl clasp) nil)

(defun %info-pid (info)
  "INFO's process id. ABCL: Process.pid() (Java 9+); UIOP's PROCESS-INFO-PID
goes through ABCL's SYS:PROCESS-PID, which reads a private field by
reflection and fails on Java 17+ (InaccessibleObjectException) unless the
JVM runs with --add-opens java.base/java.lang=ALL-UNNAMED.
Workaround (#57): UIOP's private PROCESS slot and ABCL's unexported
SYS::PROCESS-JPROCESS, kept to this one function until ABCL's
%PROCESS-PID uses Process.pid() (armedbear/abcl#684); then call
UIOP:PROCESS-INFO-PID only."
  #+abcl
  (let ((process (slot-value info 'uiop/launch-program::process)))
    (or (ignore-errors (java:jcall "pid" (sys::process-jprocess process)))
        (uiop:process-info-pid info)))
  #-abcl
  (uiop:process-info-pid info))
