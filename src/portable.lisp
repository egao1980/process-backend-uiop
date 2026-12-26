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
  (defun %await-exit (info pid)
    (declare (ignore info pid)))

  (defun %call-with-private-std-handles (specs thunk)
    (declare (ignore specs))
    (funcall thunk)))

#-sbcl
(defun %group-supported-p ()
  "Windows: taskkill /T. Other Unix Lisps: their run-program does not promise a
new group."
  (process-protocol:windows-p))

;;; Exec failure: these Lisps report it as an ordinary child exit on Unix.

(defun %exec-failure-is-exit-p ()
  #+(or ccl ecl) t
  #-(or ccl ecl) nil)

(defun %await-exec (handle)
  "CCL: hold a signal until HANDLE's child is 50 ms old. The forked child keeps
the Lisp's own signal handlers until exec(2), and they swallow the signal (#72).
CCL does not tell when the exec is done, so this is a delay."
  (declare (ignorable handle))
  #+ccl (let ((age (/ (- (get-internal-real-time) (handle-launch-time handle))
                      internal-time-units-per-second)))
          (when (< age 1/20) (sleep (- 1/20 age))))
  nil)

;;; Windows: command lines for cmd.exe and batch files, which must reach it as
;;; written (#17, #40).

(defun %cmd-launch-form (program switches line)
  "What UIOP launches to run LINE, verbatim, with cmd.exe PROGRAM and SWITCHES (the
last: /C or /K), or NIL when this Lisp cannot."
  (declare (ignorable program switches line))
  ;; UIOP's dotted command goes to CreateProcess as it is.
  #+(or sbcl ecl clasp) (cons program (format nil "~{~a ~}\"~a\"" switches line))
  ;; A string runs as cmd.exe /d /s /c "LINE" (#49). /e:ON and /v:OFF are what cmd
  ;; does unless the registry says otherwise.
  #+miser (when (subsetp switches '("/d" "/s" "/c" "/e:ON" "/v:OFF") :test #'string-equal)
            line)
  #-(or sbcl ecl clasp miser) nil)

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
