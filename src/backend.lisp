(in-package #:process-backend-uiop)

(defclass uiop-process-backend (process-protocol:process-backend) ())

(defun make-uiop-process-backend ()
  (make-instance 'uiop-process-backend))

(defun use-uiop-process-backend ()
  (setf process-protocol:*process-backend* (make-uiop-process-backend)))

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
   (exit-code :initform nil :accessor handle-exit-code%)))

(deftype octets () '(vector (unsigned-byte 8)))

(defun %empty-octets ()
  (make-array 0 :element-type '(unsigned-byte 8)))

(defun %encoding (external-format)
  "Encoding name for EXTERNAL-FORMAT (a keyword, or a list headed by one)."
  (if (consp external-format) (first external-format) external-format))

(defun %wrap (command message cause)
  (error 'process-protocol:process-error
         :command command :cause cause
         :message (format nil "~a: ~a" message cause)))

;;; Command + environment
;;;
;;; Windows: UIOP gives a list command C-runtime quoting (" → \"), which is
;;; right for ordinary programs, but cmd.exe does not parse its command line
;;; that way: after /C (or /K) it takes the rest of the line as written. So a
;;; cmd.exe argv with /C or /K becomes the line
;;;   <program> <switches, C-runtime quoted> "<arguments after /C, space-joined>"
;;; passed to CreateProcess unescaped. That is the form /S expects (it strips
;;; the outer pair; without /S cmd strips the same pair whenever the line holds
;;; more than two quotes or is not one executable name). Node/libuv and Rust std
;;; special-case cmd.exe the same way (egao1980/process-backend-uiop#17).
;;; UIOP takes the unescaped line as a dotted command (PROGRAM . "ARGUMENTS"),
;;; the form it uses itself for string commands.

(defun %cmd-program-p (program)
  "PROGRAM (a string) names cmd.exe: cmd or cmd.exe, bare or as a path's last
component, any case."
  (let ((name (subseq program (1+ (or (position-if (lambda (c) (find c "/\\")) program
                                                   :from-end t)
                                      -1)))))
    (or (string-equal name "cmd") (string-equal name "cmd.exe"))))

(defun %windows-quote (arg)
  "ARG quoted for the C runtime's command-line parser (unchanged when it needs none)."
  (if (and (plusp (length arg))
           (not (find-if (lambda (c) (find c '(#\Space #\Tab #\Newline #\"))) arg)))
      arg
      (with-output-to-string (s)
        (write-char #\" s)
        (let ((slashes 0))
          (loop for c across arg
                do (cond ((char= c #\\) (incf slashes))
                         ((char= c #\")
                          (loop repeat (1+ (* 2 slashes)) do (write-char #\\ s))
                          (setf slashes 0))
                         (t (setf slashes 0)))
                   (write-char c s))
          (loop repeat slashes do (write-char #\\ s)))
        (write-char #\" s))))

(defun %windows-cmd-command (command)
  "COMMAND (a list argv) in the form UIOP should launch on Windows: for cmd.exe
with a /C or /K switch, (PROGRAM . LINE) where LINE is the switches up to it
\(C-runtime quoted) and the remaining arguments, space-joined, in one pair of
quotes, verbatim; any other COMMAND unchanged. (A PROGRAM containing a space or
a quote is left unchanged too: CreateProcess would get it unquoted.)"
  (let* ((program (first command))
         (args (rest command))
         (switch (position-if (lambda (a)
                                (and (stringp a)
                                     (or (string-equal a "/c") (string-equal a "/k"))))
                              args)))
    (if (and (stringp program)
             (every #'stringp args)
             switch
             (%cmd-program-p program)
             (not (find-if (lambda (c) (find c '(#\Space #\Tab #\"))) program)))
        (cons program
              (format nil "~{~a ~}\"~{~a~^ ~}\""
                      (mapcar #'%windows-quote (subseq args 0 (1+ switch)))
                      (subseq args (1+ switch))))
        command)))

;;; Batch files (#40): CreateProcess runs a .bat / .cmd through cmd.exe, which
;;; parses the line by its own rules, so C-runtime quoting lets " & calc run a
;;; second command ("BatBadBut", Rust CVE-2024-24576). As Rust std does: run
;;;   cmd.exe /e:ON /v:OFF /d /c ""<script>" "<arg>" …"
;;; with every argument quoted, " doubled, % as %%cd:~,% (expands to nothing
;;; before the %), and refuse what cannot be passed (NUL, CR, LF).

(defun %batch-program-p (program)
  "PROGRAM (a string) names a batch file: ends in .bat or .cmd, any case,
ignoring trailing dots and spaces (Windows drops them)."
  (let* ((name (string-right-trim ". " program))
         (n (length name)))
    (and (>= n 4)
         (let ((ext (subseq name (- n 4))))
           (or (string-equal ext ".bat") (string-equal ext ".cmd"))))))

(defun %batch-refuse (command index reason)
  (error 'process-protocol:process-error
         :command command
         :message (format nil "cannot pass ~:[argument ~d~;the batch file name~*~] to a batch file safely: ~a"
                          (zerop index) index reason)))

(defun %batch-quote (arg)
  "ARG quoted for a cmd.exe batch line (see above)."
  (with-output-to-string (s)
    (write-char #\" s)
    (let ((slashes 0))
      (loop for c across arg
            do (case c
                 (#\\ (incf slashes) (write-char c s))
                 (#\" (loop repeat slashes do (write-char #\\ s))
                  (write-string "\"\"" s)
                  (setf slashes 0))
                 (#\% (write-string "%%cd:~,%" s)
                  (setf slashes 0))
                 (t (write-char c s)
                    (setf slashes 0))))
      (loop repeat slashes do (write-char #\\ s)))
    (write-char #\" s)))

(defun %cmd-exe ()
  (concatenate 'string
               (or (process-protocol:environment-variable "SystemRoot") "C:\\Windows")
               "\\System32\\cmd.exe"))

(defun %windows-batch-command (command)
  "COMMAND (a list argv whose program is a batch file) as (CMD.EXE . LINE) for
UIOP, or PROCESS-ERROR when an argument cannot be passed safely."
  (loop for arg in command
        for i from 0
        do (unless (stringp arg)
             (%batch-refuse command i "not a string"))
           (when (find-if (lambda (c) (member c '(#\Nul #\Return #\Newline))) arg)
             (%batch-refuse command i "it holds NUL, CR or LF")))
  (when (find #\" (first command))
    (%batch-refuse command 0 "it holds a double quote"))
  (cons (%cmd-exe)
        (format nil "/e:ON /v:OFF /d /c \"~{~a~^ ~}\""
                (mapcar #'%batch-quote command))))

(defun %plain-batch-argument-p (arg)
  "True when ARG holds nothing cmd.exe treats specially (for Lisps that cannot
pass a verbatim command line)."
  (every (lambda (c) (or (alphanumericp c) (find c "-_./:\\=,+@"))) arg))

(defun %normalize-command (command shell)
  (cond
    (shell
     (etypecase command
       (string command)
       ;; #39: joining would let shell syntax inside an element run.
       (list (error 'process-protocol:process-error
                    :command command
                    :message ":shell t needs a string command; pass a list without :shell"))))
    (t
     (etypecase command
       (list
        (cond
          ((not (process-protocol:windows-p)) command)
          ((and (stringp (first command)) (%batch-program-p (first command)))
           #+(or sbcl ecl clasp) (%windows-batch-command command)
           #-(or sbcl ecl clasp)
           (if (every (lambda (a) (and (stringp a) (%plain-batch-argument-p a))) (rest command))
               command
               (error 'process-protocol:process-error
                      :command command
                      :message (format nil "batch file arguments with cmd.exe syntax are not supported on ~a"
                                       (lisp-implementation-type)))))
          (#+(or sbcl ecl clasp) t #-(or sbcl ecl clasp) nil
           (%windows-cmd-command command))
          (t command)))
       (string
        (error 'process-protocol:process-error
               :command command
               :message "string command requires :shell t"))))))

(defun %inherited-environment ()
  "The parent environment as \"NAME=VALUE\" strings, or :UNSUPPORTED.
Miser: MISER-SYS:ENVIRONMENT; the child gets :ENVIRONMENT through UIOP's
LAUNCH-PROGRAM, which a Miser UIOP port older than 2026-12-24 drops (#47)."
  #+miser (miser-sys:environment)
  #-miser
  (let ((environ #+sbcl (find-symbol "POSIX-ENVIRON" "SB-EXT") #-sbcl nil))
    (if (and environ (fboundp environ))
        (funcall environ)
        :unsupported)))

(defun %entry-name (entry)
  (if (consp entry)
      (car entry)
      (subseq entry 0 (or (position #\= entry :start (min 1 (length entry)))
                          (length entry)))))

(defun %env-wrapper (env env-mode)
  "env(1) argv prefix giving the child ENV / ENV-MODE (Unix, no environ access)."
  (let* ((entries (process-protocol:merge-environment env :mode :replace
                                                          :case-insensitive nil))
         (unsets (remove-if (lambda (name) (assoc name entries :test #'string=))
                            (remove-duplicates (mapcar #'%entry-name env) :test #'string=))))
    (append (list "/usr/bin/env")
            (if (eq env-mode :replace)
                (list "-i")
                (loop for name in unsets append (list "-u" name)))
            (process-protocol:environment-strings entries))))

(defun %child-path (env env-mode)
  "The child's PATH given ENV and ENV-MODE, or NIL when it has none."
  (let ((parent (process-protocol:environment-variable "PATH")))
    (if (and (null env) (eq env-mode :merge))
        parent
        (cdr (assoc "PATH"
                    (process-protocol:merge-environment
                     env :base (when parent (list (concatenate 'string "PATH=" parent)))
                     :mode env-mode :case-insensitive nil)
                    :test #'string=)))))

#+(or ccl ecl)
(defun %check-program-present (command directory env env-mode)
  "On Unix these Lisps report exec failure as an ordinary child exit.
Check for a missing file before launching, without guessing from the status
or stderr. Leave actual executable selection and permissions to exec.
A bare name is looked up in the child's PATH (ENV / ENV-MODE, #58), as env(1)
and exec do."
  (let ((program (first command)))
    (when (and (uiop:os-unix-p) (stringp program))
      (flet ((resolve-dir (dir base)
               (if (or (null dir) (equal dir ""))
                   base
                   (uiop:merge-pathnames*
                    (uiop:ensure-directory-pathname
                     (if (pathnamep dir) dir (uiop:parse-native-namestring dir)))
                    base))))
        (let ((cwd (resolve-dir directory (uiop:getcwd)))
              (file (uiop:parse-native-namestring program)))
          (unless (if (find #\/ program)
                      (uiop:file-exists-p (uiop:merge-pathnames* file cwd))
                      (loop for entry in (uiop:split-string (or (%child-path env env-mode) "/usr/bin:/bin")
                                                            :separator ":")
                            for dir = (resolve-dir entry cwd)
                            thereis (uiop:file-exists-p (uiop:merge-pathnames* file dir))))
            (error 'process-protocol:process-error :command command
                                                   :message (format nil "program not found: ~a" program))))))))

(defun %command-and-env (command shell env env-mode directory)
  "→ (values uiop-command extra-launch-keys)."
  (declare (ignorable directory))
  (check-type env-mode (member :merge :replace))
  (let ((cmd (%normalize-command command shell)))
    #+(or ccl ecl)
    (when (consp cmd) (%check-program-present cmd directory env env-mode))
    (if (and (null env) (eq env-mode :merge))
        (values cmd '())
        (let ((base (%inherited-environment)))
          (cond
            ((listp base)
             (values cmd
                     (list :environment
                           (process-protocol:environment-strings
                            (process-protocol:merge-environment env :base base :mode env-mode)))))
            ((process-protocol:windows-p)
             (error 'process-protocol:process-error
                    :command command
                    :message (format nil ":env is not supported by this backend on ~a / Windows"
                                     (lisp-implementation-type))))
            (t
             (values (append (%env-wrapper env env-mode)
                             (if (stringp cmd) (list "/bin/sh" "-c" cmd) cmd))
                     '())))))))

;;; Process groups (process-protocol 0.4.0)
;;;
;;; Unix (SBCL): SBCL's spawn() already makes the child a process-group leader
;;; (setpgid) whenever stdin is not inherited from the parent; :PROCESS-GROUP T
;;; refuses inherited stdin and checks getpgid(pid) = pid after the launch.
;;; The tree kill is killpg(pid, SIGTERM | SIGKILL). Other Unix Lisps: no
;;; :PROCESS-GROUP (their run-program does not promise a new group).
;;; Windows (SBCL): right after CreateProcess the child is put in a new job
;;; object (CreateJobObjectW + AssignProcessToJobObject, kernel32 through
;;; sb-alien: no native library). Its descendants inherit the job, so the
;;; tree kill is TerminateJobObject — also after the child itself exited.
;;; taskkill /T is not enough: an MSYS / Cygwin fork+exec (Git for Windows sh)
;;; leaves the exec'd program with a Windows parent pid that no longer exists,
;;; so walking parent pids misses it (egao1980/process-backend-uiop#13).
;;; Other Windows Lisps, or a failed assignment: taskkill /T /F /PID.

(defun %group-supported-p ()
  (or (process-protocol:windows-p)
      #+sbcl t
      #-sbcl nil))

#+(and sbcl (not (or win32 windows)))
(progn
  (defun %getpgid (pid)
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "getpgid" (function sb-alien:int sb-alien:int))
     pid))

  (defun %killpg (pgid signal)
    "killpg(2). A group that no longer exists (ESRCH) is not an error."
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "killpg" (function sb-alien:int sb-alien:int sb-alien:int))
     pgid signal)))

#+(and sbcl (or win32 windows))
(progn
  (defun %close-handle (handle)
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "CloseHandle" (function sb-alien:int sb-alien:system-area-pointer))
     handle))

  (defun %null-sap-p (sap)
    (zerop (sb-sys:sap-int sap)))

  (defun %job-for-pid (pid)
    "A new job object holding process PID, or NIL when either call fails."
    (let ((job (sb-alien:alien-funcall
                (sb-alien:extern-alien "CreateJobObjectW"
                                       (function sb-alien:system-area-pointer
                                                 sb-alien:system-area-pointer
                                                 sb-alien:system-area-pointer))
                (sb-sys:int-sap 0) (sb-sys:int-sap 0))))
      (unless (%null-sap-p job)
        ;; PROCESS_SET_QUOTA | PROCESS_TERMINATE: what AssignProcessToJobObject needs.
        (let* ((process (sb-alien:alien-funcall
                         (sb-alien:extern-alien "OpenProcess"
                                                (function sb-alien:system-area-pointer
                                                          (sb-alien:unsigned 32)
                                                          sb-alien:int
                                                          (sb-alien:unsigned 32)))
                         #x0101 0 pid))
               (assigned (and (not (%null-sap-p process))
                              (prog1 (/= 0 (sb-alien:alien-funcall
                                            (sb-alien:extern-alien
                                             "AssignProcessToJobObject"
                                             (function sb-alien:int
                                                       sb-alien:system-area-pointer
                                                       sb-alien:system-area-pointer))
                                            job process))
                                (%close-handle process)))))
          (if assigned
              job
              (progn (%close-handle job) nil))))))

  (defun %terminate-job (job)
    "TerminateJobObject(JOB, 1): every process in the job exits with code 1."
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "TerminateJobObject"
                            (function sb-alien:int sb-alien:system-area-pointer
                                      (sb-alien:unsigned 32)))
     job 1))
  (defun %job-active-processes (job)
    "ActiveProcesses of JOB (QueryInformationJobObject,
JobObjectBasicAccountingInformation = 1), or NIL when the query fails."
    ;; JOBOBJECT_BASIC_ACCOUNTING_INFORMATION: 4 LARGE_INTEGERs, then DWORDs
    ;; TotalPageFaultCount, TotalProcesses, ActiveProcesses (DWORD 10), ...
    (let ((info (make-array 12 :element-type '(unsigned-byte 32) :initial-element 0)))
      (sb-sys:with-pinned-objects (info)
        (when (/= 0 (sb-alien:alien-funcall
                     (sb-alien:extern-alien "QueryInformationJobObject"
                                            (function sb-alien:int
                                                      sb-alien:system-area-pointer
                                                      sb-alien:int
                                                      sb-alien:system-area-pointer
                                                      (sb-alien:unsigned 32)
                                                      sb-alien:system-area-pointer))
                     job 1 (sb-sys:vector-sap info) 48 (sb-sys:int-sap 0)))
          (aref info 10)))))
  (defun %job-process-ids (job)
    "Ids of the processes in JOB, at most 256 (QueryInformationJobObject,
JobObjectBasicProcessIdList = 3)."
    ;; JOBOBJECT_BASIC_PROCESS_ID_LIST: DWORD NumberOfAssignedProcesses, DWORD
    ;; NumberOfProcessIdsInList, then ULONG_PTR ProcessIdList[] from byte 8.
    ;; A full buffer fails with ERROR_MORE_DATA but still holds what fits.
    (let* ((stride (/ sb-vm:n-word-bytes 4))
           (capacity 256)
           (info (make-array (+ 2 (* stride capacity))
                             :element-type '(unsigned-byte 32) :initial-element 0)))
      (sb-sys:with-pinned-objects (info)
        (sb-alien:alien-funcall
         (sb-alien:extern-alien "QueryInformationJobObject"
                                (function sb-alien:int
                                          sb-alien:system-area-pointer
                                          sb-alien:int
                                          sb-alien:system-area-pointer
                                          (sb-alien:unsigned 32)
                                          sb-alien:system-area-pointer))
         job 3 (sb-sys:vector-sap info) (* 4 (length info)) (sb-sys:int-sap 0)))
      (loop for i below (min (aref info 1) capacity)
            collect (aref info (+ 2 (* stride i))))))
  (defun %open-for-wait (pid)
    "A SYNCHRONIZE handle on process PID, or NIL."
    (let ((process (sb-alien:alien-funcall
                    (sb-alien:extern-alien "OpenProcess"
                                           (function sb-alien:system-area-pointer
                                                     (sb-alien:unsigned 32)
                                                     sb-alien:int
                                                     (sb-alien:unsigned 32)))
                    #x00100000 0 pid)))
      (unless (%null-sap-p process) process)))
  (defun %wait-for-object (handle milliseconds)
    "WaitForSingleObject(HANDLE, MILLISECONDS). → T when HANDLE is signalled."
    (zerop (sb-alien:alien-funcall
            (sb-alien:extern-alien "WaitForSingleObject"
                                   (function (sb-alien:unsigned 32)
                                             sb-alien:system-area-pointer
                                             (sb-alien:unsigned 32)))
            handle milliseconds)))
  (defun %end-job (job &optional (timeout 10))
    "Terminate JOB, then wait up to TIMEOUT seconds until every process in it is
gone. TerminateJobObject returns at once; until the processes exit they hold
their working directory and open files (egao1980/lisp-mcp#56, #21). The job's
ActiveProcesses count can drop before a process has closed its handles, so
the processes in the job are opened first and each is waited on: a process
object is signalled only after its handles are closed and its image is
unmapped. → T when the job is empty and those processes are gone."
    (let* ((deadline (+ (get-internal-real-time)
                        (* timeout internal-time-units-per-second)))
           (handles (loop for pid in (%job-process-ids job)
                          for handle = (%open-for-wait pid)
                          when handle collect handle)))
      (flet ((remaining-ms ()
               (max 0 (floor (* 1000 (- deadline (get-internal-real-time)))
                             internal-time-units-per-second))))
        (unwind-protect
             (progn
               (%terminate-job job)
               (let ((exited (every (lambda (handle)
                                      (%wait-for-object handle (remaining-ms)))
                                    handles)))
                 (loop
                   (let ((n (%job-active-processes job)))
                     (cond ((null n) (return nil))
                           ((zerop n) (return exited))
                           ((>= (get-internal-real-time) deadline) (return nil))))
                   (sleep 0.02))))
          (mapc #'%close-handle handles))))))

(defun %attach-job (handle)
  "Windows (SBCL): put HANDLE's child in a new job object; the handle's
finalizer closes the job handle. Elsewhere, or when that fails: HANDLE as is."
  #+(and sbcl (or win32 windows))
  (let* ((pid (handle-pid handle))
         (job (and pid (%job-for-pid pid))))
    (when job
      (setf (slot-value handle 'job) job)
      (sb-ext:finalize handle (lambda () (%close-handle job)) :dont-save t)))
  handle)

(defun %group-error (command message &optional handle)
  (error 'process-protocol:process-group-error
         :command command :process handle :message message))

(defun %check-group-request (command input)
  "Signal PROCESS-GROUP-ERROR when :PROCESS-GROUP T cannot be honoured."
  (cond
    ((not (%group-supported-p))
     (%group-error command (format nil ":process-group t is not supported by this backend on ~a"
                                   (lisp-implementation-type))))
    ((and (not (process-protocol:windows-p))
          (member input '(t :interactive)))
     (%group-error command ":process-group t needs a non-inherited :input (SBCL keeps a child that shares the terminal's stdin in the parent's group)"))))

(defun %info-pid (info)
  "INFO's process id. ABCL: Process.pid() (Java 9+); UIOP's PROCESS-INFO-PID
goes through ABCL's SYS:PROCESS-PID, which reads a private field by
reflection and fails on Java 17+ (InaccessibleObjectException) unless the
JVM runs with --add-opens java.base/java.lang=ALL-UNNAMED."
  #+abcl
  (let ((process (slot-value info 'uiop/launch-program::process)))
    (or (ignore-errors (java:jcall "pid" (sys::process-jprocess process)))
        (uiop:process-info-pid info)))
  #-abcl
  (uiop:process-info-pid info))

(defun %make-handle (command info process-group)
  "A handle for INFO. With PROCESS-GROUP on Unix, verify the child leads its group."
  (let* ((pid (%info-pid info))
         (handle (make-instance 'uiop-process-handle
                                :command command :info info :pid pid
                                :process-group (and process-group t))))
    #+(and sbcl (not (or win32 windows)))
    (when process-group
      (let ((pgid (if pid (%getpgid pid) -1)))
        ;; -1: already gone (ESRCH); nothing escaped the group then.
        (unless (or (= pgid -1) (eql pgid pid))
          (%kill-child handle t)
          (uiop:wait-process info)
          (%group-error command (format nil "the child (pid ~a) is in process group ~a, not its own"
                                        pid pgid)
                        handle))))
    (when (and process-group (process-protocol:windows-p))
      (%attach-job handle))
    handle))

;;; This image's standard handles (Windows)
;;;
;;; SBCL starts a child with CreateProcess bInheritHandles = TRUE whenever a
;;; stream is redirected, and that hands over EVERY inheritable handle, not
;;; only the child's stdio. This image's own stdin / stdout / stderr are
;;; inheritable when its parent made them so — the pipes of a JSON-RPC client
;;; that launched it, say. A child that outlives this image then keeps the
;;; parent's pipes open: the parent's read of our stdout sees no EOF until
;;; that grandchild exits (a crashed cl-stack-code --rpc child's shell jobs
;;; held close-rpc-client for 5 minutes, then had exited before the crash
;;; sweep looked: egao1980/supervisor-protocol#9). Unix is not affected
;;; (SBCL's spawn closes every other descriptor in the child).
;;; So, on Windows (SBCL), each launch first marks the standard handles that
;;; are pipes or files and that the child does not take as its own stdio
;;; (T / :INTERACTIVE; a stream argument keeps all three) not inheritable,
;;; and restores them after CreateProcess, under one lock. Console handles
;;; are left alone.

(defun %std-spec-inherited-p (spec)
  "True when SPEC (an :input / :output / :error-output argument) hands the
child this image's own standard stream."
  (or (eq spec t) (eq spec :interactive)))

#+(and sbcl (or win32 windows))
(progn
  (defvar *std-handle-guard* (stack-concurrency:make-recursive-lock :name "process-backend-uiop std handles"))

  (defconstant +handle-flag-inherit+ 1)

  (defun %std-handle (which)
    "GetStdHandle for WHICH (0 stdin, 1 stdout, 2 stderr) → its address, or NIL."
    (let* ((id (ecase which (0 #xFFFFFFF6) (1 #xFFFFFFF5) (2 #xFFFFFFF4)))
           (sap (sb-alien:alien-funcall
                 (sb-alien:extern-alien "GetStdHandle"
                                        (function sb-alien:system-area-pointer
                                                  (sb-alien:unsigned 32)))
                 id))
           (n (sb-sys:sap-int sap)))
      (and (/= n 0) (/= n (ldb (byte 64 0) -1)) (/= n (ldb (byte 32 0) -1)) n)))

  (defun %file-type (handle)
    "GetFileType: 1 disk, 2 character (console), 3 pipe, 0 unknown."
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "GetFileType"
                            (function (sb-alien:unsigned 32) sb-alien:system-area-pointer))
     (sb-sys:int-sap handle)))

  (defun %inheritable-p (handle)
    (sb-alien:with-alien ((flags (sb-alien:unsigned 32) 0))
      (and (/= 0 (sb-alien:alien-funcall
                  (sb-alien:extern-alien "GetHandleInformation"
                                         (function sb-alien:int sb-alien:system-area-pointer
                                                   (* (sb-alien:unsigned 32))))
                  (sb-sys:int-sap handle) (sb-alien:addr flags)))
           (logtest flags +handle-flag-inherit+))))

  (defun %set-inheritable (handle inheritable)
    "SetHandleInformation HANDLE_FLAG_INHERIT. → true on success."
    (/= 0 (sb-alien:alien-funcall
           (sb-alien:extern-alien "SetHandleInformation"
                                  (function sb-alien:int sb-alien:system-area-pointer
                                            (sb-alien:unsigned 32) (sb-alien:unsigned 32)))
           (sb-sys:int-sap handle) +handle-flag-inherit+
           (if inheritable +handle-flag-inherit+ 0)))))

(defun %call-with-private-std-handles (specs thunk)
  "Call THUNK (it starts one child). SPECS: the child's :input, :output and
:error-output arguments. Windows (SBCL): this image's standard handles that
the child does not take (see above) are not inheritable while THUNK runs.
Elsewhere: just THUNK."
  (declare (ignorable specs))
  #+(and sbcl (or win32 windows))
  (if (some #'streamp specs)
      (funcall thunk)
      (stack-concurrency:with-lock (*std-handle-guard*)
        (let* ((handles (loop for i below 3 collect (%std-handle i)))
               (kept (loop for h in handles for spec in specs
                           when (and h (%std-spec-inherited-p spec)) collect h))
               (cleared '()))
          (unwind-protect
               (progn
                 (dolist (h handles)
                   (when (and h
                              (not (member h kept))
                              (not (member h cleared))
                              (member (%file-type h) '(1 3))
                              (%inheritable-p h)
                              (%set-inheritable h nil))
                     (push h cleared)))
                 (funcall thunk))
            (dolist (h cleared)
              (%set-inheritable h t))))))
  #-(and sbcl (or win32 windows))
  (funcall thunk))

(defmacro with-private-std-handles ((&rest specs) &body body)
  `(%call-with-private-std-handles (list ,@specs) (lambda () ,@body)))

(defun %kill-child (handle force)
  (uiop:terminate-process (handle-info handle) :urgent force))

(defun %kill-live-child (handle force)
  "Kill HANDLE's direct child unless it was reaped: after the reap its pid may
belong to another process (#40). Checking reaps a child that has exited."
  (unless (process-protocol:process-exit-code handle)
    (%kill-child handle force)))

(defun %group-id-reused-p (pgid)
  "True when a live process has pid PGID and leads its own group. Our leader is
reaped, so that process is new and the group id is no longer ours (#46)."
  #+(and sbcl (not (or win32 windows))) (eql (%getpgid pgid) pgid)
  #-(and sbcl (not (or win32 windows))) (progn pgid nil))

(defun %group-may-signal-p (handle)
  "True when HANDLE's process group id still belongs to its launch: the child
is not reaped yet, or the group had members when it was reaped (#40) and no
new process leads a group with that id (#46). Once false it stays false."
  (cond ((null (process-protocol:process-exit-code handle)) t)
        ((not (handle-group-alive% handle)) nil)
        ((%group-id-reused-p (handle-pid handle))
         (setf (handle-group-alive% handle) nil))
        (t t)))

(defun %kill-tree (handle force)
  "Signal HANDLE's whole tree. HANDLE was launched with :PROCESS-GROUP T."
  (let ((pid (handle-pid handle)))
    (cond
      ((null pid) (%kill-live-child handle force))
      ((and (process-protocol:windows-p) (handle-job handle))
       ;; The job outlives the child while any descendant runs.
       #+(and sbcl (or win32 windows)) (%end-job (handle-job handle)))
      ((process-protocol:windows-p)
       ;; Parent pids are walked now: only while the child runs is its pid ours.
       (when (uiop:process-alive-p (handle-info handle))
         (uiop:run-program (list "taskkill" "/T" "/F" "/PID" (princ-to-string pid))
                           :output nil :error-output nil :ignore-error-status t)))
      (t
       #+(and sbcl (not (or win32 windows)))
       ;; The group outlives its leader while any member runs. Once reaped with
       ;; no member left, the id is no longer ours (#40).
       (when (%group-may-signal-p handle)
         (%killpg pid (if force 9 15)))
       #-(and sbcl (not (or win32 windows)))
       (%kill-live-child handle force)))))

;;; Explicit child signals (process-protocol 0.13.0, #42)
;;;
;;; PROCESS-SEND-SIGNAL is separate from PROCESS-KILL so older backends never
;;; receive an explicit signal through extra keywords to KILL. Unix SBCL, ECL
;;; and CCL send the numeric signal with kill(2); SBCL sends :tree t to the
;;; group with killpg(2), reusing the launch-time group check and the reap-time
;;; group lifetime (#40). UIOP / SBCL cannot start a Windows child in a new
;;; console process group, so Windows signals PROCESS-NOT-SUPPORTED rather
;;; than falling back to termination.

(defconstant +esrch+ 3
  "ESRCH: the same number on Linux, macOS and the BSDs.")

(defun %kill-status (result)
  "RESULT of kill(2) / killpg(2) → NIL on success, :GONE for ESRCH, else errno
(SBCL) or T (no errno reader)."
  (cond ((eql result 0) nil)
        (t
         #+sbcl (let ((errno (sb-alien:get-errno)))
                  (if (eql errno +esrch+) :gone errno))
         #-sbcl t)))

(defun %signal-delivery-supported-p ()
  #+(and (or sbcl ecl ccl) (not (or win32 windows))) t
  #-(and (or sbcl ecl ccl) (not (or win32 windows))) nil)

(defun %group-signal-supported-p ()
  #+(and sbcl (not (or win32 windows))) t
  #-(and sbcl (not (or win32 windows))) nil)

#+(and sbcl (not (or win32 windows)))
(defun %send-pid-signal (pid signum)
  "kill(2) PID with SIGNUM. → NIL when sent, :GONE when PID no longer exists
(ESRCH), else errno."
  (%kill-status
   (sb-alien:alien-funcall
    (sb-alien:extern-alien "kill" (function sb-alien:int sb-alien:int sb-alien:int))
    pid signum)))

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

#+(and sbcl (not (or win32 windows)))
(defun %send-group-signal (pid signum)
  "killpg(2) PID's process group with SIGNUM. → NIL when sent, :GONE when the
group no longer exists (ESRCH), else errno."
  (%kill-status (%killpg pid signum)))

#-(and sbcl (not (or win32 windows)))
(defun %send-group-signal (pid signum)
  (declare (ignore pid signum))
  (error 'process-protocol:process-not-supported
         :message "process-group signal delivery is unsupported on this platform"))

(defun %require-signal-support ()
  (unless (%signal-delivery-supported-p)
    (error 'process-protocol:process-not-supported
           :message "child signal delivery is unsupported on this platform")))

(defun %check-signal-status (handle signum target status)
  "Signal PROCESS-SIGNAL-ERROR for a failed delivery STATUS (%KILL-STATUS) other
than :GONE, with a CONTINUE restart that returns without sending (#46)."
  (when (and status (not (eq status :gone)))
    (restart-case
        (error 'process-protocol:process-signal-error
               :signum signum :command (handle-command handle)
               :message (format nil "~A of signal ~D failed~@[ (errno ~D)~]"
                                target signum (and (integerp status) status)))
      (continue ()
        :report "Return without sending the signal."
        nil)))
  status)

(defun %signal-live-child (handle signum)
  "Send SIGNUM to HANDLE's direct child unless it was reaped: after the reap its
pid may belong to another process (#40). Checking reaps an exited child.
A failed kill(2) other than ESRCH signals PROCESS-SIGNAL-ERROR (#46)."
  (%require-signal-support)
  (unless (process-protocol:process-exit-code handle)
    (let ((pid (handle-pid handle)))
      (unless (typep pid '(integer 1))
        (error 'process-protocol:process-not-supported
               :message "child signal delivery needs a known child pid"))
      (%check-signal-status handle signum "kill(2)" (%send-pid-signal pid signum)))))

(defun %signal-group (handle signum)
  "Send SIGNUM to HANDLE's process group. HANDLE was launched with
:PROCESS-GROUP T; the group lifetime check matches PROCESS-KILL (#40).
A failed killpg(2) other than ESRCH signals PROCESS-SIGNAL-ERROR (#46)."
  (unless (%group-signal-supported-p)
    (error 'process-protocol:process-not-supported
           :message "process-group signal delivery is unsupported on this platform"))
  (let ((pid (handle-pid handle)))
    (if (null pid)
        (%signal-live-child handle signum)
        (when (%group-may-signal-p handle)
          (when (eq :gone (%check-signal-status handle signum "killpg(2)"
                                                (%send-group-signal pid signum)))
            ;; Empty now: once the leader is reaped the id may be reused.
            (when (process-protocol:process-exit-code handle)
              (setf (handle-group-alive% handle) nil)))))))

(defmethod process-protocol:process-send-signal
    ((handle uiop-process-handle) signum &key tree)
  (check-type signum integer)
  (if tree
      (if (handle-process-group-p handle)
          (%signal-group handle signum)
          (restart-case
              (error 'process-protocol:process-group-error
                     :command (handle-command handle) :process handle
                     :message "signal :tree t needs a handle launched with :process-group t")
            (continue ()
              :report "Send the signal to the direct child only."
              (%signal-live-child handle signum))))
      (%signal-live-child handle signum))
  t)

;;; Files

(defun %restrict-file (path)
  "Unix: make PATH readable and writable by its owner only (0600), before anything
is written to it (process-protocol#29). Elsewhere: nothing (the temp directory
is the user's own)."
  (when (uiop:os-unix-p)
    #+sbcl
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "chmod" (function sb-alien:int sb-alien:c-string sb-alien:unsigned-int))
     (uiop:native-namestring path) #o600)
    #-sbcl
    (uiop:run-program (list "chmod" "600" (uiop:native-namestring path))
                      :ignore-error-status t))
  path)

(defun %temp-file (prefix)
  (%restrict-file (uiop:with-temporary-file (:pathname p :prefix prefix :keep t)
                    p)))

(defun %write-octets (octets path)
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8)
                          :if-exists :supersede)
    (write-sequence octets s))
  path)

(defun %read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let* ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))
           (n (read-sequence v s)))
      (if (= n (length v)) v (subseq v 0 n)))))

(defun %stream-octets (stream encoding)
  (if (subtypep (stream-element-type stream) '(unsigned-byte 8))
      (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
            (buf (make-array 65536 :element-type '(unsigned-byte 8))))
        (loop for n = (read-sequence buf stream)
              while (plusp n)
              do (loop for i below n do (vector-push-extend (aref buf i) out)))
        (coerce out '(simple-array (unsigned-byte 8) (*))))
      (encoding-protocol:encode-to-octets (uiop:slurp-stream-string stream) :encoding encoding)))

(defun %input-octets (input encoding)
  "String, octet-vector or stream INPUT as octets; any other INPUT (NIL, a pathname,
T / :INTERACTIVE) as is."
  (typecase input
    (string (encoding-protocol:encode-to-octets input :encoding encoding))
    (octets input)
    (stream (%stream-octets input encoding))
    (t input)))

(defun %input-file (octets temps)
  "OCTETS (from %INPUT-OCTETS) as a UIOP :INPUT argument: octets go through a 0600
temp file (pushed on the TEMPS cell) so nothing is decoded; anything else as is."
  (if (typep octets 'octets)
      (let ((p (%temp-file "process-in")))
        (push p (car temps))
        (%write-octets octets p))
      octets))

#+(and sbcl (not (or win32 windows)))
(progn
  (sb-alien:define-alien-type nil
      (sb-alien:struct %pollfd
                       (fd sb-alien:int)
                       (events sb-alien:short)
                       (revents sb-alien:short)))

  (defconstant +pollout+ 4)
  (defconstant +poll-closed+ (logior 8 16 32)
    "POLLERR | POLLHUP | POLLNVAL (the same on Linux and macOS).")
  (defconstant +feed-chunk+ 512
    "PIPE_BUF on macOS (Linux: 4096). After POLLOUT a write this small does not block.")

  (defun %poll-out (fd ms)
    "poll(2) FD for writing up to MS milliseconds. → revents (0: not yet)."
    (sb-alien:with-alien ((p (sb-alien:struct %pollfd)))
      (setf (sb-alien:slot p 'fd) fd
            (sb-alien:slot p 'events) +pollout+
            (sb-alien:slot p 'revents) 0)
      (let ((r (sb-alien:alien-funcall
                (sb-alien:extern-alien "poll" (function sb-alien:int (* (sb-alien:struct %pollfd))
                                                        sb-alien:unsigned-long sb-alien:int))
                (sb-alien:addr p) 1 ms)))
        (cond ((plusp r) (sb-alien:slot p 'revents))
              ((zerop r) 0)
              ((= (sb-alien:get-errno) sb-unix:eintr) 0)
              (t +poll-closed+)))))

  (defun %feed-fd (fd octets stop)
    "Write OCTETS to FD (blocking pipe) in chunks that cannot block, polling 100 ms
at a time, until done, the reader is gone (POLLERR / POLLHUP / EPIPE) or STOP's
car is true (process-backend-uiop: a feed outlived its run on Linux CI)."
    (let ((start 0) (end (length octets)))
      (sb-sys:with-pinned-objects (octets)
        (loop while (and (< start end) (not (car stop)))
              do (let ((revents (%poll-out fd 100)))
                   (cond ((logtest revents +poll-closed+) (return))
                         ((logtest revents +pollout+)
                          (multiple-value-bind (n errno)
                              (sb-unix:unix-write fd (sb-sys:vector-sap octets) start
                                                  (min +feed-chunk+ (- end start)))
                            (cond (n (incf start n))
                                  ((or (eql errno sb-unix:eintr) (eql errno sb-unix:eagain)))
                                  (t (return))))))))))))

(defun %start-feed (stream octets)
  "Start writing OCTETS to STREAM (the child's stdin pipe) in a thread that closes
STREAM when it ends; only that thread closes it. A child that stops reading or
exits ends the thread. → a feed for %STOP-FEED."
  (let ((stop (list nil)))
    (list (stack-concurrency:make-thread
           (lambda ()
             (unwind-protect
                  (handler-case
                      #+(and sbcl (not (or win32 windows)))
                    (progn (finish-output stream)
                      (%feed-fd (sb-sys:fd-stream-fd stream) octets stop))
                    #-(and sbcl (not (or win32 windows)))
                    (write-sequence octets stream)
                    (error () nil))
               (handler-case (close stream) ; flushes what WRITE-SEQUENCE buffered
                 (error () (ignore-errors (close stream :abort t))))))
           :name "process-backend-uiop feed")
          stop)))

(defun %stop-feed (feed stream)
  "End FEED (%START-FEED; NIL: nothing) once the child is gone. SBCL on Unix: the
thread sees the stop flag within 100 ms and closes STREAM itself, so no fd is
closed under a running write (and reused by another pipe). Elsewhere a feed still
blocked (a descendant holds stdin open and does not read) has its pipe closed
under it."
  (declare (ignorable stream))
  (when feed
    (destructuring-bind (thread stop) feed
      (setf (car stop) t)
      #-(and sbcl (not (or win32 windows)))
      (when (stack-concurrency:thread-alive-p thread)
        (ignore-errors (close stream :abort t)))
      (ignore-errors (stack-concurrency:join-thread thread :timeout 5)))))

(defun %utf-8-whole (octets)
  "OCTETS without a trailing UTF-8 sequence cut short."
  (let* ((n (length octets))
         (lead (loop for i from (1- n) downto (max 0 (- n 4))
                     unless (= #b10 (ldb (byte 2 6) (aref octets i)))
                       return i)))
    (if (null lead)
        octets
        (let* ((b (aref octets lead))
               (want (cond ((< b #x80) 1) ((= (ldb (byte 3 5) b) #b110) 2)
                           ((= (ldb (byte 4 4) b) #b1110) 3) ((= (ldb (byte 5 3) b) #b11110) 4)
                           (t 1))))
          (if (< (- n lead) want) (subseq octets 0 lead) octets)))))

(defun %decode (octets kind encoding command &optional truncated)
  "Captured OCTETS as KIND: NIL → empty octets, :OCTETS → OCTETS, :STRING → decoded.
TRUNCATED: OCTETS were cut at the output limit; a UTF-8 character split by the
cut is dropped."
  (ecase kind
    ((nil) (%empty-octets))
    (:octets octets)
    (:string
     (handler-case (encoding-protocol:decode-octets
                    (if (and truncated (member encoding '(:utf-8 :utf8)))
                        (%utf-8-whole octets)
                        octets)
                    :encoding encoding)
       (encoding-protocol:encoding-error (c)
         (%wrap command (format nil "cannot decode output as ~a" encoding) c))))))

(defun %read-octets-limited (path limit)
  "The first LIMIT octets of PATH (all with LIMIT NIL). → (values octets truncated-p)."
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let* ((size (file-length s))
           (n (if limit (min size limit) size))
           (v (make-array n :element-type '(unsigned-byte 8)))
           (got (read-sequence v s)))
      (values (if (= got n) v (subseq v 0 got))
              (and limit (> size limit))))))

(defun %capture (path kind encoding command limit)
  "PATH's captured output as KIND. → (values decoded truncated-p)."
  (if kind
      (multiple-value-bind (octets truncated) (%read-octets-limited path limit)
        (values (%decode octets kind encoding command truncated) truncated))
      (values (%empty-octets) nil)))

;;; Pipe capture
;;;
;;; With threads (SBCL :SB-THREAD), RUN captures stdout / stderr through pipes,
;;; one drain thread per pipe, not through temp files: a sandboxed child
;;; (macOS Seatbelt) may be denied fstat(2) on a regular file it inherited but
;;; did not open, and macOS cat(1) exits on that (egao1980/compute-backend-seatbelt#2).
;;; A pipe has no path to deny. Without threads, temp files as before.

(defun %pipe-capture-p ()
  ;; UIOP must expose independent binary stdout and stderr streams.
  ;; ECL's bundled UIOP combines them, so keep file capture there.
  (member (stack-concurrency:concurrency-implementation) '(:sbcl :ccl)))

(defun %drain-octets (stream limit)
  "Read STREAM to EOF, or until LIMIT octets (NIL: no limit), then close it.
→ (values octets truncated-p), or the error that stopped the read. Closing at the
limit gives the child SIGPIPE / EPIPE on its next write."
  (handler-case
      (unwind-protect
           (let ((chunks '())
                 (total 0)
                 (truncated nil))
             (loop (let* ((size (if limit (min 65536 (- limit total)) 65536)))
                     (when (zerop size)
                       ;; At the cap: one more byte tells a cut from an exact fit.
                       (setf truncated (and (read-byte stream nil nil) t))
                       (return))
                     (let* ((buf (make-array size :element-type '(unsigned-byte 8)))
                            (n (read-sequence buf stream)))
                       (when (zerop n) (return))
                       (push (if (= n (length buf)) buf (subseq buf 0 n)) chunks)
                       (incf total n))))
             (let ((out (make-array total :element-type '(unsigned-byte 8)))
                   (start 0))
               (dolist (chunk (nreverse chunks))
                 (replace out chunk :start1 start)
                 (incf start (length chunk)))
               (values out truncated)))
        (ignore-errors (close stream :abort t)))
    (error (c) c)))

(defun %start-drain (stream limit)
  "A thread draining STREAM (%DRAIN-OCTETS with LIMIT), or NIL when STREAM is NIL."
  (when stream
    (stack-concurrency:make-thread (lambda () (%drain-octets stream limit))
                                   :name "process-backend-uiop drain")))

(defun %make-deadline (timeout)
  "A deadline cell for TIMEOUT seconds from now, or NIL for no timeout. Shared
by every wait of one call; CONTINUE moves it."
  (when timeout
    (list timeout (+ (get-internal-real-time)
                     (ceiling (* timeout internal-time-units-per-second))))))

(defun %deadline-passed-p (deadline)
  (>= (get-internal-real-time) (second deadline)))

(defun %signal-timeout (handle deadline what)
  "PROCESS-TIMEOUT-ERROR for HANDLE. CONTINUE gives DEADLINE another timeout from now."
  (let ((timeout (first deadline)))
    (restart-case
        (error 'process-protocol:process-timeout-error
               :command (handle-command handle) :timeout timeout :process handle)
      (continue ()
        :report (lambda (s) (format s "Wait another ~a seconds for ~a." timeout what))
        (setf (second deadline)
              (+ (get-internal-real-time)
                 (ceiling (* timeout internal-time-units-per-second))))
        nil))))

(defun %drain-done-p (thread)
  (not (stack-concurrency:thread-alive-p thread)))

(defun %join-drain (thread handle deadline command)
  "THREAD's octets (empty for NIL) and whether they were cut at the limit. Waits
for EOF: every writer of the pipe (the child and any descendant that kept it) has
closed it, or the limit was reached. DEADLINE (%MAKE-DEADLINE) is shared with the
child wait; on expiry PROCESS-TIMEOUT-ERROR + CONTINUE. → (values octets truncated-p)."
  (if (null thread)
      (values (%empty-octets) nil)
      (let ((result
              (handler-case
                  (multiple-value-list
                   (if (null deadline)
                       (stack-concurrency:join-thread thread)
                       (loop
                         (let ((pause 0.001))
                           (loop until (or (%drain-done-p thread)
                                           (%deadline-passed-p deadline))
                                 do (sleep pause)
                                    (setf pause (min 0.05 (* pause 2))))
                           (when (%drain-done-p thread)
                             (return (stack-concurrency:join-thread thread)))
                           (%signal-timeout handle deadline "the output")))))
                (stack-concurrency:thread-failed (c)
                  (%wrap command "cannot read output" c)))))
        (typecase (first result)
          (octets (values (first result) (second result)))
          (condition (%wrap command "cannot read output" (first result)))
          (t (%wrap command "cannot read output" "the drain thread did not finish"))))))

(defun %truncated (out-cut err-cut)
  "BACKEND-RUN's fourth value: the streams cut at the output limit, or NIL."
  (append (when out-cut (list :output)) (when err-cut (list :error-output))))

;;; Waiting

(defun %reap (handle)
  "Reap HANDLE once; later and concurrent calls get the cached exit code.
SBCL (#24): PROCESS-WAIT keeps its wake pipe on the process object but
registers the pipe's fd handler in the calling thread only; a second thread
reaping the same process closes the first thread's pipe under its handler, and
that thread's next serve-event (a stdin read) fails with a bad descriptor.
Unix, :PROCESS-GROUP T: at the reap, note whether the group still has members;
an empty group's id may be reused, so a later tree kill must not signal it (#40)."
  (flet ((reap ()
           (or (handle-exit-code% handle)
               (let ((code (uiop:wait-process (handle-info handle))))
                 #+(and sbcl (not (or win32 windows)))
                 (when (and (handle-process-group-p handle) (handle-pid handle))
                   (setf (handle-group-alive% handle)
                         (zerop (%killpg (handle-pid handle) 0))))
                 (setf (handle-exit-code% handle) code)))))
    (stack-concurrency:with-lock ((handle-reap-lock handle)) (reap))))

(defun %files-over-limit (files limit)
  "A function: true once one of FILES (NIL entries skipped) holds more than LIMIT
octets. File capture has no pipe to close at the limit (compute-protocol#15)."
  (lambda ()
    (some (lambda (file)
            (and file
                 (let ((size (ignore-errors
                               (with-open-file (s file :element-type '(unsigned-byte 8))
                                 (file-length s)))))
                   (and size (> size limit)))))
          files)))

(defun %wait-until (handle deadline &optional over-limit)
  "Poll HANDLE until DEADLINE (%MAKE-DEADLINE; NIL: none). → exit code, or NIL when
still running. OVER-LIMIT (NIL or a function): when it returns true the child
(its tree with :PROCESS-GROUP T) is killed, as a closed pipe would stop it."
  (let ((info (handle-info handle))
        (pause 0.001))
    (loop
      (unless (uiop:process-alive-p info)
        (return (%reap handle)))
      (when (and over-limit (funcall over-limit))
        (return (%kill-and-reap handle)))
      (when (and deadline (%deadline-passed-p deadline))
        (return nil))
      (sleep pause)
      (setf pause (min 0.05 (* pause 2))))))

(defun %wait (handle deadline &optional over-limit)
  "Exit code of HANDLE. With DEADLINE (%MAKE-DEADLINE), PROCESS-TIMEOUT-ERROR +
CONTINUE each time it passes. OVER-LIMIT: see %WAIT-UNTIL."
  (if (and (null deadline) (null over-limit))
      (%reap handle)
      (loop
        (let ((code (%wait-until handle deadline over-limit)))
          (when code (return code))
          (%signal-timeout handle deadline "the process")))))

(defun %kill-and-reap (handle)
  "Kill HANDLE (its tree when launched with :PROCESS-GROUP T) and reap it."
  (let ((info (handle-info handle)))
    (cond ((handle-process-group-p handle) (%kill-tree handle t))
          ((uiop:process-alive-p info) (%kill-child handle t)))
    (%reap handle)))

;;; Protocol methods

;;; Launch :directory retry (egao1980/process-backend-uiop#22, #29).
;;;
;;; macOS CI, 2026-12-11 (SBCL 2.6.11 darwin-jit, cl-stack-micro image spawns):
;;; run-program's child chdir failed now and then with EFAULT ("Bad address")
;;; while the directory was there. Root cause not found; not seen again.
;;; Ruled out (#29): errno clobbering (the child's errno arrives intact), GC
;;; moving or freeing the path (pinned; NUL-terminated base-string), MAP_JIT
;;; pages after fork, darwin-jit's munmap/mmap page remap (gap widened to 3 ms),
;;; signals in the child before exec, launchd fd limits, concurrent
;;; process-wait fd churn. No repro in ~25k local launches, 2.4k stress
;;; launches and 73 cl-stack-micro spawns on the same CI slot.
;;; So: retry only EFAULT, a few times, while the directory exists; the child
;;; failed before exec, so nothing ran. Each retry warns, so CI logs show it.
;;; Other chdir errors (EACCES, ENOENT) signal at once.

(defparameter *chdir-retries* 3
  "Extra launch attempts after a failed child chdir.")

(defun %chdir-efault-p (condition)
  "True when CONDITION is SBCL run-program's child chdir failure with EFAULT."
  #+sbcl (and (typep condition 'simple-error)
              (equal (simple-condition-format-control condition)
                     "Couldn't change directory to ~S: ~A")
              (equal (second (simple-condition-format-arguments condition))
                     (sb-int:strerror 14)))
  #-sbcl (progn condition nil))

(defun %call-with-chdir-retry (directory thunk)
  "Call THUNK (it launches one child in DIRECTORY); retry a child chdir that
failed with EFAULT, with a warning each time."
  (if (null directory)
      (funcall thunk)
      (loop for attempt from 0
            do (block try
                 (handler-bind
                     ((error (lambda (c)
                               (when (and (< attempt *chdir-retries*)
                                          (%chdir-efault-p c)
                                          (uiop:directory-exists-p directory))
                                 (warn "process-backend-uiop: ~a; retry ~d of ~d (egao1980/process-backend-uiop#29)"
                                       c (1+ attempt) *chdir-retries*)
                                 (return-from try)))))
                   (return (funcall thunk))))
               (sleep (* 0.01 (expt 2 attempt))))))

(defmacro with-chdir-retry ((directory) &body body)
  `(%call-with-chdir-retry ,directory (lambda () ,@body)))

(defmethod process-protocol:backend-run
    ((backend uiop-process-backend) command
     &key input (output :octets) (error-output :octets error-output-p) (error nil error-p)
       directory env (env-mode :merge) timeout discard-stderr shell
       (external-format :utf-8) process-group output-limit)
  (declare (ignore backend))
  (check-type timeout (or null (real 0)))
  (check-type output-limit (or null (integer 0)))
  (when process-group (%check-group-request command input))
  (let* ((encoding (%encoding external-format))
         (out-kind (process-protocol:normalize-capture output :output))
         (err-kind (cond (discard-stderr nil)
                         (error-output-p (process-protocol:normalize-capture error-output :error-output))
                         (error-p (process-protocol:normalize-capture error :error))
                         (t :octets)))
         (pipes (%pipe-capture-p))
         (temps (list '()))
         (handle nil)
         (feed nil)
         (feed-stream nil)
         (finished nil))
    (multiple-value-bind (cmd env-keys) (%command-and-env command shell env env-mode directory)
      (unwind-protect
           (let* ((octets (%input-octets input encoding))
                  ;; With pipes, octets go to stdin through a pipe: no file
                  ;; holds them (process-protocol#29).
                  (fed (and pipes (typep octets 'octets)))
                  (in (if fed :stream (%input-file octets temps)))
                  (out-file (when (and out-kind (not pipes))
                              (car (push (%temp-file "process-out") (car temps)))))
                  (err-file (when (and err-kind (not pipes))
                              (car (push (%temp-file "process-err") (car temps)))))
                  (info (let ((out-spec (if (and pipes out-kind) :stream out-file))
                              (err-spec (if (and pipes err-kind) :stream err-file)))
                          (handler-case
                              (with-chdir-retry (directory)
                                (with-private-std-handles (in out-spec err-spec)
                                  (apply #'uiop:launch-program cmd
                                         :input in
                                         :output out-spec
                                         :error-output err-spec
                                         (append (when pipes
                                                   (list :element-type '(unsigned-byte 8)))
                                                 (when directory (list :directory directory))
                                                 env-keys))))
                            (error (c) (%wrap command "cannot run program" c)))))
                  ;; Drain before anything can block: a full pipe stalls the child.
                  (out-drain (when pipes (%start-drain (uiop:process-info-output info)
                                                       output-limit)))
                  (err-drain (when pipes (%start-drain (uiop:process-info-error-output info)
                                                       output-limit))))
             (when fed
               (setf feed-stream (uiop:process-info-input info)
                     feed (%start-feed feed-stream octets)))
             (setf handle (%make-handle command info process-group))
             ;; One deadline for the child and both pipes (#19).
             (let* ((deadline (%make-deadline timeout))
                    (code (%wait handle deadline
                                 (when (and output-limit (not pipes))
                                   (%files-over-limit (list out-file err-file) output-limit)))))
               (if pipes
                   (multiple-value-bind (out out-cut)
                       (%join-drain out-drain handle deadline command)
                     (multiple-value-bind (err err-cut)
                         (%join-drain err-drain handle deadline command)
                       (setf finished t)
                       (values code
                               (%decode out out-kind encoding command out-cut)
                               (%decode err err-kind encoding command err-cut)
                               (%truncated out-cut err-cut))))
                   (multiple-value-bind (out out-cut)
                       (%capture out-file out-kind encoding command output-limit)
                     (multiple-value-bind (err err-cut)
                         (%capture err-file err-kind encoding command output-limit)
                       (setf finished t)
                       (values code out err (%truncated out-cut err-cut)))))))
        ;; Leaving early (timeout, unwind) kills the child (its tree with
        ;; :PROCESS-GROUP T), which closes the pipes: the drain threads end.
        (when (and handle (not finished))
          (%kill-and-reap handle))
        (%stop-feed feed feed-stream)
        (mapc #'uiop:delete-file-if-exists (car temps))))))

(defmethod process-protocol:backend-launch
    ((backend uiop-process-backend) command
     &key input output (error-output nil error-output-p) error directory env
       (env-mode :merge) shell element-type (external-format :utf-8) process-group)
  (declare (ignore backend))
  (when process-group (%check-group-request command input))
  (let ((element-type (process-protocol:normalize-element-type element-type))
        (error-output (if error-output-p error-output error)))
    (multiple-value-bind (cmd env-keys) (%command-and-env command shell env env-mode directory)
      (%make-handle
       command
       (handler-case
           (let ((in (or input :stream))
                 (out (or output :stream))
                 (err (or error-output :stream)))
             (with-chdir-retry (directory)
               (with-private-std-handles (in out err)
                 (apply #'uiop:launch-program cmd
                        :input in
                        :output out
                        :error-output err
                        :element-type element-type
                        :external-format external-format
                        (append (when directory (list :directory directory))
                                env-keys)))))
         (error (c) (%wrap command "cannot run program" c)))
       process-group))))

(defmethod process-protocol:process-wait ((handle uiop-process-handle) &key timeout)
  (check-type timeout (or null (real 0)))
  (or (handle-exit-code% handle)
      (%wait handle (%make-deadline timeout))))

(defmethod process-protocol:process-kill ((handle uiop-process-handle) &key force tree)
  (cond
    ((not tree) (%kill-live-child handle force))
    ((handle-process-group-p handle) (%kill-tree handle force))
    (t
     (restart-case
         (error 'process-protocol:process-group-error
                :command (handle-command handle) :process handle
                :message "kill :tree t needs a handle launched with :process-group t")
       (continue ()
         :report "Kill the direct child only."
         (%kill-live-child handle force)))))
  t)

(defmethod process-protocol:process-pid ((handle uiop-process-handle))
  (handle-pid handle))

(defmethod process-protocol:backend-supports-p
    ((backend uiop-process-backend) (capability (eql :pid)))
  t)

(defmethod process-protocol:backend-supports-p
    ((backend uiop-process-backend) (capability (eql :process-group)))
  (%group-supported-p))

(defmethod process-protocol:backend-supports-p
    ((backend uiop-process-backend) (capability (eql :output-limit)))
  t)

(defmethod process-protocol:process-alive-p ((handle uiop-process-handle))
  ;; Reap at once when it exited, so the group check in %REAP sees the moment (#40).
  (null (process-protocol:process-exit-code handle)))

(defmethod process-protocol:process-stdin ((handle uiop-process-handle))
  ;; ECL can return the same two-way stream for both pipes. Closing
  ;; the wrapper invalidates stdout without delivering EOF to the child.
  (let* ((info (handle-info handle))
         (stream (uiop:process-info-input info)))
        (if (and (typep stream 'two-way-stream) (eq stream (uiop:process-info-output info)))
            (two-way-stream-output-stream stream)
            stream)))

(defmethod process-protocol:process-stdout ((handle uiop-process-handle))
  (let* ((info (handle-info handle))
         (stream (uiop:process-info-output info)))
        (if (and (typep stream 'two-way-stream) (eq stream (uiop:process-info-input info)))
            (two-way-stream-input-stream stream)
            stream)))

(defmethod process-protocol:process-stderr ((handle uiop-process-handle))
  (uiop:process-info-error-output (handle-info handle)))

(defmethod process-protocol:process-exit-code ((handle uiop-process-handle))
  (or (handle-exit-code% handle)
      (unless (uiop:process-alive-p (handle-info handle))
        (%reap handle))))

(use-uiop-process-backend)
