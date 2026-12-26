(in-package #:process-backend-uiop)

;;; SBCL on Windows: job objects for :PROCESS-GROUP T and private standard
;;; handles, kernel32 through sb-alien (no native library). Loaded only there
;;; (ASDF :if-feature); portable.lisp has the fallbacks.

(defun %group-supported-p () t)

(defun %attach-job (handle)
  "Put HANDLE's child in a new job object; the handle's finalizer closes the job
handle. When that fails: HANDLE as is."
  (let* ((pid (handle-pid handle))
         (job (and pid (%job-for-pid pid))))
    (when job
      (setf (slot-value handle 'job) job)
      (sb-ext:finalize handle (lambda () (%close-handle job)) :dont-save t)))
  handle)

(defun %end-handle-job (handle)
  "Terminate HANDLE's job and wait for its processes (%END-JOB)."
  (%end-job (handle-job handle)))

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

(defun %await-exit (info pid)
  "Wait until INFO's child, process PID, has exited and SBCL has noted it.
SBCL's own PROCESS-WAIT reads the process handle and then waits on it, while a
status check in any other thread closes the handle of an exited child. The wait
can then be on a handle value Windows has given to another object: it never
ends (#60). So wait on a handle of our own."
  (let ((process (and pid (%open-for-wait pid))))
    (unwind-protect
         ;; Alive after the open: SBCL still held its handle, so PID was not reused.
         (when (and process (uiop:process-alive-p info))
           (loop until (%wait-for-object process 100))
           ;; Notes the exit and closes SBCL's handle: WAIT-PROCESS returns at once.
           (uiop:process-alive-p info))
      (when process (%close-handle process)))))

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
        (mapc #'%close-handle handles)))))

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
         (if inheritable +handle-flag-inherit+ 0))))

(defun %std-spec-inherited-p (spec)
  "True when SPEC (an :input / :output / :error-output argument) hands the
child this image's own standard stream."
  (or (eq spec t) (eq spec :interactive)))

(defun %call-with-private-std-handles (specs thunk)
  "Call THUNK (it starts one child). SPECS: the child's :input, :output and
:error-output arguments. This image's standard handles that the child does not
take (see backend.lisp, This image's standard handles) are not inheritable
while THUNK runs."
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
              (%set-inheritable h t)))))))
