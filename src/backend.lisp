(in-package #:process-backend-uiop)

(defclass uiop-process-backend (process-protocol:process-backend) ())

(defun make-uiop-process-backend ()
  (make-instance 'uiop-process-backend))

(defun use-uiop-process-backend ()
  (setf process-protocol:*process-backend* (make-uiop-process-backend)))

(deftype octets () '(vector (unsigned-byte 8)))

(defun %empty-octets ()
  (make-array 0 :element-type '(unsigned-byte 8)))

(defun %text-format (external-format command)
  "EXTERNAL-FORMAT, an encoding name or (NAME [:REPLACEMENT char-or-NIL]), as
(NAME . OPTIONS), OPTIONS a plist DECODE-OCTETS takes. NIL: the current locale's
encoding. PROCESS-ERROR for an option this backend cannot honour (#71)."
  (cond ((null external-format) (list (%default-external-format command)))
        ((atom external-format) (list external-format))
        ((loop for (key . more) on (rest external-format) by #'cddr
               always (and (eq key :replacement) more
                           (typep (first more) '(or null character))))
         external-format)
        (t (error 'process-protocol:process-error
                  :command command
                  :message (format nil "external format ~s: the only option is :replacement, a character or nil"
                                   external-format)))))

(defun %wrap (command message cause)
  (error 'process-protocol:process-error
         :command command :cause cause
         :message (format nil "~a: ~a" message cause)))

(defun %default-external-format (command)
  "PROCESS-PROTOCOL:DEFAULT-EXTERNAL-FORMAT (the current locale's encoding), read
now on the caller's thread. PROCESS-ERROR naming COMMAND unless it is a keyword
encoding-protocol knows."
  (let ((format (process-protocol:default-external-format)))
    (unless (keywordp format)
      (error 'process-protocol:process-error
             :command command
             :message (format nil "the locale's encoding ~s is not an encoding keyword" format)))
    (unless (handler-case (encoding-protocol:find-encoding format)
              (encoding-protocol:encoding-error (c)
                (%wrap command (format nil "cannot load the locale's encoding ~s" format) c)))
      (error 'process-protocol:process-error
             :command command
             :message (format nil "the locale's encoding ~s is not a known encoding" format)))
    format))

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
with a /C or /K switch, the switches up to it and the remaining arguments,
space-joined, as one verbatim line (%CMD-LAUNCH-FORM); any other COMMAND, or one
this Lisp cannot launch that way, unchanged. (A PROGRAM containing a space or a
quote is left unchanged too: CreateProcess would get it unquoted.)"
  (let* ((program (first command))
         (args (rest command))
         (switch (position-if (lambda (a)
                                (and (stringp a)
                                     (or (string-equal a "/c") (string-equal a "/k"))))
                              args)))
    (or (and (stringp program)
             (every #'stringp args)
             switch
             (%cmd-program-p program)
             (not (find-if (lambda (c) (find c '(#\Space #\Tab #\"))) program))
             (%cmd-launch-form program
                               (mapcar #'%windows-quote (subseq args 0 (1+ switch)))
                               (format nil "~{~a~^ ~}" (subseq args (1+ switch)))))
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
  "COMMAND (a list argv whose program is a batch file) as cmd.exe with one
verbatim line for UIOP, NIL when this Lisp cannot launch that, or PROCESS-ERROR
when an argument cannot be passed safely."
  (loop for arg in command
        for i from 0
        do (unless (stringp arg)
             (%batch-refuse command i "not a string"))
           (when (find-if (lambda (c) (member c '(#\Nul #\Return #\Newline))) arg)
             (%batch-refuse command i "it holds NUL, CR or LF")))
  (when (find #\" (first command))
    (%batch-refuse command 0 "it holds a double quote"))
  (%cmd-launch-form (%cmd-exe) '("/e:ON" "/v:OFF" "/d" "/c")
                    (format nil "~{~a~^ ~}" (mapcar #'%batch-quote command))))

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
           (cond
             ((%windows-batch-command command))
             ((every #'%plain-batch-argument-p (rest command)) command)
             (t
              (error 'process-protocol:process-error
                     :command command
                     :message (format nil "batch file arguments with cmd.exe syntax are not supported on ~a"
                                      (lisp-implementation-type))))))
          (t (%windows-cmd-command command))))
       (string
        (error 'process-protocol:process-error
               :command command
               :message "string command requires :shell t"))))))

(defun %uiop-environment-p ()
  "True when this Lisp's UIOP:LAUNCH-PROGRAM gives the child :ENVIRONMENT: SBCL,
and Miser with a UIOP port from 2026-12-24 on (#47). CCL's UIOP drops it (#54),
so the other Lisps go through env(1) on Unix."
  #+(or sbcl miser) t
  #-(or sbcl miser) nil)

(defun %entry-name (entry)
  (if (consp entry)
      (car entry)
      (subseq entry 0 (or (position #\= entry :start (min 1 (length entry)))
                          (length entry)))))

(defun %env-wrapper (env env-mode)
  "env(1) argv prefix giving the child ENV / ENV-MODE (Unix, a UIOP without :ENVIRONMENT)."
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

(defun %check-program-present (command directory env env-mode)
  "For Lisps that report exec failure as an ordinary child exit on Unix
(%EXEC-FAILURE-IS-EXIT-P): check for a missing file before launching, without
guessing from the status or stderr. Leave actual executable selection and
permissions to exec. A bare name is looked up in the child's PATH (ENV /
ENV-MODE, #58), as env(1) and exec do."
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
  (check-type env-mode (member :merge :replace))
  (let ((cmd (%normalize-command command shell)))
    (when (and (%exec-failure-is-exit-p) (consp cmd))
      (%check-program-present cmd directory env env-mode))
    (if (and (null env) (eq env-mode :merge))
        (values cmd '())
        (cond
          ((%uiop-environment-p)
           (values cmd
                   (list :environment
                         (process-protocol:environment-strings
                          (process-protocol:merge-environment
                           env :base (process-protocol:environment) :mode env-mode)))))
          ((process-protocol:windows-p)
           (error 'process-protocol:process-error
                  :command command
                  :message (format nil ":env is not supported by this backend on ~a / Windows"
                                   (lisp-implementation-type))))
          (t
           (values (append (%env-wrapper env env-mode)
                           (if (stringp cmd) (list "/bin/sh" "-c" cmd) cmd))
                   '()))))))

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
          (member input '(t :interactive :inherit)))
     (%group-error command ":process-group t needs a non-inherited :input (SBCL keeps a child that shares the terminal's stdin in the parent's group)"))))

(defun %make-handle (command info process-group)
  "A handle for INFO. With PROCESS-GROUP on Unix, verify the child leads its group."
  (let* ((pid (%info-pid info))
         (handle (make-instance 'uiop-process-handle
                                :command command :info info :pid pid
                                :process-group (and process-group t))))
    (when (and process-group (not (process-protocol:windows-p)))
      (let ((pgid (if pid (%process-group-id pid) -1)))
        ;; -1: already gone (ESRCH); nothing escaped the group then.
        (unless (or (eql pgid -1) (eql pgid pid))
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

(defmacro with-private-std-handles ((&rest specs) &body body)
  `(%call-with-private-std-handles (list ,@specs) (lambda () ,@body)))

(defun %call-on-target (handle tree what report child-fn group-fn)
  "Call CHILD-FN (TREE NIL) or GROUP-FN (TREE T, HANDLE launched with
:PROCESS-GROUP T). TREE T on another handle signals PROCESS-GROUP-ERROR with a
CONTINUE restart (REPORT) that calls CHILD-FN. WHAT names the operation."
  (cond
    ((not tree) (funcall child-fn))
    ((handle-process-group-p handle) (funcall group-fn))
    (t
     (restart-case
         (error 'process-protocol:process-group-error
                :command (handle-command handle) :process handle
                :message (format nil "~A :tree t needs a handle launched with :process-group t"
                                 what))
       (continue ()
         :report (lambda (s) (write-string report s))
         (funcall child-fn))))))

(defconstant +sigterm+ 15)

(defconstant +sigkill+ 9)

(defun %kill-child (handle force)
  "Stop HANDLE's direct child. One that exited meanwhile is no error: Windows
refuses to end a process that is already ending, and Miser reports that (#49).
Windows: always forced. UIOP's taskkill without /f does nothing to a console
program, and UIOP ignores that it failed (#75)."
  (let ((info (handle-info handle))
        (urgent (or force (uiop:os-windows-p))))
    (unless urgent (%await-exec handle))
    (handler-bind ((error (lambda (c)
                            (declare (ignore c))
                            (when (loop repeat 20
                                        thereis (not (uiop:process-alive-p info))
                                        do (sleep 0.01))
                              (return-from %kill-child)))))
      (uiop:terminate-process info :urgent urgent))))

(defun %kill-live-child (handle force)
  "Kill HANDLE's direct child unless it was reaped: after the reap its pid may
belong to another process (#40). Checking reaps a child that has exited."
  (unless (process-protocol:process-exit-code handle)
    (%kill-child handle force)))

(defun %group-id-reused-p (pgid)
  "True when a live process has pid PGID and leads its own group. Our leader is
reaped, so that process is new and the group id is no longer ours (#46)."
  (eql (%process-group-id pgid) pgid))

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
       (%end-handle-job handle))
      ((process-protocol:windows-p)
       ;; Parent pids are walked now: only while the child runs is its pid ours.
       (when (uiop:process-alive-p (handle-info handle))
         (uiop:run-program (list "taskkill" "/T" "/F" "/PID" (princ-to-string pid))
                           :output nil :error-output nil :ignore-error-status t)))
      ((%group-signal-supported-p)
       ;; The group outlives its leader while any member runs; the same
       ;; reaped-group guards as an explicit signal (#40, #46).
       (%signal-group handle (if force +sigkill+ +sigterm+)))
      (t (%kill-live-child handle force)))))

;;; Explicit child signals (process-protocol 0.13.0, #42)
;;;
;;; PROCESS-SEND-SIGNAL is separate from PROCESS-KILL so older backends never
;;; receive an explicit signal through extra keywords to KILL. A direct child
;;; gets it from PROCESS-PROTOCOL:SIGNAL-PID (#68); SBCL sends :tree t to the
;;; group with killpg(2), reusing the launch-time group check and the reap-time
;;; group lifetime (#40). UIOP / SBCL cannot start a Windows child in a new
;;; console process group, so Windows signals PROCESS-NOT-SUPPORTED rather
;;; than falling back to termination.

(defun %signal-failed (handle signum message)
  "PROCESS-SIGNAL-ERROR for HANDLE, with a CONTINUE restart that returns without
sending (#46)."
  (restart-case
      (error 'process-protocol:process-signal-error
             :signum signum :command (handle-command handle) :message message)
    (continue ()
      :report "Return without sending the signal."
      nil)))

(defun %signal-live-child (handle signum)
  "Send SIGNUM to HANDLE's direct child unless it was reaped: after the reap its
pid may belong to another process (#40). Checking reaps an exited child.
A refused signal is a PROCESS-SIGNAL-ERROR (#46)."
  ;; SIGNAL-PID would end a Windows child for :TERM: no fallback to that here.
  (when (uiop:os-windows-p)
    (error 'process-protocol:process-not-supported
           :message "child signal delivery is unsupported on this platform"))
  (unless (process-protocol:process-exit-code handle)
    (let ((pid (handle-pid handle)))
      (unless (typep pid '(integer 1))
        (error 'process-protocol:process-not-supported
               :message "child signal delivery needs a known child pid"))
      (%await-exec handle)
      (handler-case (process-protocol:signal-pid pid signum)
        (process-protocol:process-signal-error (c)
          (%signal-failed handle signum (process-protocol:process-error-message c)))))))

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
          (let ((status (%send-group-signal pid signum)))
            (cond ((eq status :gone)
                   ;; Empty now: once the leader is reaped the id may be reused.
                   (when (process-protocol:process-exit-code handle)
                     (setf (handle-group-alive% handle) nil)))
                  (status
                   (%signal-failed handle signum
                                   (format nil "killpg(2) of signal ~D failed (errno ~D)"
                                           signum status)))))))))

(defmethod process-protocol:process-send-signal
    ((handle uiop-process-handle) signum &key tree)
  (check-type signum integer)
  (%call-on-target handle tree "signal" "Send the signal to the direct child only."
                   (lambda () (%signal-live-child handle signum))
                   (lambda () (%signal-group handle signum)))
  t)

;;; Files

(defun %temp-file (prefix)
  (%restrict-file (uiop:with-temporary-file (:pathname p :prefix prefix :keep t)
                    p)))

(defun %write-octets (octets path)
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8)
                          :if-exists :supersede)
    (write-sequence octets s))
  path)

(defun %read-stream-octets (stream &optional limit)
  "Read binary STREAM to EOF, or until LIMIT octets (NIL: no limit).
→ (values octets truncated-p)."
  (let ((chunks '())
        (total 0)
        (truncated nil))
    (loop (let ((size (if limit (min 65536 (- limit total)) 65536)))
            (when (zerop size)
              ;; At the cap: one more byte tells a cut from an exact fit.
              (setf truncated (and (read-byte stream nil nil) t))
              (return))
            (let* ((buf (make-array size :element-type '(unsigned-byte 8)))
                   (n (read-sequence buf stream)))
              (when (zerop n) (return))
              (push (if (= n size) buf (subseq buf 0 n)) chunks)
              (incf total n))))
    (let ((out (make-array total :element-type '(unsigned-byte 8)))
          (start 0))
      (dolist (chunk (nreverse chunks))
        (replace out chunk :start1 start)
        (incf start (length chunk)))
      (values out truncated))))

(defun %stream-octets (stream encoding)
  (if (subtypep (stream-element-type stream) '(unsigned-byte 8))
      (values (%read-stream-octets stream))
      (encoding-protocol:encode-to-octets (uiop:slurp-stream-string stream) :encoding encoding)))

(defun %input-octets (input encoding)
  "String, octet-vector or stream INPUT as octets; any other INPUT (NIL, a pathname,
T / :INTERACTIVE) as is."
  (typecase input
    (string (encoding-protocol:encode-to-octets input :encoding encoding))
    (octets input)
    (stream (%stream-octets input encoding))
    (t input)))

(defun %start-feed (stream octets)
  "Start writing OCTETS to STREAM (the child's stdin pipe) in a thread that closes
STREAM when it ends; only that thread closes it. A child that stops reading or
exits ends the thread. → a FEED for %STOP-FEED."
  (let ((feed (%new-feed)))
    (setf (feed-thread feed)
          (stack-concurrency:make-thread
           (lambda ()
             (unwind-protect
                  (handler-case (%feed-stream stream octets feed)
                    (error () nil))
               (handler-case (close stream) ; flushes what WRITE-SEQUENCE buffered
                 (error () (ignore-errors (close stream :abort t))))))
           :name "process-backend-uiop feed"))
    feed))

(defun %stop-feed (feed stream)
  "End FEED (%START-FEED; NIL: nothing) once the child is gone. When the feed
stops itself (SBCL on Unix), the thread sees the stop flag within 100 ms and
closes STREAM itself, so no fd is closed under a running write (and reused by
another pipe). Elsewhere a feed still blocked (a descendant holds stdin open
and does not read) has its pipe closed under it."
  (when feed
    (let ((thread (feed-thread feed)))
      (setf (feed-stop feed) t)
      (when (and (not (%feed-stops-itself-p))
                 (stack-concurrency:thread-alive-p thread))
        (ignore-errors (close stream :abort t)))
      (ignore-errors (stack-concurrency:join-thread thread :timeout 5)))))

(defun %stdio-spec (spec)
  "SPEC for UIOP: :INHERIT (process-protocol 0.15.0, #62) is UIOP's :INTERACTIVE,
the parent's own descriptor as is."
  (if (eq spec :inherit) :interactive spec))

(defun %capture-kind (capture name)
  "BACKEND-RUN's kind for CAPTURE (of option NAME): :INHERIT, or as
PROCESS-PROTOCOL:NORMALIZE-CAPTURE (which refuses :INHERIT)."
  (if (eq capture :inherit)
      :inherit
      (process-protocol:normalize-capture capture name)))

(defun %captured-p (kind)
  (member kind '(:octets :string)))

(defun %decode (octets kind text-format command &optional truncated)
  "Captured OCTETS as KIND: NIL → empty octets, :OCTETS → OCTETS, :STRING → decoded
in TEXT-FORMAT (%TEXT-FORMAT). TRUNCATED: OCTETS were cut at the output limit; a
character split by the cut is dropped (any encoding)."
  (ecase kind
    ((nil) (%empty-octets))
    (:inherit nil)
    (:octets octets)
    (:string
     (destructuring-bind (encoding &rest options) text-format
       (handler-case (values (apply #'encoding-protocol:decode-octets
                                    octets :encoding encoding
                                    :incomplete (if truncated :drop :error)
                                    options))
         (encoding-protocol:encoding-error (c)
           (%wrap command (format nil "cannot decode output as ~a" encoding) c)))))))

(defun %read-octets-limited (path limit)
  "The first LIMIT octets of PATH (all with LIMIT NIL). → (values octets truncated-p)."
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let* ((size (file-length s))
           (n (if limit (min size limit) size))
           (v (make-array n :element-type '(unsigned-byte 8)))
           (got (read-sequence v s)))
      (values (if (= got n) v (subseq v 0 got))
              (and limit (> size limit))))))

(defun %capture (path kind text-format command limit)
  "PATH's captured output as KIND. → (values decoded truncated-p)."
  (if (%captured-p kind)
      (multiple-value-bind (octets truncated) (%read-octets-limited path limit)
        (values (%decode octets kind text-format command truncated) truncated))
      (values (%decode nil kind text-format command) nil)))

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
      (unwind-protect (%read-stream-octets stream limit)
        (ignore-errors (close stream :abort t)))
    (error (c) c)))

(defun %start-drain (stream limit)
  "A thread draining STREAM (%DRAIN-OCTETS with LIMIT), or NIL when STREAM is NIL."
  (when stream
    (stack-concurrency:make-thread (lambda () (%drain-octets stream limit))
                                   :name "process-backend-uiop drain")))

(defstruct (deadline (:constructor %new-deadline (timeout)))
  "One timeout shared by every wait of one call; CONTINUE moves its expiry."
  (timeout 0 :type real)
  (expiry 0 :type integer))

(defun %extend-deadline (deadline)
  "Set DEADLINE's expiry to its timeout from now. → DEADLINE."
  (setf (deadline-expiry deadline)
        (+ (get-internal-real-time)
           (ceiling (* (deadline-timeout deadline) internal-time-units-per-second))))
  deadline)

(defun %make-deadline (timeout)
  "A deadline TIMEOUT seconds from now, or NIL for no timeout."
  (when timeout (%extend-deadline (%new-deadline timeout))))

(defun %deadline-passed-p (deadline)
  (>= (get-internal-real-time) (deadline-expiry deadline)))

(defun %poll-until (predicate &optional deadline)
  "Call PREDICATE until it returns true (→ that value) or DEADLINE (NIL: none)
passes (→ NIL), sleeping 1 ms at first, doubled up to 50 ms."
  (let ((pause 0.001))
    (loop
      (let ((value (funcall predicate)))
        (when value (return value)))
      (when (and deadline (%deadline-passed-p deadline))
        (return nil))
      (sleep pause)
      (setf pause (min 0.05 (* pause 2))))))

(defun %signal-timeout (handle deadline what)
  "PROCESS-TIMEOUT-ERROR for HANDLE. CONTINUE gives DEADLINE another timeout from now."
  (let ((timeout (deadline-timeout deadline)))
    (restart-case
        (error 'process-protocol:process-timeout-error
               :command (handle-command handle) :timeout timeout :process handle)
      (continue ()
        :report (lambda (s) (format s "Wait another ~a seconds for ~a." timeout what))
        (%extend-deadline deadline)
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
                         (when (%poll-until (lambda () (%drain-done-p thread)) deadline)
                           (return (stack-concurrency:join-thread thread)))
                         (%signal-timeout handle deadline "the output"))))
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
               (let ((code (progn
                             (%await-exit (handle-info handle) (handle-pid handle))
                             (uiop:wait-process (handle-info handle)))))
                 (when (and (handle-process-group-p handle) (handle-pid handle)
                            (not (process-protocol:windows-p)))
                   (setf (handle-group-alive% handle)
                         (%group-has-members-p (handle-pid handle))))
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
        (code nil))
    (when (%poll-until (lambda ()
                         (cond ((not (uiop:process-alive-p info))
                                (setf code (%reap handle))
                                t)
                               ((and over-limit (funcall over-limit))
                                (setf code (%kill-and-reap handle))
                                t)))
                       deadline)
      code)))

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

(defun %launch (command cmd in out err directory env-keys &rest keys)
  "Start CMD (from %COMMAND-AND-ENV) with stdin IN, stdout OUT and stderr ERR in
DIRECTORY. KEYS: more UIOP:LAUNCH-PROGRAM arguments. → the process-info.
A launch error is wrapped as PROCESS-ERROR naming COMMAND."
  (handler-case
      (with-chdir-retry (directory)
        (with-private-std-handles (in out err)
          (apply #'uiop:launch-program cmd
                 :input in :output out :error-output err
                 (append keys
                         (when directory (list :directory directory))
                         env-keys))))
    (error (c) (%wrap command "cannot run program" c))))

(defmethod process-protocol:backend-run
    ((backend uiop-process-backend) command
     &key input (output :octets) (error-output :octets error-output-p) (error nil error-p)
       directory env (env-mode :merge) timeout discard-stderr shell
       external-format process-group output-limit)
  (declare (ignore backend))
  (check-type timeout (or null (real 0)))
  (check-type output-limit (or null (integer 0)))
  (when process-group (%check-group-request command input))
  (let* ((out-kind (%capture-kind output :output))
         (err-kind (cond (discard-stderr nil)
                         (error-output-p (%capture-kind error-output :error-output))
                         (error-p (%capture-kind error :error))
                         (t :octets)))
         (text-format (when (or external-format
                                ;; The locale is read only when text is encoded or decoded.
                                (eq out-kind :string) (eq err-kind :string)
                                (stringp input)
                                (and (streamp input)
                                     (not (subtypep (stream-element-type input) '(unsigned-byte 8)))))
                        (%text-format external-format command)))
         (pipes (%pipe-capture-p))
         (temps '())
         (handle nil)
         (feed nil)
         (feed-stream nil)
         (finished nil))
    (multiple-value-bind (cmd env-keys) (%command-and-env command shell env env-mode directory)
      (unwind-protect
           (let* ((octets (%input-octets (%stdio-spec input) (first text-format)))
                  ;; With pipes, octets go to stdin through a pipe: no file
                  ;; holds them (process-protocol#29).
                  (fed (and pipes (typep octets 'octets)))
                  (in (cond (fed :stream)
                            ;; Octets go through a 0600 temp file, so nothing is decoded.
                            ((typep octets 'octets)
                             (let ((path (%temp-file "process-in")))
                               (push path temps)
                               (%write-octets octets path)))
                            (t octets)))
                  (out-file (when (and (%captured-p out-kind) (not pipes))
                              (car (push (%temp-file "process-out") temps))))
                  (err-file (when (and (%captured-p err-kind) (not pipes))
                              (car (push (%temp-file "process-err") temps))))
                  (info (let ((out-spec (cond ((eq out-kind :inherit) :interactive)
                                              ((and pipes out-kind) :stream)
                                              (t out-file)))
                              (err-spec (cond ((eq err-kind :inherit) :interactive)
                                              ((and pipes err-kind) :stream)
                                              (t err-file))))
                          (apply #'%launch command cmd in out-spec err-spec directory env-keys
                                 (when pipes (list :element-type '(unsigned-byte 8))))))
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
                               (%decode out out-kind text-format command out-cut)
                               (%decode err err-kind text-format command err-cut)
                               (%truncated out-cut err-cut))))
                   (multiple-value-bind (out out-cut)
                       (%capture out-file out-kind text-format command output-limit)
                     (multiple-value-bind (err err-cut)
                         (%capture err-file err-kind text-format command output-limit)
                       (setf finished t)
                       (values code out err (%truncated out-cut err-cut)))))))
        ;; Leaving early (timeout, unwind) kills the child (its tree with
        ;; :PROCESS-GROUP T), which closes the pipes: the drain threads end.
        (when (and handle (not finished))
          (%kill-and-reap handle))
        (%stop-feed feed feed-stream)
        (mapc #'uiop:delete-file-if-exists temps)))))

(defun %attach-text-streams (handle text-format)
  "Wrap HANDLE's octet pipes as text streams in TEXT-FORMAT (%TEXT-FORMAT), line
ends untranslated, replacing what does not transcode when it has :REPLACEMENT.
An encoding a text stream cannot take: kill and reap the child, close its
pipes, then PROCESS-ERROR."
  (destructuring-bind (encoding &rest options) text-format
    (flet ((text-stream (pipe direction)
             (when pipe
               (let ((text (encoding-protocol:make-text-stream pipe :encoding encoding :line-end :lf)))
                 (if options
                     (%make-replacing-stream text direction (getf options :replacement))
                     text)))))
      (handler-case
          (setf (handle-text-streams% handle)
                (list (text-stream (%pipe-stdin handle) :output)
                      (text-stream (%pipe-stdout handle) :input)
                      (text-stream (%pipe-stderr handle) :input)))
        (encoding-protocol:encoding-error (c)
          (%kill-and-reap handle)
          (uiop:close-streams (handle-info handle))
          (%wrap (handle-command handle) (format nil "cannot use encoding ~s for the pipes" encoding) c))))))

(defmethod process-protocol:backend-launch
    ((backend uiop-process-backend) command
     &key input output (error-output nil error-output-p) error directory env
       (env-mode :merge) shell element-type external-format process-group)
  (declare (ignore backend))
  (when process-group (%check-group-request command input))
  (let* ((element-type (process-protocol:normalize-element-type element-type))
         (error-output (if error-output-p error-output error))
         ;; The locale is read only for character streams.
         (text-format (when (subtypep element-type 'character)
                        (%text-format external-format command))))
    (multiple-value-bind (cmd env-keys) (%command-and-env command shell env env-mode directory)
      ;; Character pipes are octet pipes under encoding-protocol text streams, so
      ;; the Lisp's own external formats do not limit them (#65).
      (let ((handle (%make-handle
                     command
                     (%launch command cmd (%stdio-spec (or input :stream)) (%stdio-spec (or output :stream))
                              (%stdio-spec (or error-output :stream))
                              directory env-keys
                              :element-type (if text-format '(unsigned-byte 8) element-type))
                     process-group)))
        (when text-format (%attach-text-streams handle text-format))
        handle))))

(defmethod process-protocol:process-wait ((handle uiop-process-handle) &key timeout)
  (check-type timeout (or null (real 0)))
  (or (handle-exit-code% handle)
      (%wait handle (%make-deadline timeout))))

(defmethod process-protocol:process-kill ((handle uiop-process-handle) &key force tree)
  (%call-on-target handle tree "kill" "Kill the direct child only."
                   (lambda () (%kill-live-child handle force))
                   (lambda () (%kill-tree handle force)))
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

(defmethod process-protocol:backend-supports-p
    ((backend uiop-process-backend) (capability (eql :inherit-stdio)))
  t)

(defmethod process-protocol:process-alive-p ((handle uiop-process-handle))
  ;; Reap at once when it exited, so the group check in %REAP sees the moment (#40).
  (null (process-protocol:process-exit-code handle)))

(defun %pipe-stdin (handle)
  ;; ECL can return the same two-way stream for both pipes. Closing
  ;; the wrapper invalidates stdout without delivering EOF to the child.
  (let* ((info (handle-info handle))
         (stream (uiop:process-info-input info)))
    (if (and (typep stream 'two-way-stream) (eq stream (uiop:process-info-output info)))
        (two-way-stream-output-stream stream)
        stream)))

(defun %pipe-stdout (handle)
  (let* ((info (handle-info handle))
         (stream (uiop:process-info-output info)))
    (if (and (typep stream 'two-way-stream) (eq stream (uiop:process-info-input info)))
        (two-way-stream-input-stream stream)
        stream)))

(defun %pipe-stderr (handle)
  (uiop:process-info-error-output (handle-info handle)))

(defmethod process-protocol:process-stdin ((handle uiop-process-handle))
  (let ((text (handle-text-streams% handle)))
    (if text (first text) (%pipe-stdin handle))))

(defmethod process-protocol:process-stdout ((handle uiop-process-handle))
  (let ((text (handle-text-streams% handle)))
    (if text (second text) (%pipe-stdout handle))))

(defmethod process-protocol:process-stderr ((handle uiop-process-handle))
  (let ((text (handle-text-streams% handle)))
    (if text (third text) (%pipe-stderr handle))))

(defmethod process-protocol:process-exit-code ((handle uiop-process-handle))
  (or (handle-exit-code% handle)
      (unless (uiop:process-alive-p (handle-info handle))
        (%reap handle))))

(use-uiop-process-backend)
