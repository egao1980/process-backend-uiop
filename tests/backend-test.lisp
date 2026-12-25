(in-package #:process-backend-uiop/tests)

(defun windows-p ()
  (and (or (member :win32 *features*) (member :windows *features*)) t))

(defun find-program (name)
  "True when NAME is on PATH (Windows: also NAME.exe). The windows-latest
runner has sh / cat / printf / sleep from Git for Windows when tests run
under bash."
  (let ((exts (if (windows-p) '(".exe" "") '(""))))
    (loop for dir in (uiop:split-string (or (process-protocol:environment-variable "PATH") "")
                                        :separator (if (windows-p) ";" ":"))
          thereis (and (plusp (length dir))
                       (loop for ext in exts
                             thereis (uiop:file-exists-p
                                      (uiop:merge-pathnames*
                                       (uiop:parse-native-namestring
                                        (concatenate 'string name ext))
                                       (uiop:ensure-directory-pathname
                                        (uiop:parse-native-namestring dir)))))))))

(defmacro with-programs ((&rest names) &body body)
  `(if (every #'find-program ',names)
       (progn ,@body)
       (skip ,(format nil "needs ~{~a~^, ~} on PATH" names))))

(defun octets (&rest bytes)
  (coerce bytes '(simple-array (unsigned-byte 8) (*))))

(defun utf8 (octets)
  (encoding-protocol:decode-octets octets :encoding :utf-8))

;;; Existing behaviour

(deftest run-echo
  (multiple-value-bind (code out err)
      (process-protocol:run '("echo" "hi"))
    (ok (zerop code))
    (ok (zerop (length err)))
    (ok (search "hi" (utf8 out)))))

(deftest run-false-exit
  (multiple-value-bind (code out err)
      (process-protocol:run '("false"))
    (declare (ignore out err))
    (ok (= 1 code))))

(deftest launch-wait
  ;; Use sleep so the child is still alive when we probe (echo races on fast CI).
  (let ((h (process-protocol:launch '("sleep" "2"))))
    (ok (process-protocol:alive-p h))
    (ok (zerop (process-protocol:wait h)))
    (ng (process-protocol:alive-p h))))

;;; #24: one thread waits, another reaps the same handle the moment it exits.
;;; SBCL's PROCESS-WAIT pipe belongs to the process, its fd handler to the
;;; waiting thread: a second reaper closed it under that thread, whose next
;;; serve-event then failed ("bad file descriptor"). ~97 % of rounds before.
#+(and sbcl (not (or win32 windows)))
(deftest concurrent-waits-on-one-handle
  (let ((bad 0))
    (dotimes (i 50)
      (let* ((h (process-protocol:launch '("sleep" "0.01") :input :stream))
             (waiter (stack-concurrency:make-thread
                      (lambda ()
                        (handler-case (progn (process-protocol:wait h)
                                        ;; as a stdin read would
                                        (sb-sys:serve-all-events 0.001)
                                        nil)
                          (error (e) e)))))
             (reaper (stack-concurrency:make-thread
                      (lambda ()
                        (loop while (process-protocol:alive-p h))
                        (process-protocol:wait h)))))
        (when (stack-concurrency:join-thread waiter) (incf bad))
        (stack-concurrency:join-thread reaper)))
    (ok (zerop bad) "the waiting thread's serve-event stays usable")))

(deftest backend-bound
  (ok (typep process-protocol:*process-backend*
             'process-backend-uiop:uiop-process-backend)))

;;; Binary-safe capture (#8)

(deftest run-binary-stdout
  (with-programs ("printf")
    (multiple-value-bind (code out err)
        (process-protocol:run '("printf" "a\\000\\377\\376b"))
      (ok (zerop code))
      (ok (typep out 'process-protocol:octet-vector))
      (ok (equalp (octets 97 0 255 254 98) out))
      (ok (equalp (octets) err)))))

(deftest run-binary-stderr
  (with-programs ("sh")
    (multiple-value-bind (code out err)
        (process-protocol:run '("sh" "-c" "printf 'x\\000\\377' >&2"))
      (ok (zerop code))
      (ok (equalp (octets) out))
      (ok (equalp (octets 120 0 255) err)))))

(deftest concurrent-waits-return-the-same-exit-code
  (with-programs ("sh")
    (let* ((handle (process-protocol:launch '("sh" "-c" "exit 17")))
           (waiters (loop repeat 2
                          collect (stack-concurrency:make-thread
                                   (lambda () (process-protocol:wait handle))))))
      (dolist (waiter waiters)
        (ok (eql 17 (stack-concurrency:join-thread waiter :timeout 5))))
      (ok (eql 17 (process-protocol:wait handle))))))

(deftest run-binary-input
  (with-programs ("cat")
    (let ((bytes (octets 0 1 255 10 13 0 128 192)))
      (multiple-value-bind (code out)
          (process-protocol:run '("cat") :input bytes)
        (ok (zerop code))
        (ok (equalp bytes out))))))

(deftest run-string-input-and-output
  (with-programs ("cat")
    (multiple-value-bind (code out)
        (process-protocol:run '("cat") :input "héllo λ" :output :string)
      (ok (zerop code))
      (ok (equal "héllo λ" out)))))

(deftest run-string-output-invalid-utf8
  (with-programs ("printf")
    (ok (signals (process-protocol:run '("printf" "\\377") :output :string)
                 'process-protocol:process-error))))

(deftest run-discard-stderr
  (with-programs ("sh")
    (multiple-value-bind (code out err)
        (process-protocol:run '("sh" "-c" "echo e >&2; printf o") :error-output nil)
      (ok (zerop code))
      (ok (equalp (octets 111) out))
      (ok (equalp (octets) err)))))

(deftest run-missing-program
  (let ((missing '("no-such-program-process-backend-uiop")))
    (ok (signals (process-protocol:run missing) 'process-protocol:process-error))
    (ok (signals (process-protocol:launch missing) 'process-protocol:process-error))
    (unless (windows-p)
      (ok (signals (process-protocol:run missing :env '("FOO=1"))
                   'process-protocol:process-error))
      (ok (signals (process-protocol:launch '("./no-such-program-process-backend-uiop")
                                            :directory (uiop:temporary-directory))
                   'process-protocol:process-error)))))

(deftest nonzero-exit-is-not-a-launch-failure
  (with-programs ("sh")
    ;; Missing executables can yield 1 on ECL and 71 on CCL. Both are also
    ;; perfectly good exit codes, as is the shell's command-not-found code.
    (dolist (status '(1 71 127))
      (ok (eql status (process-protocol:run (list "sh" "-c" (format nil "exit ~d" status))))))
    (unless (windows-p)
      (ok (eql 71 (process-protocol:run "exit 71" :shell t)))
      (ok (eql 1 (process-protocol:run '("./sh" "-c" "exit 1") :directory #P"/bin/"))))))

;;; Environment (#9)

(defparameter *probe* "PROCESS_BACKEND_UIOP_PROBE")

(deffixture inherited-probe ()
  "*PROBE*=inherited in this process's environment, restored afterwards.
Yields NIL when this Lisp cannot set a variable."
  (let* ((old (process-protocol:environment-variable *probe*))
         (settable (handler-case
                       (progn (setf (process-protocol:environment-variable *probe*) "inherited")
                         t)
                     (process-protocol:environment-unsupported-error () nil))))
    (yield settable)
    (when settable
      (setf (process-protocol:environment-variable *probe*) old))))

(defun child-var (name &rest keys)
  (multiple-value-bind (code out)
      (apply #'process-protocol:run
             (list "sh" "-c" (format nil "printf %s \"$~a\"" name))
             :output :string keys)
    (assert (zerop code))
    out))

(deftest env-merges-home-survives
  (with-programs ("sh")
    (let ((home (process-protocol:environment-variable "HOME")))
      (ok (equal "1" (child-var "FOO" :env '(("FOO" . "1")))))
      (if (and home (not (windows-p)))
          (ok (equal home (child-var "HOME" :env '(("FOO" . "1")))))
          ;; MSYS sh rewrites a Windows HOME to /c/...; it must still be there.
          (ok (plusp (length (child-var "HOME" :env '(("FOO" . "1"))))))))))

(deftest env-merges-inherited
  (with-programs ("sh")
    (with-fixture (inherited inherited-probe)
      (if (not inherited)
          (skip "cannot set a variable in this process")
          (progn
            (ok (equal "inherited" (child-var *probe* :env '(("FOO" . "1")))))
            (ok (equal "over" (child-var *probe* :env (list (cons *probe* "over")))))
            ;; 0.2 call shape: "NAME=VALUE" strings, now merged.
            (ok (equal "inherited" (child-var *probe* :env '("FOO=1"))))
            (ok (equal "" (child-var *probe* :env (list (cons *probe* nil))))))))))

;;; #54: where UIOP passes :environment (SBCL, Miser), its base is
;;; process-protocol:environment, and no env(1) argv is added.
(deftest env-merge-uses-environment-not-env-argv
  (if (process-backend-uiop::%uiop-environment-p)
      (multiple-value-bind (cmd keys)
          (process-backend-uiop::%command-and-env '("true") nil '(("FOO" . "1")) :merge nil)
        (ok (equal '("true") cmd) "no env(1) prefix")
        (ok (member "FOO=1" (getf keys :environment) :test #'equal))
        (ok (subsetp (remove-if (lambda (e) (eql 0 (search "FOO=" e)))
                                (process-protocol:environment))
                     (getf keys :environment) :test #'equal)
            "the base is process-protocol:environment"))
      (skip "this Lisp's UIOP drops :environment: env(1)")))

(deftest env-replace
  (with-programs ("sh")
    (with-fixture (inherited inherited-probe)
      (if (not inherited)
          (skip "cannot set a variable in this process")
          (let ((env (append '(("ONLY" . "1"))
                             ;; Windows programs need these to start at all.
                             (when (windows-p)
                               (loop for name in '("SYSTEMROOT" "PATH")
                                     for value = (process-protocol:environment-variable name)
                                     when value collect (cons name value))))))
            (ok (equal "1" (child-var "ONLY" :env env :env-mode :replace)))
            ;; On Unix ENV has no PATH: "sh" was still found through the parent's PATH.
            (ok (equal "" (child-var *probe* :env env :env-mode :replace))))))))

(deftest env-launch
  (with-programs ("sh")
    (let ((h (process-protocol:launch '("sh" "-c" "printf %s \"$FOO\"")
                                      :env '(("FOO" . "launched")) :input nil)))
      (ok (equal "launched" (uiop:slurp-stream-string (process-protocol:stdout h))))
      (ok (zerop (process-protocol:wait h))))))

;;; Octet streams (#10)

(defun read-exactly (stream n)
  (let* ((buf (make-array n :element-type '(unsigned-byte 8)))
         (got (read-sequence buf stream)))
    (subseq buf 0 got)))

(deftest launch-octet-streams-cat
  (with-programs ("cat")
    (let ((h (process-protocol:launch '("cat") :element-type :octets))
          (a (octets 0 255 10 13 97 0 128))
          (b (octets 1 2 3 0 254 10)))
      (unwind-protect
           (let ((in (process-protocol:stdin h))
                 (out (process-protocol:stdout h)))
             ;; Two round trips on one long-lived child.
             (write-sequence a in)
             (finish-output in)
             (ok (equalp a (read-exactly out (length a))))
             (write-sequence b in)
             (finish-output in)
             (ok (equalp b (read-exactly out (length b))))
             (write-byte 7 in)
             (finish-output in)
             (ok (eql 7 (read-byte out)))
             (close in)
             ;; Bound the wait for EOF before attempting the final read.
             (let ((status (process-protocol:wait h :timeout 5)))
               (ok (zerop status)))
             (ok (eq :eof (read-byte out nil :eof))))
        (when (process-protocol:alive-p h)
          (process-protocol:kill h :force t)
          (process-protocol:wait h :timeout 5))))))

;;; Timeout (#10)

(deftest run-timeout-kills-child
  (with-programs ("sleep")
    (let ((handle nil)
          (restarts '())
          (start (get-internal-real-time)))
      (ok (signals
           (handler-bind ((process-protocol:process-timeout-error
                            (lambda (c)
                              (setf handle (process-protocol:process-timeout-error-process c)
                                    restarts (mapcar #'restart-name (compute-restarts c))))))
             (process-protocol:run '("sleep" "30") :timeout 0.5))
           'process-protocol:process-timeout-error))
      (ok (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 10))
      (ok (member 'continue restarts))
      (ok (typep handle 'process-backend-uiop:uiop-process-handle))
      (ng (process-protocol:alive-p handle)))))

(deftest run-timeout-continue
  (with-programs ("sleep")
    (let ((count 0))
      (ok (eql 0 (handler-bind ((process-protocol:process-timeout-error
                                  (lambda (c)
                                    (when (< (incf count) 50)
                                      (continue c)))))
                   (values (process-protocol:run '("sleep" "1") :timeout 0.2)))))
      (ok (plusp count)))))

(deftest run-timeout-not-reached
  (with-programs ("printf")
    (multiple-value-bind (code out)
        (process-protocol:run '("printf" "ok") :timeout 30)
      (ok (zerop code))
      (ok (equalp (octets 111 107) out)))))

;;; One deadline across the child wait and the pipe joins (#19).
;;; sh exits after 1 s; its background subshell holds stdout until 2 s.
;;; Each stage fits in 1.5 s, the whole run does not.

(defparameter *staged-script* "(sleep 2; printf x) & sleep 1")

(deftest run-timeout-spans-pipe-joins
  (with-programs ("sh" "sleep" "printf")
    (if (not (member :sb-thread *features*))
        (skip "pipe capture needs threads")
        (let ((start (get-internal-real-time)))
          (ok (signals (process-protocol:run (list "sh" "-c" *staged-script*)
                                             :timeout 1.5)
                       'process-protocol:process-timeout-error))
          (ok (< (/ (- (get-internal-real-time) start)
                    internal-time-units-per-second)
                 1.9)
              "signalled at the shared deadline")))))

(deftest run-timeout-continue-extends-deadline
  (with-programs ("sh" "sleep" "printf")
    (if (not (member :sb-thread *features*))
        (skip "pipe capture needs threads")
        (let ((count 0))
          (multiple-value-bind (code out)
              (handler-bind ((process-protocol:process-timeout-error
                               (lambda (c) (incf count) (continue c))))
                (process-protocol:run (list "sh" "-c" *staged-script*)
                                      :timeout 1.5))
            (ok (eql 0 code))
            (ok (equalp (octets 120) out))
            (ok (= 1 count) "one continue covers the rest of the run"))))))

(deftest wait-timeout-leaves-child
  (with-programs ("sleep")
    (let ((h (process-protocol:launch '("sleep" "30"))))
      (unwind-protect
           (progn
             (ok (signals (process-protocol:wait h :timeout 0.3)
                          'process-protocol:process-timeout-error))
             (ok (process-protocol:alive-p h)))
        (process-protocol:kill h :force t)
        (process-protocol:wait h))
      (ng (process-protocol:alive-p h)))))

;;; env(1) fallback for implementations without environ access (Unix)

(deftest env-replace-last-value-wins
  (if (windows-p)
      (skip "Unix environment")
      (multiple-value-bind (code out)
          (process-protocol:run '("/bin/sh" "-c" "printf %s \"$A\"")
                                :env '("A=1" ("A" . "two = 2")) :env-mode :replace
                                :output :string)
        (ok (eql 0 code))
        (ok (equal "two = 2" out)))))

(deftest env-unset-is-distinct-from-empty
  (if (windows-p)
      (skip "Unix environment")
      (with-fixture (inherited inherited-probe)
        (if (not inherited)
            (skip "cannot set a variable in this process")
            (flet ((child (env mode)
                     (multiple-value-bind (code out)
                         (process-protocol:run
                          (list "/bin/sh" "-c"
                                (format nil "printf '%s|%s' \"$FOO\" \"${~a-missing}\"" *probe*))
                          :env env :env-mode mode :output :string)
                       (ok (eql 0 code))
                       out)))
              (ok (equal "1|inherited" (child '("FOO=1") :merge)))
              (ok (equal "1|" (child (list "FOO=1" (cons *probe* "")) :merge)))
              (ok (equal "1|missing" (child (list "FOO=1" (cons *probe* nil)) :merge)))
              (ok (equal "1|missing" (child '("FOO=1") :replace))))))))

(deftest env-path-finds-bare-program
  ;; #58: a bare program is looked up in the child's PATH, not the parent's.
  (if (windows-p)
      (skip "Unix PATH")
      (progn
        (with-fixture (dir tool-dir)
          (let ((path (string-right-trim "/" (uiop:native-namestring dir))))
            (multiple-value-bind (code out)
                (process-protocol:run '("pbu-tool") :env (list (cons "PATH" path))
                                                    :output :string)
              (ok (eql 0 code))
              (ok (equal (format nil "found~%") out)))))
        (with-fixture (dir tool-on-parent-path)
          (declare (ignore dir))
          (ok (signals (process-protocol:run '("pbu-tool")
                                             :env '(("ONLY" . "1")) :env-mode :replace)
                       'process-protocol:process-error)
              ":replace without PATH does not search the parent's PATH")))))

(deffixture tool-dir ()
  "A fresh directory holding an executable sh script pbu-tool (prints found)."
  (let* ((dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "pbu-path-~36R" (random (expt 36 8)))
                                (uiop:temporary-directory))))
         (script (merge-pathnames "pbu-tool" dir)))
    (ensure-directories-exist script)
    (with-open-file (s script :direction :output :if-exists :supersede)
      (format s "#!/bin/sh~%echo found~%"))
    (process-protocol:run (list "/bin/chmod" "755" (uiop:native-namestring script)))
    (yield dir)
    (uiop:delete-directory-tree dir :validate t)))

(deffixture tool-on-parent-path (tool-dir)
  "TOOL-DIR at the front of this process's PATH, restored afterwards."
  (let ((old (process-protocol:environment-variable "PATH")))
    (setf (process-protocol:environment-variable "PATH")
          (format nil "~a~@[:~a~]" (string-right-trim "/" (uiop:native-namestring tool-dir)) old))
    (yield tool-dir)
    (setf (process-protocol:environment-variable "PATH") old)))

;;; Pipe capture (egao1980/compute-backend-seatbelt#2)

#-(or win32 windows)
(deftest run-captures-through-pipes
  ;; With threads, RUN's stdout and stderr are pipes, not temp files: a
  ;; sandboxed child may not stat a regular file it did not open.
  (with-programs ("sh" "test")
    (if (member :sb-thread *features*)
        (multiple-value-bind (code out err)
            (process-protocol:run '("sh" "-c" "test -p /dev/stdout && echo out-pipe; test -p /dev/stderr && echo err-pipe >&2")
                                  :output :string :error-output :string)
          (ok (zerop code))
          (ok (equal (format nil "out-pipe~%") out))
          (ok (equal (format nil "err-pipe~%") err)))
        (skip "no threads: temp-file capture"))))

(deftest run-large-output-both-streams
  ;; Both pipes are drained at once: neither fills up and stalls the child.
  (with-programs ("sh")
    (multiple-value-bind (code out err)
        (process-protocol:run
         '("sh" "-c" "i=0; while [ $i -lt 2000 ]; do echo 0123456789012345678901234567890123456789012345678901234567890123456789; echo e0123456789012345678901234567890123456789012345678901234567890123456789 >&2; i=$((i+1)); done")
         :timeout 60)
      (ok (zerop code))
      (ok (= (* 2000 71) (length out)))
      (ok (= (* 2000 72) (length err))))))

;;; Windows: cmd.exe gets its command line verbatim (#17)

(deftest windows-cmd-command-line
  (if (not (windows-p))
      (skip "Windows only")
      (flet ((child (argv &optional input)
               (multiple-value-bind (code out)
                   (process-protocol:run argv :input input :output :string :timeout 10)
                 (ok (eql 0 code) out)
                 (string-trim '(#\Return #\Newline) out))))
        (ok (equal "\"quoted & kept\""
                   (child '("cmd.exe" "/d" "/s" "/c" "echo" "\"quoted & kept\""))))
        (ok (equal "two words"
                   (child (list (or (process-protocol:environment-variable "COMSPEC") "CMD.EXE")
                                "/d" "/C" "echo" "two" "words"))))
        (ok (search "kept open" (child '("cmd" "/d" "/k" "echo" "kept" "open")
                                       (format nil "exit 0~c~%" #\Return))))
        (ok (search "from stdin" (child '("cmd.exe" "/d" "/q")
                                        (format nil "@echo from stdin~c~%exit 0~c~%"
                                                #\Return #\Return))))
        (with-programs ("sh")
          (ok (equal "/c|two words"
                     (child '("sh" "-c" "printf '%s|%s' \"$1\" \"$2\"" "sh" "/c" "two words"))))))))

(deftest windows-cmd-quoted-redirect
  (if (not (windows-p))
      (skip "Windows only")
      (let* ((dir (uiop:ensure-directory-pathname
                   (merge-pathnames (format nil "pbu cmd ~36R" (random (expt 36 6)))
                                    (uiop:temporary-directory))))
             (file (merge-pathnames "ran.txt" dir)))
        (ensure-directories-exist dir)
        (unwind-protect
             (multiple-value-bind (code out)
                 (process-protocol:run
                  (list "cmd.exe" "/d" "/s" "/c"
                        (format nil "echo ran> \"~a\" && echo \"quoted & kept\""
                                (uiop:native-namestring file))))
               (ok (eql 0 code) (utf8 out))
               (ok (uiop:file-exists-p file) "the quoted redirect target was written")
               (ok (search "\"quoted & kept\"" (utf8 out)) "quotes reach cmd as written"))
          (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

(deftest shell-list-command-refused
  ;; 2026-12-17 review: #39, #40, process-protocol#29, compute-protocol#15 below.
  (ok (signals (process-protocol:run (list "echo" "safe; echo INJECTED")
                                     :shell t :output :string)
               'process-protocol:process-error))
  (ok (signals (process-protocol:launch (list "echo" "x") :shell t)
               'process-protocol:process-error))
  (with-programs ("sh")
    (ok (search "ok" (nth-value 1 (process-protocol:run "echo ok" :shell t :output :string)))
        "a string with :shell t still runs")))

#-(or win32 windows)
(deftest input-not-readable-by-others
  (with-programs ("sh" "ls" "cat")
    (let ((dir (uiop:native-namestring (uiop:temporary-directory))))
      (dolist (input (list "secret stdin" (octets 1 2 3)
                           (make-string-input-stream "secret stream")))
        (multiple-value-bind (code out)
            (process-protocol:run (list "sh" "-c" "ls -l \"$1\"process-in* 2>/dev/null; cat >/dev/null"
                                        "sh" dir)
                                  :input input :output :string)
          (ok (zerop code))
          (ok (every (lambda (line) (uiop:string-prefix-p "-rw-------" line))
                     (remove "" (uiop:split-string out :separator '(#\Newline))
                             :test #'string=))
              (format nil "no input file readable by others: ~s" out)))))))

(deftest input-still-reaches-child
  (with-programs ("cat")
    (ok (equal "from stdin" (nth-value 1 (process-protocol:run '("cat") :input "from stdin"
                                                                    :output :string))))
    (ok (equalp (octets 0 255 10) (nth-value 1 (process-protocol:run '("cat")
                                                                     :input (octets 0 255 10)))))
    (with-programs ("sh")
      (ok (equal "" (nth-value 1 (process-protocol:run '("sh" "-c" "exit 0")
                                                        :input (make-string
                                                                (* 1024 1024)
                                                                :initial-element #\x)
                                                        :output :string)))
          "a child that does not read its input still ends the run"))))

(defun feed-threads ()
  #+sbcl (count "process-backend-uiop feed" (sb-thread:list-all-threads)
                :key #'sb-thread:thread-name :test #'equal)
  #-sbcl 0)

(deftest input-held-by-grandchild-ends-run
  ;; The child exits; a grandchild keeps stdin open and never reads. The run ends
  ;; with the child and leaves no feed thread behind (Linux CI: a feed outlived
  ;; its run and the fd was reused).
  (unless (process-protocol:windows-p)
    (with-programs ("sh" "sleep")
      (let ((before (feed-threads))
            (start (get-internal-real-time)))
        (ok (equal "" (nth-value 1 (process-protocol:run
                                    '("sh" "-c" "sleep 2 >/dev/null 2>&1 & exit 0")
                                    :input (make-array (* 1024 1024)
                                                       :element-type '(unsigned-byte 8)
                                                       :initial-element 120)
                                    :output :string))))
        (ok (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 1.5)
            "the run does not wait for the grandchild")
        (ok (= before (feed-threads)) "no feed thread left")
        ;; let the grandchild end before the next test
        (sleep 2.2)))))

(deftest output-limit-supported
  (ok (process-protocol:supports-p :output-limit)))

(deftest output-limit-cuts-stdout
  (with-programs ("sh" "head")
    (multiple-value-bind (code out err truncated)
        (process-protocol:run '("sh" "-c" "head -c 10000000 /dev/zero")
                              :output-limit (* 1024 1024) :timeout 60)
      (declare (ignore code err))
      (ok (= (* 1024 1024) (length out)) "1 MiB of 10 MB kept")
      (ok (equal '(:output) truncated) "the cut is reported"))))

(deftest output-limit-cuts-stderr
  (with-programs ("sh" "head")
    (multiple-value-bind (code out err truncated)
        (process-protocol:run '("sh" "-c" "echo small; head -c 100000 /dev/zero >&2")
                              :output-limit 1000 :output :string :timeout 60)
      (declare (ignore code))
      (ok (equal (format nil "small~%") out))
      (ok (= 1000 (length err)))
      (ok (equal '(:error-output) truncated)))))

(deftest output-limit-endless-writer-stops
  (with-programs ("yes")
    (multiple-value-bind (code out err truncated)
        (process-protocol:run '("yes") :output-limit 4096 :timeout 30)
      (declare (ignore code err))
      (ok (= 4096 (length out)))
      (ok (equal '(:output) truncated)
          "yes stops at the cap (SIGPIPE; file capture: killed), the timeout is not needed"))))

(deftest output-limit-under-cap-not-truncated
  (with-programs ("echo")
    (multiple-value-bind (code out err truncated)
        (process-protocol:run '("echo" "hi") :output-limit 1000 :output :string)
      (declare (ignore err))
      (ok (zerop code))
      (ok (search "hi" out))
      (ng truncated))
    (ng (nth-value 3 (process-protocol:run '("echo" "hi"))) "no limit: NIL")))

(deftest output-limit-string-cut-mid-character
  (with-programs ("printf")
    ;; é is two UTF-8 octets: a cap of 3 splits the second one.
    (multiple-value-bind (code out err truncated)
        (process-protocol:run '("printf" "ééé") :output-limit 3 :output :string)
      (declare (ignore code err))
      (ok (equal "é" out) "the split character is dropped")
      (ok (equal '(:output) truncated)))))

(deftest output-limit-string-cut-mid-utf-16-code-unit
  (with-programs ("cat")
    ;; "ab" is four UTF-16LE octets: a cap of 3 splits the second code unit.
    (multiple-value-bind (code out err truncated)
        (process-protocol:run '("cat")
                              :input (encoding-protocol:encode-to-octets "ab" :encoding :utf-16le)
                              :output-limit 3 :output :string :external-format :utf-16le)
      (declare (ignore code err))
      (ok (equal "a" out) "the split code unit is dropped")
      (ok (equal '(:output) truncated)))))

#+(and sbcl (not (or win32 windows)))
(deftest kill-after-wait-signals-nothing
  (with-programs ("true")
    (let ((h (process-protocol:launch '("true"))))
      (ok (zerop (process-protocol:wait h :timeout 10)))
      (let ((trace (make-string-output-stream)))
        (let ((*trace-output* trace))
          (eval '(trace sb-ext:process-kill))
          (unwind-protect
               (progn
                 (ok (eq t (process-protocol:kill h)))
                 (ok (eq t (process-protocol:kill h :force t))))
            (eval '(untrace sb-ext:process-kill))))
        (ng (search "PROCESS-KILL" (get-output-stream-string trace))
            "no kill(2) on a reaped pid")))))

(deftest windows-batch-arguments
  (if (not (windows-p))
      (skip "Windows only")
      (let* ((dir (uiop:ensure-directory-pathname
                   (merge-pathnames (format nil "pbu-bat-~36R" (random (expt 36 6)))
                                    (uiop:temporary-directory))))
             (bat (merge-pathnames "args.bat" dir)))
        (ensure-directories-exist dir)
        (unwind-protect
             (progn
               (with-open-file (s bat :direction :output :if-exists :supersede)
                 (format s "@echo off~c~cecho ARGS %*~c~c" #\Return #\Newline #\Return #\Newline))
               (multiple-value-bind (code out)
                   (process-protocol:run (list (uiop:native-namestring bat)
                                               "x\" & echo INJECTED"
                                               "a | echo PIPED"
                                               "%PATH%" "^caret")
                                         :output :string)
                 (ok (zerop code))
                 (let ((lines (remove "" (mapcar (lambda (l) (string-trim '(#\Return #\Space) l))
                                                 (uiop:split-string out :separator '(#\Newline)))
                                      :test #'string=)))
                   (ok (= 1 (length lines)) (format nil "one echo line: ~s" out))
                   (ng (find "INJECTED" lines :test #'string=) "no second command ran")
                   (ok (search "%PATH%" out) "%PATH% is not expanded")
                   (ok (search "^caret" out) "^ is kept")))
               (ok (signals (process-protocol:run (list (uiop:native-namestring bat)
                                                        (format nil "a~%b")))
                            'process-protocol:process-error)
                   "a newline cannot be passed safely: refused"))
          (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))
