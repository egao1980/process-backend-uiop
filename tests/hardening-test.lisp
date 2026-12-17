(in-package #:process-backend-uiop/tests)

;;; 2026-12-17 review fixes: process-backend-uiop#39, #40, process-protocol#29,
;;; compute-protocol#15 (output cap).

;;; #39: a list command with :shell t is refused, not joined unquoted.

(deftest shell-list-command-refused
  (ok (signals (process-protocol:run (list "echo" "safe; echo INJECTED")
                                     :shell t :output :string)
               'process-protocol:process-error))
  (ok (signals (process-protocol:launch (list "echo" "x") :shell t)
               'process-protocol:process-error))
  (with-programs ("sh")
    (ok (search "ok" (nth-value 1 (process-protocol:run "echo ok" :shell t :output :string)))
        "a string with :shell t still runs")))

;;; process-protocol#29: string / octet / stream input never sits in a file
;;; other users can read.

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

;;; compute-protocol#15: :output-limit keeps memory bounded.

(deftest output-limit-supported
  (ok (process-protocol:supports-p :output-limit)))

(defun getpid* ()
  #+sbcl (sb-unix:unix-getpid) #-sbcl nil)

(defun pipe-fds* ()
  (when (probe-file "/proc/self/fd/")
    (uiop:run-program (list "sh" "-c" "ls -l /proc/$PPID/fd | grep pipe | sed 's/.* \\([0-9]*\\) -> /\\1 /' | tr '\\n' ' '")
                      :output :string :ignore-error-status t)))

(deftest output-limit-cuts-stdout
  (with-programs ("sh" "head")
    (when (probe-file "/proc/self/fd/")
      (format t "~&DIAG before ~a~%" (pipe-fds*))
      (process-protocol:run '("sh" "-c" "echo hi") :output :string)
      (format t "~&DIAG after plain run ~a~%" (pipe-fds*))
      (process-protocol:run '("sh" "-c" "echo hi") :output :string :output-limit 100)
      (format t "~&DIAG after limited run ~a~%" (pipe-fds*))
      (process-protocol:run '("cat") :input "x" :output :string)
      (format t "~&DIAG after fed run ~a~%" (pipe-fds*)))
    (multiple-value-bind (code out err truncated)
        (handler-bind ((process-protocol:process-timeout-error
                         (lambda (c)
                           (declare (ignore c))
                           (when (probe-file "/proc/self/fd/")
                             #+sbcl
                             (dolist (th (sb-thread:list-all-threads))
                               (unless (eq th sb-thread:*current-thread*)
                                 (ignore-errors
                                   (sb-thread:interrupt-thread
                                    th (let ((o *standard-output*))
                                         (lambda ()
                                           (format o "~&DIAG bt ~a~%" (sb-thread:thread-name sb-thread:*current-thread*))
                                           (sb-debug:print-backtrace :count 25 :stream o)))))))
                             (sleep 1)
                             (format t "~&DIAG fds ~a~%~a~%" (pipe-fds*)
                                     (uiop:run-program
                                      (list "sh" "-c" "for p in $(pgrep -f 'head -c 10000000'); do echo == $p; ls -l /proc/$p/fd; done")
                                      :output :string :ignore-error-status t))))))
          (process-protocol:run '("sh" "-c" "head -c 10000000 /dev/zero")
                                :output-limit (* 1024 1024) :timeout 20))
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
      (ok (equal '(:output) truncated) "yes stops at the cap (SIGPIPE), the timeout is not needed"))))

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

;;; #40 item 12: kill after the child was reaped makes no system call on its pid.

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

;;; #40 item 10: batch files get cmd.exe quoting (BatBadBut).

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
