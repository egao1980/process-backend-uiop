(in-package #:process-backend-uiop/tests)

;;; #45: on Windows (SBCL) a :PROCESS-GROUP T child leads a new console process
;;; group, and (kill h :signal :break :tree t) sends that group Ctrl+Break.
;;; waitfor.exe, cmd.exe and ping.exe come with Windows. waitfor and cmd have the
;;; default Ctrl+Break handler; ping has its own and goes on.

(defconstant +status-control-c-exit+ #xC000013A
  "3221225786: the exit code of a process ended by the default handler.")

(defmacro with-ctrl-break (&body body)
  "BODY on SBCL on Windows; skipped elsewhere."
  #+(and sbcl (or win32 windows)) `(progn ,@body)
  #-(and sbcl (or win32 windows)) `(progn '(,@body) (skip "SBCL on Windows only")))

(defmacro with-group-child ((handle &rest argv) &body body)
  "HANDLE: ARGV launched with :PROCESS-GROUP T, given 2 s to start; ended after BODY."
  `(let ((,handle (process-protocol:launch (list ,@argv) :process-group t
                                                         :output nil :error-output nil)))
     (unwind-protect (progn (sleep 2) ,@body)
       (process-protocol:kill ,handle :tree t :force t)
       (process-protocol:wait ,handle :timeout 10))))

(deftest ctrl-break-ends-a-child-with-the-default-handler
  (with-ctrl-break
    (with-group-child (h "waitfor" "/t" "60" "PbuNever")
      (ok (process-protocol:alive-p h) "running before the event")
      (ok (eq t (process-protocol:kill h :signal :break :tree t)))
      (ok (eql +status-control-c-exit+ (process-protocol:wait h :timeout 10))))))

(deftest ctrl-break-reaches-the-grandchild
  (with-ctrl-break
    (with-group-child (h "cmd.exe" "/d" "/c" "waitfor /t 60 PbuNever")
      (ok (eq t (process-protocol:kill h :signal :break :tree t)))
      ;; cmd waits for waitfor, so it ends only when the event reached both.
      (ok (eql +status-control-c-exit+ (process-protocol:wait h :timeout 10))))))

(deftest ctrl-break-is-no-termination
  (with-ctrl-break
    (with-group-child (h "ping" "-n" "60" "127.0.0.1")
      (ok (eq t (process-protocol:kill h :signal :break :tree t :force t)))
      (sleep 2)
      (ok (process-protocol:alive-p h) "ping handles Ctrl+Break and goes on"))))

(deftest ctrl-break-stays-in-its-group
  (with-ctrl-break
    (with-group-child (one "waitfor" "/t" "60" "PbuOne")
      (with-group-child (two "waitfor" "/t" "60" "PbuTwo")
        (ok (eq t (process-protocol:kill one :signal :break :tree t)))
        (ok (eql +status-control-c-exit+ (process-protocol:wait one :timeout 10)))
        (ok (process-protocol:alive-p two) "another group is not reached")))))

(deftest ctrl-break-after-exit-sends-nothing
  (with-ctrl-break
    (let ((h (process-protocol:launch '("cmd.exe" "/d" "/c" "exit 3") :process-group t)))
      (ok (eql 3 (process-protocol:wait h :timeout 10)))
      (ok (eq t (process-protocol:kill h :signal :break :tree t))))))

(deftest ctrl-break-unsupported-forms
  (with-ctrl-break
    (with-group-child (h "waitfor" "/t" "60" "PbuNever")
      (ok (signals (process-protocol:kill h :signal :break)
                   'process-protocol:process-not-supported)
          "the direct child alone cannot be targeted")
      (dolist (signal '(:int :term))
        (ok (signals (process-protocol:kill h :signal signal :tree t)
                     'process-protocol:process-not-supported)
            (format nil "~s cannot be sent" signal)))
      (ok (process-protocol:alive-p h) "a refused signal leaves the child running"))))

(deftest ctrl-break-needs-a-process-group
  (with-ctrl-break
    (let ((h (process-protocol:launch '("waitfor" "/t" "60" "PbuNever")
                                      :output nil :error-output nil)))
      (unwind-protect
           (progn
             (ok (signals (process-protocol:kill h :signal :break :tree t)
                          'process-protocol:process-group-error))
             (ok (process-protocol:alive-p h)))
        (process-protocol:kill h :force t)
        (process-protocol:wait h :timeout 10)))))

;;; The launch path changes for :PROCESS-GROUP T; what it did before stays.

(deftest group-child-keeps-the-launch-contract
  (with-ctrl-break
    (flet ((run (argv &rest keys)
             (multiple-value-bind (code out err)
                 (apply #'process-protocol:run argv :process-group t :output :string
                                                    :error-output :string :timeout 20 keys)
               (list code (string-trim '(#\Return #\Newline #\Space) out)
                     (string-trim '(#\Return #\Newline #\Space) err)))))
      (ok (equal '(3 "out" "err")
                 (run '("cmd.exe" "/d" "/c" "echo out& echo err>&2& exit 3")))
          "exit code, stdout, stderr")
      (ok (equal '(0 "b" "") (run '("findstr" "b") :input (format nil "a~%b~%"))) "stdin")
      (ok (equal '(0 "v 1" "")
                 (run '("cmd.exe" "/d" "/c" "echo %PBU_BREAK%") :env '(("PBU_BREAK" . "v 1"))))
          ":env")
      (let ((dir (uiop:native-namestring (uiop:temporary-directory))))
        (ok (string-equal (string-right-trim "\\/" dir)
                          (string-right-trim
                           "\\/" (second (run '("cmd.exe" "/d" "/c" "cd") :directory dir))))
            ":directory"))
      (ok (signals (run '("pbu-no-such-program")) 'process-protocol:process-error)
          "a missing program"))))
