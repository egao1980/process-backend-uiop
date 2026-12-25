(in-package #:process-backend-uiop/tests)

;;; A grandchild does not keep this image's standard handles
;;; (egao1980/supervisor-protocol#9).
;;;
;;; The test image launches a child Lisp image with piped stdio (as a JSON-RPC
;;; client launches cl-stack-code --rpc). The child launches a long sleeper
;;; through this backend (as its supervisor launches a shell job), prints the
;;; sleeper's pid and exits. The child's stdout must reach EOF here once the
;;; child is gone, although the sleeper still runs. Windows (SBCL) before the
;;; fix: the sleeper inherited the child's stdout pipe, so EOF came only when
;;; the sleeper exited.

(defun %lisp-runtime-argv ()
  #+sbcl (list (uiop:native-namestring sb-ext:*runtime-pathname*)
               "--core" (uiop:native-namestring sb-ext:*core-pathname*)
               "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit")
  #-sbcl nil)

(defun %asdf-load-form ()
  "A form that loads ASDF in a --no-sysinit image."
  #+sbcl
  (let* ((home (uiop:pathname-directory-pathname sb-ext:*core-pathname*))
         (fasl (and home (probe-file (merge-pathnames "contrib/asdf.fasl" home)))))
    (if fasl
        (format nil "(load ~s)" (uiop:native-namestring fasl))
        "(require :asdf)"))
  #-sbcl "(require :asdf)")

(defun %registry-form ()
  "The source registry of this image's loaded systems, for the child image."
  (let ((dirs '()))
    (dolist (name (asdf:already-loaded-systems))
      (let ((dir (ignore-errors (asdf:system-source-directory name))))
        (when dir (pushnew (uiop:native-namestring dir) dirs :test #'string=))))
    `(:source-registry ,@(mapcar (lambda (d) (list :directory d)) dirs)
                       :ignore-inherited-configuration)))

(defun %sleeper-command (seconds)
  (append (%lisp-runtime-argv) (list "--eval" (format nil "(sleep ~d)" seconds))))

(defun %child-argv (sleeper)
  "A child image that launches SLEEPER through this backend, prints PID <n>, exits."
  (append (%lisp-runtime-argv)
          (loop for form in
                (list (%asdf-load-form)
                      (format nil "(asdf:initialize-source-registry '~s)" (%registry-form))
                      "(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream))) (asdf:load-system \"process-backend-uiop\"))"
                      (format nil "(let ((h (process-protocol:launch '~s :process-group (process-protocol:supports-p :process-group)))) (format t \"PID ~~d~~%\" (process-protocol:pid h)) (finish-output) (uiop:quit 0))"
                              sleeper))
                append (list "--eval" form))))

(defun %kill-pid (pid)
  (uiop:run-program (if (windows-p)
                        (list "taskkill" "/F" "/PID" (princ-to-string pid))
                        (list "kill" "-9" (princ-to-string pid)))
                    :ignore-error-status t :output nil :error-output nil))

(defun %pid-line (stream)
  "The pid from the first PID <n> line of STREAM, or NIL at EOF."
  (loop for line = (read-line stream nil nil)
        while line
        do (let ((p (search "PID " line)))
             (when p
               (return (parse-integer line :start (+ p 4) :junk-allowed t))))))

#+sbcl
(deftest grandchild-does-not-hold-the-parents-pipe
  (let* ((child (process-protocol:launch (%child-argv (%sleeper-command 120))
                                         :error-output nil))
         (out (process-protocol:stdout child))
         (sleeper (%pid-line out))
         (reader nil))
    (unwind-protect
         (progn
           (ok (typep sleeper '(integer 1)) "the child printed the sleeper's pid")
           (ok (eql 0 (process-protocol:wait child :timeout 60)) "the child exited")
           (when sleeper
             (ok (pid-alive-p sleeper) "the sleeper still runs"))
           (setf reader (stack-concurrency:make-thread
                         (lambda ()
                           (handler-case (progn (loop while (read-line out nil nil)) :eof)
                             (error () :error)))
                         :name "inherit-test reader"))
           (ok (wait-for (lambda () (not (stack-concurrency:thread-alive-p reader))) 20)
               "the child's stdout reached EOF while the sleeper runs"))
      (when sleeper (%kill-pid sleeper))
      (when (and reader (stack-concurrency:thread-alive-p reader))
        (ignore-errors (stack-concurrency:join-thread reader :timeout 30))))))

;;; :inherit stdio (#62, process-protocol 0.15.0)

(deftest inherit-stdio-supported
  (ok (process-protocol:supports-p :inherit-stdio)))

(deftest run-inherit-returns-nil-streams
  (with-programs ("true")
    (multiple-value-bind (code out err)
        (process-protocol:run '("true") :input :inherit :output :inherit :error-output :inherit)
      (ok (eql 0 code))
      (ok (null out) "inherited stdout captures nothing")
      (ok (null err) "inherited stderr captures nothing"))
    (multiple-value-bind (code out err)
        (process-protocol:run '("true") :output :string :error-output :inherit)
      (ok (eql 0 code))
      (ok (equal "" out))
      (ok (null err)))))

(deftest launch-inherit-has-no-streams
  (with-programs ("true")
    (let ((h (process-protocol:launch '("true") :input :inherit :output :inherit
                                                :error-output :inherit)))
      (ok (eql 0 (process-protocol:wait h :timeout 30)))
      (ok (null (process-protocol:process-stdin h)))
      (ok (null (process-protocol:process-stdout h)))
      (ok (null (process-protocol:process-stderr h))))))

#-(or win32 windows)
(deftest process-group-refuses-inherit-stdin
  (when (process-protocol:supports-p :process-group)
    (ok (signals (process-protocol:run '("true") :input :inherit :process-group t)
                 'process-protocol:process-group-error))))

(defun %sh-quote (string)
  (format nil "'~{~a~^'\\''~}'" (uiop:split-string string :separator "'")))

(defun %pty-argv (argv)
  "ARGV run by script(1) on a new pty, or NIL where script is missing."
  (cond ((not (find-program "script")) nil)
        ((uiop:os-macosx-p) (list* "script" "-q" "/dev/null" argv))
        ((uiop:os-unix-p)
         (list "script" "-qec" (format nil "~{~a~^ ~}" (mapcar #'%sh-quote argv)) "/dev/null"))))

(defun %tty-probe-argv (input)
  "A child image that runs `test -t 0` through this backend with :INPUT INPUT
and prints RESULT TTY or RESULT NOTTY."
  (append (process-protocol:fresh-image-command)
          (loop for form in
                (list (%asdf-load-form)
                      (format nil "(asdf:initialize-source-registry '~s)" (%registry-form))
                      "(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream))) (asdf:load-system \"process-backend-uiop\"))"
                      (format nil "(let ((out (nth-value 1 (process-protocol:run '(\"sh\" \"-c\" \"if [ -t 0 ]; then echo TTY; else echo NOTTY; fi\") :input ~s :output :string)))) (format t \"RESULT ~~a~~%\" (string-trim '(#\\Newline #\\Return) out)) (finish-output) (uiop:quit 0))"
                              input))
                append (list "--eval" form))))

(defun %tty-probe (input)
  "RESULT line of %TTY-PROBE-ARGV for INPUT run on a pty, or NIL."
  (let ((argv (%pty-argv (%tty-probe-argv input))))
    (when argv
      (let* ((out (nth-value 1 (process-protocol:run argv :output :string :timeout 120)))
             (start (search "RESULT " out)))
        (and start
             (string-trim '(#\Newline #\Return #\Space)
                          (subseq out (+ start 7) (position #\Newline out :start start))))))))

#-(or win32 windows)
(deftest inherit-stdin-on-a-pty-is-a-tty
  (if (and (process-protocol:fresh-image-command) (find-program "script"))
      (progn
        (ok (equal "TTY" (%tty-probe :inherit)) "the child sees the pty as its stdin")
        (ok (equal "NOTTY" (%tty-probe nil)) "control: no :inherit, no terminal"))
      (skip "needs script(1) and a fresh-image command")))
