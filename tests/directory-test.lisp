(in-package #:process-backend-uiop/tests)

;;; launch :directory under load (egao1980/process-backend-uiop#22).
;;;
;;; macOS CI: the child's chdir failed now and then with EFAULT while other
;;; threads ran. Several threads launch with :directory while others cons and
;;; compile; every child must start in that directory. Bounded by time.

(defparameter *directory-stress-seconds* 8)

(defun %pwd-command ()
  (if (windows-p) '("cmd.exe" "/d" "/c" "cd") '("/bin/sh" "-c" "pwd -P")))

(defun %launch-in (dir)
  "Launch a pwd in DIR; its output line, or the error text."
  (handler-case
      (let ((h (process-protocol:launch (%pwd-command) :directory dir)))
        (prog1 (string-right-trim '(#\Return)
                                  (or (read-line (process-protocol:process-stdout h) nil) ""))
          (process-protocol:process-wait h)))
    (error (c) (format nil "ERROR: ~a" c))))

(defun %same-dir-p (got want)
  "GOT names the directory WANT. Compares the last component: Windows may
print a short (8.3) form of the parent path."
  (flet ((leaf (s) (let* ((s (string-right-trim "/\\" s))
                          (i (position-if (lambda (c) (find c "/\\")) s :from-end t)))
                     (if i (subseq s (1+ i)) s))))
    (string-equal (leaf got) (leaf want))))

#+sb-thread
(defun %directory-stress (dir seconds)
  "Launch in DIR from 4 threads for SECONDS while 2 threads cons and 1
compiles. Values: the launch count and the unexpected results."
  (let* ((stop nil)
         (lock (stack-concurrency:make-lock))
         (count 0)
         (bad '())
         (want (uiop:native-namestring (truename dir)))
         (deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second)))
         (noise (append
                 (loop repeat 2 collect
                   (stack-concurrency:make-thread
                    (lambda () (loop until stop do (make-list 5000) (make-string 3000)))))
                 (list (stack-concurrency:make-thread
                        (lambda () (loop for i from 0 until stop
                                         do (compile nil `(lambda (x) (+ x ,i))))))))))
    (unwind-protect
         (mapc #'stack-concurrency:join-thread
               (loop repeat 4 collect
                 (stack-concurrency:make-thread
                  (lambda ()
                    (loop while (< (get-internal-real-time) deadline)
                          do (let ((got (%launch-in (copy-seq (namestring dir)))))
                               (stack-concurrency:with-lock (lock)
                                 (incf count)
                                 (unless (%same-dir-p got want) (push got bad)))))))))
      (setf stop t)
      (mapc #'stack-concurrency:join-thread noise))
    (values count bad)))

(deftest launch-directory-under-load
  #-sb-thread (skip "needs threads")
  #+sb-thread
  (let ((dir (uiop:ensure-directory-pathname (marker-path "cwd"))))
    (ensure-directories-exist dir)
    (unwind-protect
         (multiple-value-bind (count bad) (%directory-stress dir *directory-stress-seconds*)
           (ok (plusp count) (format nil "~d launches" count))
           (ok (null bad) (format nil "~d of ~d children not in the directory; first: ~a"
                                  (length bad) count (first bad))))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defun %root-p ()
  (multiple-value-bind (code out) (process-protocol:run '("id" "-u") :output :string)
    (and (eql code 0) (string= (string-trim '(#\Newline #\Return #\Space) out) "0"))))

(defun %launch-warnings (dir)
  "Launch a pwd in DIR. Values: the condition class signalled (or NIL) and
the number of warnings on the way."
  (let ((warnings 0))
    (handler-bind ((warning (lambda (w) (incf warnings) (muffle-warning w))))
      (handler-case (progn (process-protocol:process-wait (process-protocol:launch (%pwd-command) :directory dir))
                      (values nil warnings))
        (process-protocol:process-error () (values 'process-protocol:process-error warnings))))))

(deftest launch-directory-failure-still-signals
  (multiple-value-bind (signalled warnings)
      (%launch-warnings (uiop:ensure-directory-pathname (marker-path "missing")))
    (ok (eq signalled 'process-protocol:process-error) "a missing directory: process-error")
    (ok (zerop warnings) "a missing directory: no retry"))
  (cond
    ((windows-p) (skip "no chmod 000 directory on Windows"))
    ((%root-p) (skip "root enters a chmod 000 directory"))
    (t
     (let ((dir (uiop:ensure-directory-pathname (marker-path "noperm"))))
       (ensure-directories-exist dir)
       (unwind-protect
            (progn
              (process-protocol:run (list "chmod" "000" (uiop:native-namestring dir)))
              (multiple-value-bind (signalled warnings) (%launch-warnings dir)
                (ok (eq signalled 'process-protocol:process-error)
                    "a directory the child cannot enter: process-error")
                (ok (zerop warnings) "EACCES is not retried: only EFAULT is (#29)")))
         (process-protocol:run (list "chmod" "755" (uiop:native-namestring dir)))
         (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))))
