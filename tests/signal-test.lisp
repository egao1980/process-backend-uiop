(in-package #:process-backend-uiop/tests)

;;; process-protocol 0.13.0: explicit child signals (process-send-signal and
;;; kill :signal) on the UIOP backend (#42). Unix SBCL, ECL and CCL deliver to
;;; the direct child; SBCL also to the process group. An explicit signal never
;;; falls back to termination.

(defun signal-delivery-supported-p ()
  "True when this image can deliver an explicit signal to a child."
  (and (not (windows-p))
       #+(or sbcl ecl ccl miser) t
       #-(or sbcl ecl ccl miser) nil))

(defmacro with-signal-delivery (&body body)
  `(if (signal-delivery-supported-p)
       (with-programs ("sh" "sleep") ,@body)
       (skip "no child signal delivery on this implementation")))

(defun exit-zero-script ()
  "sh: catch SIGUSR1 and exit 0, say ready, then sleep until signalled."
  (format nil "trap 'exit 0' ~d; echo ready; while :; do sleep 0.1; done"
          (process-protocol:signal-number :usr1)))

(defun ignored-usr1-script ()
  "sh: ignore SIGUSR1, say ready, then sleep until killed."
  (format nil "trap '' ~d; echo ready; while :; do sleep 0.1; done"
          (process-protocol:signal-number :usr1)))

(defun read-ready (handle)
  (read-line (process-protocol:stdout handle) nil ""))

(deftest signal-direct-child-exits-on-usr1
  (with-signal-delivery
    (let ((h (process-protocol:launch (list "sh" "-c" (exit-zero-script)))))
      (unwind-protect
           (progn
             (ok (search "ready" (read-ready h)))
             (ok (eq t (process-protocol:process-send-signal
                        h (process-protocol:signal-number :usr1))))
             (ok (eql 0 (process-protocol:wait h :timeout 10))
                 "the direct child caught SIGUSR1 and exited 0")
             (ng (process-protocol:alive-p h)))
        (when (process-protocol:alive-p h)
          (process-protocol:kill h :force t)
          (reap h))))))

(deftest explicit-signal-ignores-force-and-does-not-terminate
  (with-signal-delivery
    (let ((h (process-protocol:launch (list "sh" "-c" (ignored-usr1-script)))))
      (unwind-protect
           (progn
             (ok (search "ready" (read-ready h)))
             (ok (eq t (process-protocol:kill h :signal :usr1 :force t)))
             (sleep 0.2)
             (ok (process-protocol:alive-p h)
                 "an ignored signal with :force t leaves the child running")
             (ok (eq t (process-protocol:kill h :force t)))
             (reap h)
             (ng (process-protocol:alive-p h)))
        (when (process-protocol:alive-p h)
          (process-protocol:kill h :force t)
          (reap h))))))

(deftest signal-child-does-not-reach-grandchild
  (with-signal-delivery
    (let* ((script (format nil "trap 'exit 0' ~d; sleep 100 & echo $!; while :; do sleep 0.1; done"
                           (process-protocol:signal-number :usr1)))
           (h (process-protocol:launch (list "sh" "-c" script)))
           (grandchild (integer-line (process-protocol:stdout h))))
      (unwind-protect
           (progn
             (check-grandchild-pid grandchild "the shell printed the background pid")
             (ok (eq t (process-protocol:kill h :signal :usr1)))
             (ok (eql 0 (process-protocol:wait h :timeout 10))
                 "the direct child caught SIGUSR1 and exited 0")
             (when grandchild
               (ok (pid-alive-p grandchild)
                   "a direct signal leaves the grandchild running")))
        (when (and grandchild (pid-alive-p grandchild))
          (ignore-errors
            (process-protocol:run (list "sh" "-c" (format nil "kill -9 ~d" grandchild)))))
        (when (process-protocol:alive-p h)
          (process-protocol:kill h :force t)
          (reap h))))))

(deftest signal-tree-needs-process-group
  (with-signal-delivery
    (let ((h (process-protocol:launch (list "sh" "-c" (exit-zero-script)))))
      (unwind-protect
           (progn
             (ok (search "ready" (read-ready h)))
             (ok (signals (process-protocol:kill h :signal :usr1 :tree t)
                          'process-protocol:process-group-error))
             (ok (process-protocol:alive-p h) "a refused tree signal sends nothing")
             (let ((condition nil)
                   (restarts '())
                   (result nil))
               (handler-bind ((process-protocol:process-group-error
                                (lambda (c)
                                  (setf condition c
                                        restarts (mapcar #'restart-name (compute-restarts c)))
                                  (continue c))))
                 (setf result (process-protocol:kill h :signal :usr1 :tree t)))
               (ok (typep condition 'process-protocol:process-group-error))
               (ok (eq h (process-protocol:process-group-error-process condition)))
               (ok (member 'continue restarts))
               (ok (eq t result)))
             (ok (eql 0 (process-protocol:wait h :timeout 10))
                 "CONTINUE sent SIGUSR1 to the direct child, which exited 0")
             (ng (process-protocol:alive-p h)))
        (when (process-protocol:alive-p h)
          (process-protocol:kill h :force t)
          (reap h))))))

(deftest signal-tree-reaches-child-and-grandchild
  (with-signal-delivery
    (with-tree-kill ("sh" "sleep")
      (let* ((script (format nil "trap 'exit 0' ~d; sleep 100 & echo $!; sleep 100"
                             (process-protocol:signal-number :usr1)))
             (h (process-protocol:launch (list "sh" "-c" script) :process-group t))
             (grandchild (integer-line (process-protocol:stdout h))))
        (unwind-protect
             (progn
               (check-grandchild-pid grandchild "the shell printed the grandchild pid")
               (when grandchild
                 (ok (pid-alive-p grandchild) "grandchild runs before the signal"))
               (ok (eq t (process-protocol:kill h :signal :usr1 :tree t)))
               (when grandchild
                 (check-grandchild-gone grandchild "grandchild is gone after kill :signal :tree t"))
               (ok (eql 0 (process-protocol:wait h :timeout 10))
                   "the shell caught SIGUSR1 and exited 0")
               (ng (process-protocol:alive-p h)))
          (process-protocol:kill h :tree t :force t)
          (reap h))))))

(deftest signal-tree-after-leader-exited-reaches-grandchild
  (with-signal-delivery
    (with-tree-kill ("sh" "sleep")
      (let* ((h (process-protocol:launch '("sh" "-c" "sleep 100 & echo $!; exit 0")
                                         :process-group t))
             (grandchild (integer-line (process-protocol:stdout h))))
        (unwind-protect
             (progn
               (ok (zerop (process-protocol:wait h :timeout 10)))
               (check-grandchild-pid grandchild "the shell printed the grandchild pid")
               (when grandchild
                 (ok (pid-alive-p grandchild) "grandchild runs after the leader exited"))
               (ok (eq t (process-protocol:kill h :signal :usr1 :tree t)))
               (when grandchild
                 (check-grandchild-gone grandchild "grandchild is gone after the group signal")))
          (process-protocol:kill h :tree t :force t)
          (reap h))))))

(deftest kill-right-after-launch-ends-the-child
  ;; #72: on CCL the TERM was lost before the child's exec, and WAIT blocked.
  (with-programs ("cat")
    (flet ((ends-p (stop)
             (let ((h (process-protocol:launch '("cat"))))
               (funcall stop h)
               (unwind-protect
                    (handler-case (progn (process-protocol:wait h :timeout 5) t)
                      (process-protocol:process-timeout-error () nil))
                 (process-protocol:kill h :force t)
                 (process-protocol:wait h :timeout 5)))))
      (ok (loop repeat 20 always (ends-p #'process-protocol:kill)) "kill")
      (with-signal-delivery
        (ok (loop repeat 20 always (ends-p (lambda (h) (process-protocol:kill h :signal :term))))
            "kill :signal :term")))))

(deftest signal-after-wait-signals-nothing
  ;; 999 is no signal: kill(2) would fail with EINVAL, so T shows nothing was sent.
  (with-signal-delivery
    (let ((h (process-protocol:launch '("sh" "-c" "exit 0"))))
      (ok (zerop (process-protocol:wait h :timeout 10)))
      (ok (eq t (process-protocol:kill h :signal :int)))
      (ok (eq t (process-protocol:process-send-signal h 999))))))

(deftest signal-tree-after-reap-signals-nothing
  (with-signal-delivery
    (with-tree-kill ("sh")
      (let ((h (process-protocol:launch '("sh" "-c" "exit 0") :process-group t)))
        (ok (zerop (process-protocol:wait h :timeout 10)))
        (ok (eq t (process-protocol:kill h :signal :int :tree t)))
        (ok (eq t (process-protocol:process-send-signal h 999 :tree t)))))))

(deftest signal-failure-signals-process-signal-error
  ;; #46: a failed kill(2) / killpg(2) other than ESRCH is an error, with CONTINUE.
  (with-signal-delivery
    (let* ((group (process-protocol:supports-p :process-group))
           (h (process-protocol:launch '("sleep" "30") :process-group group)))
      (unwind-protect
           (progn
             (ok (equal '("sleep" "30")
                        (handler-case (process-protocol:process-send-signal h 999)
                          (process-protocol:process-signal-error (c)
                            (process-protocol:process-error-command c))))
                 "the condition names the command")
             (ok (eq t (handler-bind ((process-protocol:process-signal-error #'continue))
                         (process-protocol:process-send-signal h 999)))
                 "CONTINUE returns T")
             (when group
               (ok (signals (process-protocol:process-send-signal h 999 :tree t)
                            'process-protocol:process-signal-error)))
             (ok (process-protocol:alive-p h) "the child still runs"))
        (process-protocol:kill h :force t :tree group)
        (reap h)))))

(deftest windows-signal-delivery-unsupported
  (if (not (windows-p))
      (skip "Windows only")
      (with-programs ("sleep")
        (let ((h (process-protocol:launch '("sleep" "30") :process-group t)))
          (unwind-protect
               (progn
                 (ok (signals (process-protocol:kill h :signal :break :tree t)
                              'process-protocol:process-not-supported))
                 (ok (signals (process-protocol:kill h :signal :break)
                              'process-protocol:process-not-supported))
                 (ok (process-protocol:alive-p h)
                     "a refused signal leaves the child running"))
            (process-protocol:kill h :tree t :force t)
            (reap h))))))
