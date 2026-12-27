(in-package #:process-backend-uiop)

;;; Miser on Unix: getpgid(2) and killpg(2) through miser-ffi (process-protocol
;;; loads it), and the option that gives a child its own group (#85).

(defmacro %c-int-call (name &rest int-args)
  "Call the C function NAME, int (int, ...), of the running process."
  `(miser-ffi:foreign-call
    (miser-ffi:foreign-symbol-pointer ,name)
    (load-time-value (miser-ffi:make-foreign-signature :int ',(mapcar (constantly :int) int-args)))
    ,@int-args))

(defun %group-supported-p ()
  "True on a Miser whose RUN-PROGRAM takes :PROCESS-GROUP (egao1980/miser#28)."
  (and (member :miser-process-groups *features*) t))

(defun %group-launch-keys (process-group)
  (when process-group (list :process-group t)))

(defun %getpgid (pid)
  (%c-int-call "getpgid" pid))

(defun %killpg (pgid signal)
  (let ((result (%c-int-call "killpg" pgid signal)))
    (values result (if (eql result 0) 0 (miser-ffi:foreign-last-error)))))
