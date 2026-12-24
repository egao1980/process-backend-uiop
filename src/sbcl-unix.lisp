(in-package #:process-backend-uiop)

;;; SBCL on Unix: kill(2), killpg(2), getpgid(2), chmod(2) and a poll(2) stdin
;;; feed through sb-alien. Loaded only there (ASDF :if-feature); portable.lisp
;;; has the fallbacks.

(defun %signal-delivery-supported-p () t)

(defun %group-signal-supported-p () t)

(defun %group-supported-p () t)

(defun %process-group-id (pid)
  "getpgid(2) of PID, or -1 when PID is gone."
  (%getpgid pid))

(defun %group-has-members-p (pgid)
  "True while process group PGID has a member (killpg(2) with signal 0)."
  (zerop (%killpg pgid 0)))

(defun %feed-stops-itself-p ()
  "True: a feed thread sees its stop flag and closes the pipe itself."
  t)

(defun %feed-stream (stream octets feed)
  "Write OCTETS to STREAM (the child's stdin pipe) for FEED."
  (finish-output stream)
  (%feed-fd (sb-sys:fd-stream-fd stream) octets feed))

(defun %getpgid (pid)
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "getpgid" (function sb-alien:int sb-alien:int))
   pid))

(defun %killpg (pgid signal)
  "killpg(2). A group that no longer exists (ESRCH) is not an error."
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "killpg" (function sb-alien:int sb-alien:int sb-alien:int))
   pgid signal))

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

(defun %feed-fd (fd octets feed)
  "Write OCTETS to FD (blocking pipe) in chunks that cannot block, polling 100 ms
at a time, until done, the reader is gone (POLLERR / POLLHUP / EPIPE) or FEED's
stop flag is set (process-backend-uiop: a feed outlived its run on Linux CI)."
  (let ((start 0) (end (length octets)))
    (sb-sys:with-pinned-objects (octets)
      (loop while (and (< start end) (not (feed-stop feed)))
            do (let ((revents (%poll-out fd 100)))
                 (cond ((logtest revents +poll-closed+) (return))
                       ((logtest revents +pollout+)
                        (multiple-value-bind (n errno)
                            (sb-unix:unix-write fd (sb-sys:vector-sap octets) start
                                                (min +feed-chunk+ (- end start)))
                          (cond (n (incf start n))
                                ((or (eql errno sb-unix:eintr) (eql errno sb-unix:eagain)))
                                (t (return)))))))))))

(defconstant +esrch+ 3
  "ESRCH: the same number on Linux, macOS and the BSDs.")

(defun %kill-status (result)
  "RESULT of kill(2) / killpg(2) → NIL on success, :GONE for ESRCH, else errno."
  (if (eql result 0)
      nil
      (let ((errno (sb-alien:get-errno)))
        (if (eql errno +esrch+) :gone errno))))

(defun %send-pid-signal (pid signum)
  "kill(2) PID with SIGNUM. → NIL when sent, :GONE when PID no longer exists
(ESRCH), else errno."
  (%kill-status
   (sb-alien:alien-funcall
    (sb-alien:extern-alien "kill" (function sb-alien:int sb-alien:int sb-alien:int))
    pid signum)))

(defun %send-group-signal (pid signum)
  "killpg(2) PID's process group with SIGNUM. → NIL when sent, :GONE when the
group no longer exists (ESRCH), else errno."
  (%kill-status (%killpg pid signum)))

(defun %restrict-file (path)
  "Make PATH readable and writable by its owner only (0600), before anything is
written to it (process-protocol#29)."
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "chmod" (function sb-alien:int sb-alien:c-string sb-alien:unsigned-int))
   (uiop:native-namestring path) #o600)
  path)

(defun %chdir-efault-p (condition)
  "True when CONDITION is SBCL run-program's child chdir failure with EFAULT (#29)."
  (and (typep condition 'simple-error)
       (equal (simple-condition-format-control condition)
              "Couldn't change directory to ~S: ~A")
       (equal (second (simple-condition-format-arguments condition))
              (sb-int:strerror 14))))
