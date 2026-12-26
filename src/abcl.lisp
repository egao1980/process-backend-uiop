(in-package #:process-backend-uiop)

;;; ABCL: the child is a java.lang.Process started here with ProcessBuilder, so
;;; its pipes carry octets (#73) and its pid needs no private slot (#57).

(defclass java-child ()
  ((process :initarg :process :reader java-child-process)
   (stdin :initarg :stdin :reader %child-stdin)
   (stdout :initarg :stdout :reader %child-stdout)
   (stderr :initarg :stderr :reader %child-stderr)))

;;; Octet streams over java.io streams

(defclass java-octet-stream (trivial-gray-streams:trivial-gray-stream-mixin)
  ((java :initarg :java :reader java-stream)))

(defclass java-input-stream (java-octet-stream
                             trivial-gray-streams:fundamental-binary-input-stream)
  ())

(defclass java-output-stream (java-octet-stream
                              trivial-gray-streams:fundamental-binary-output-stream)
  ())

(defmethod stream-element-type ((stream java-octet-stream))
  '(unsigned-byte 8))

(defmethod close :after ((stream java-octet-stream) &key abort)
  (declare (ignore abort))
  (java:jcall "close" (java-stream stream)))

(defmethod trivial-gray-streams:stream-read-byte ((stream java-input-stream))
  (let ((octet (java:jcall "read" (java-stream stream))))
    (if (minusp octet) :eof octet)))

(defmethod trivial-gray-streams:stream-listen ((stream java-input-stream))
  (plusp (java:jcall "available" (java-stream stream))))

(defmethod trivial-gray-streams:stream-read-sequence
    ((stream java-input-stream) sequence start end &key)
  (let* ((end (or end (length sequence)))
         (buffer (java:jnew-array "byte" (max 1 (min 65536 (- end start))))))
    (loop while (< start end)
          do (let ((count (java:jcall "read" (java-stream stream) buffer 0
                                      (min (java:jarray-length buffer) (- end start)))))
               (when (minusp count) (return))
               (dotimes (i count)
                 ;; Java bytes are signed.
                 (setf (elt sequence (+ start i)) (logand #xff (java:jarray-ref buffer i))))
               (incf start count)))
    start))

(defmethod trivial-gray-streams:stream-write-byte ((stream java-output-stream) octet)
  (java:jcall "write" (java-stream stream) octet)
  octet)

(defmethod trivial-gray-streams:stream-write-sequence
    ((stream java-output-stream) sequence start end &key)
  (loop for i from start below (or end (length sequence))
        do (java:jcall "write" (java-stream stream) (elt sequence i)))
  sequence)

(defmethod trivial-gray-streams:stream-finish-output ((stream java-output-stream))
  (java:jcall "flush" (java-stream stream))
  nil)

(defmethod trivial-gray-streams:stream-force-output ((stream java-output-stream))
  (java:jcall "flush" (java-stream stream))
  nil)

;;; Start

(defun %java-redirect (spec direction)
  "The ProcessBuilder.Redirect for SPEC, a UIOP stdio argument."
  (let ((class "java.lang.ProcessBuilder$Redirect"))
    (flet ((file (name)
             (java:jstatic (if (eq direction :input) "from" "to") class
                           (java:jnew "java.io.File" name))))
      (cond ((eq spec :stream) (java:jfield class "PIPE"))
            ((member spec '(:interactive t)) (java:jfield class "INHERIT"))
            ((null spec) (file (if (uiop:os-windows-p) "NUL" "/dev/null")))
            ((or (stringp spec) (pathnamep spec)) (file (uiop:native-namestring spec)))
            (t (error "unsupported stdio argument ~s" spec))))))

(defun %child-start (command &key input output error-output directory &allow-other-keys)
  "Start COMMAND, an argv list or a shell line; pipes are octet streams. -> the child."
  (let* ((argv (cond ((consp command) command)
                     ((uiop:os-windows-p) (list "cmd" "/c" command))
                     (t (list "/bin/sh" "-c" command))))
         (builder (java:jnew "java.lang.ProcessBuilder"
                             (java:jnew-array-from-list "java.lang.String" argv))))
    (java:jcall "redirectInput" builder (%java-redirect input :input))
    (java:jcall "redirectOutput" builder (%java-redirect output :output))
    (if (eq error-output :output)
        (java:jcall "redirectErrorStream" builder java:+true+)
        (java:jcall "redirectError" builder (%java-redirect error-output :output)))
    (when directory
      (java:jcall "directory" builder
                  (java:jnew "java.io.File" (uiop:native-namestring directory))))
    (let ((process (java:jcall "start" builder)))
      (flet ((pipe (spec class method)
               (when (eq spec :stream)
                 (make-instance class :java (java:jcall method process)))))
        (make-instance 'java-child
                       :process process
                       :stdin (pipe input 'java-output-stream "getOutputStream")
                       :stdout (pipe output 'java-input-stream "getInputStream")
                       :stderr (pipe error-output 'java-input-stream "getErrorStream"))))))

(defun %child-wait (child)
  "Wait until CHILD has exited. -> its exit code."
  (java:jcall "waitFor" (java-child-process child)))

(defun %child-alive-p (child)
  (java:jcall "isAlive" (java-child-process child)))

(defun %child-kill (child urgent)
  (java:jcall (if urgent "destroyForcibly" "destroy") (java-child-process child)))

(defun %child-pid (child)
  ;; Java 9 and later.
  (ignore-errors (java:jcall "pid" (java-child-process child))))

(defun %child-close-streams (child)
  (dolist (stream (list (%child-stdin child) (%child-stdout child) (%child-stderr child)))
    (when stream (close stream))))
