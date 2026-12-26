(in-package #:process-backend-uiop)

;;; Text streams that replace what does not transcode (#71)
;;;
;;; ENCODING-PROTOCOL:MAKE-TEXT-STREAM has no :REPLACEMENT. These streams pass
;;; every operation to a text stream and answer its transcode errors with its
;;; own restarts: USE-VALUE the replacement, or CONTINUE (drop) for NIL.

(defclass replacing-stream (trivial-gray-streams:trivial-gray-stream-mixin)
  ((text :initarg :text :reader replacing-stream-text)
   (replacement :initarg :replacement :reader replacing-stream-replacement
                :documentation "A character, or NIL to drop bad units.")))

(defclass replacing-input-stream
    (replacing-stream trivial-gray-streams:fundamental-character-input-stream)
  ())

(defclass replacing-output-stream
    (replacing-stream trivial-gray-streams:fundamental-character-output-stream)
  ())

(defun %make-replacing-stream (text direction replacement)
  "A stream over the text stream TEXT, used in DIRECTION (:INPUT, :OUTPUT), that
replaces instead of signalling. TEXT itself for output in an encoding that
cannot hold REPLACEMENT: writing stays strict then."
  (cond ((eq direction :input)
         (make-instance 'replacing-input-stream :text text :replacement replacement))
        ((or (null replacement)
             (%encodable-p replacement (encoding-protocol:text-stream-encoding text)))
         (make-instance 'replacing-output-stream :text text :replacement replacement))
        (t text)))

(defun %encodable-p (char encoding)
  (handler-case (encoding-protocol:encode-to-octets (string char) :encoding encoding)
    (encoding-protocol:encoding-transcode-error () nil)))

(defmacro with-replacement ((text stream) &body body)
  "Run BODY with TEXT bound to STREAM's text stream, replacing what does not transcode."
  (let ((replacement (gensym "REPLACEMENT")))
    `(let ((,text (replacing-stream-text ,stream))
           (,replacement (replacing-stream-replacement ,stream)))
       (handler-bind ((encoding-protocol:encoding-transcode-error
                        (lambda (c)
                          (if ,replacement (use-value ,replacement c) (continue c)))))
         ,@body))))

(defmethod stream-element-type ((stream replacing-stream))
  (stream-element-type (replacing-stream-text stream)))

(defmethod close ((stream replacing-stream) &key abort)
  (when (open-stream-p stream)
    (unwind-protect (with-replacement (text stream) (close text :abort abort))
      (call-next-method))
    t))

;;; Input

(defmethod trivial-gray-streams:stream-read-char ((stream replacing-input-stream))
  (with-replacement (text stream) (trivial-gray-streams:stream-read-char text)))

(defmethod trivial-gray-streams:stream-unread-char ((stream replacing-input-stream) char)
  (trivial-gray-streams:stream-unread-char (replacing-stream-text stream) char))

(defmethod trivial-gray-streams:stream-read-char-no-hang ((stream replacing-input-stream))
  (with-replacement (text stream) (trivial-gray-streams:stream-read-char-no-hang text)))

(defmethod trivial-gray-streams:stream-listen ((stream replacing-input-stream))
  (trivial-gray-streams:stream-listen (replacing-stream-text stream)))

(defmethod trivial-gray-streams:stream-clear-input ((stream replacing-input-stream))
  (trivial-gray-streams:stream-clear-input (replacing-stream-text stream)))

(defmethod trivial-gray-streams:stream-read-byte ((stream replacing-input-stream))
  (trivial-gray-streams:stream-read-byte (replacing-stream-text stream)))

(defmethod trivial-gray-streams:stream-read-sequence
    ((stream replacing-input-stream) sequence start end &key)
  (with-replacement (text stream)
    (trivial-gray-streams:stream-read-sequence text sequence start end)))

;;; Output

(defmethod trivial-gray-streams:stream-write-char ((stream replacing-output-stream) char)
  (with-replacement (text stream) (trivial-gray-streams:stream-write-char text char)))

(defmethod trivial-gray-streams:stream-write-string
    ((stream replacing-output-stream) string &optional (start 0) end)
  (with-replacement (text stream)
    (trivial-gray-streams:stream-write-string text string start end)))

(defmethod trivial-gray-streams:stream-write-byte ((stream replacing-output-stream) byte)
  (trivial-gray-streams:stream-write-byte (replacing-stream-text stream) byte))

(defmethod trivial-gray-streams:stream-write-sequence
    ((stream replacing-output-stream) sequence start end &key)
  (with-replacement (text stream)
    (trivial-gray-streams:stream-write-sequence text sequence start end)))

(defmethod trivial-gray-streams:stream-line-column ((stream replacing-output-stream))
  (trivial-gray-streams:stream-line-column (replacing-stream-text stream)))

(defmethod trivial-gray-streams:stream-finish-output ((stream replacing-output-stream))
  (with-replacement (text stream) (finish-output text)))

(defmethod trivial-gray-streams:stream-force-output ((stream replacing-output-stream))
  (with-replacement (text stream) (force-output text)))

(defmethod trivial-gray-streams:stream-clear-output ((stream replacing-output-stream))
  (clear-output (replacing-stream-text stream)))
