(in-package #:process-backend-uiop/tests)

;;; Default text encoding = the locale's (#63, process-protocol 0.17.0)

(defparameter *euc-jp-a* '(164 162)
  "あ in EUC-JP.")

(defun octal-escapes (bytes)
  (format nil "~{\\~3,'0o~}" bytes))

(deftest locale-encoding-decodes-output
  (with-programs ("printf")
    (locale-protocol:with-locale-parameters (:encoding :euc-jp)
      (multiple-value-bind (code out)
          (process-protocol:run (list "printf" (octal-escapes *euc-jp-a*)) :output :string)
        (ok (zerop code))
        (ok (equal "あ" out))))))

(deftest locale-encoding-encodes-input
  (with-programs ("cat")
    (locale-protocol:with-locale-parameters (:encoding :euc-jp)
      (multiple-value-bind (code out)
          (process-protocol:run '("cat") :input "あ" :output :octets)
        (ok (zerop code))
        (ok (equalp (apply #'octets *euc-jp-a*) out))))))

(deftest explicit-external-format-wins
  (with-programs ("cat")
    (locale-protocol:with-locale-parameters (:encoding :euc-jp)
      (multiple-value-bind (code out)
          (process-protocol:run '("cat") :input "あ" :output :string :external-format :utf-8)
        (ok (zerop code))
        (ok (equal "あ" out))))))

(deftest locale-encoding-launch-streams
  (with-programs ("printf")
    (locale-protocol:with-locale-parameters (:encoding :euc-jp)
      (let ((handle (process-protocol:launch
                     (list "printf" (format nil "~a\\n" (octal-escapes *euc-jp-a*)))
                     :output :stream)))
        (unwind-protect
             (ok (equal "あ" (read-line (process-protocol:process-stdout handle))))
          (process-protocol:process-wait handle))))))

(deftest locale-encoding-unknown-is-process-error
  (with-programs ("cat")
    (locale-protocol:with-locale-parameters (:encoding :no-such-encoding)
      (ok (signals (process-protocol:run '("cat") :input "x" :output :string)
                   'process-protocol:process-error))
      (ok (signals (process-protocol:launch '("cat"))
                   'process-protocol:process-error)))
    (locale-protocol:with-locale-parameters (:encoding "euc-jp")
      (ok (signals (process-protocol:run '("cat") :input "x" :output :string)
                   'process-protocol:process-error)))))

(deftest locale-encoding-not-read-for-octets
  (with-programs ("cat")
    (locale-protocol:with-locale-parameters (:encoding :no-such-encoding)
      (multiple-value-bind (code out)
          (process-protocol:run '("cat") :input (octets 1 2 255) :output :octets)
        (ok (zerop code))
        (ok (equalp (octets 1 2 255) out))))))

;;; Launch pipes in encodings the Lisp lacks (#65, encoding-protocol 0.21.0)

(defparameter *gb18030-zhongwen* '(214 208 206 196)
  "中文 in GB18030.")

(defparameter *big5-zhongwen* '(164 164 164 229)
  "中文 in Big5.")

(deftest locale-gb18030-launch-stdout
  (with-programs ("printf")
    (locale-protocol:with-locale-parameters (:encoding :gb18030)
      (let ((handle (process-protocol:launch
                     (list "printf" (format nil "~a\\n" (octal-escapes *gb18030-zhongwen*)))
                     :output :stream)))
        (unwind-protect
             (ok (equal "中文" (read-line (process-protocol:process-stdout handle))))
          (process-protocol:process-wait handle))))))

(deftest locale-big5-launch-stdin-and-stdout
  (with-programs ("cat")
    (locale-protocol:with-locale-parameters (:encoding :big5)
      (let ((handle (process-protocol:launch '("cat"))))
        (unwind-protect
             (let ((in (process-protocol:process-stdin handle)))
               (write-line "中文" in)
               (close in)
               (ok (equal "中文" (read-line (process-protocol:process-stdout handle))))
               (ok (eq :eof (read-line (process-protocol:process-stdout handle) nil :eof))))
          (process-protocol:process-wait handle))))))

(deftest launch-line-ends-ignore-the-locale
  ;; #69: under a CR LF locale (Windows) the pipes still translate nothing.
  (with-programs ("printf")
    (locale-protocol:with-locale-parameters (:encoding :gb18030 :line-end :crlf)
      (let ((handle (process-protocol:launch '("printf" "a\\r\\n") :output :stream)))
        (unwind-protect
             (ok (equal (format nil "a~C" #\Return)
                        (read-line (process-protocol:process-stdout handle))))
          (process-protocol:process-wait handle))))))

(deftest explicit-gb18030-launch-stderr
  (with-programs ("sh")
    (let ((handle (process-protocol:launch
                   (list "sh" "-c" (format nil "printf '~a\\n' >&2" (octal-escapes *gb18030-zhongwen*)))
                   :output nil :error-output :stream :external-format :gb18030)))
      (unwind-protect
           (ok (equal "中文" (read-line (process-protocol:process-stderr handle))))
        (process-protocol:process-wait handle)))))

(deftest launch-octets-ignore-external-format
  (with-programs ("printf")
    (let ((handle (process-protocol:launch
                   (list "printf" (octal-escapes *big5-zhongwen*))
                   :output :stream :element-type '(unsigned-byte 8) :external-format :big5)))
      (unwind-protect
           (let ((out (process-protocol:process-stdout handle)))
             (ok (equal *big5-zhongwen* (loop for b = (read-byte out nil) while b collect b))))
        (process-protocol:process-wait handle)))))

(deftest launch-unusable-external-format-is-process-error
  (with-programs ("cat")
    (ok (signals (process-protocol:launch '("cat") :external-format :no-such-encoding)
                 'process-protocol:process-error))
    (ok (signals (process-protocol:launch '("cat") :external-format :base64)
                 'process-protocol:process-error))))
