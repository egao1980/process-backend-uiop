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
