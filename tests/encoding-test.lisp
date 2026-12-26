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

;;; :REPLACEMENT in :EXTERNAL-FORMAT (#71)

(defun replacing (encoding replacement)
  (list encoding :replacement replacement))

(deftest launch-replacement-stdout
  (with-programs ("printf")
    (flet ((lines (replacement reader)
             (let ((handle (process-protocol:launch
                            '("printf" "a\\377bcdef\\nx\\377")
                            :external-format (replacing :utf-8 replacement))))
               (unwind-protect (funcall reader (process-protocol:process-stdout handle))
                 (process-protocol:process-wait handle))))
           (replaced (control)
             (substitute (code-char #xFFFD) #\_ control)))
      (testing "read-line, then a last line without a newline"
        (ok (equal (list (replaced "a_bcdef") nil (replaced "x_") t :eof)
                   (lines (code-char #xFFFD)
                          (lambda (s)
                            (append (multiple-value-list (read-line s))
                                    (multiple-value-list (read-line s))
                                    (list (read-line s nil :eof))))))))
      (testing "read-char, peek-char, unread-char"
        (ok (equal '(#\a #\? #\? #\? #\b)
                   (lines #\?
                          (lambda (s)
                            (list (read-char s) (peek-char nil s)
                                  (let ((char (read-char s))) (unread-char char s) char)
                                  (read-char s) (read-char s)))))))
      (testing "read-sequence"
        (ok (equal (format nil "a?bcdef~%x?")
                   (lines #\?
                          (lambda (s)
                            (let ((buffer (make-string 20)))
                              (subseq buffer 0 (read-sequence buffer s))))))))
      (testing "NIL drops the bad byte"
        (ok (equal "abcdef" (lines nil #'read-line)))))))

(deftest launch-replacement-stderr-multibyte
  (with-programs ("sh")
    (let ((handle (process-protocol:launch
                   (list "sh" "-c" "printf 'a\\201 b\\n' >&2")
                   :output nil :error-output :stream
                   :external-format (replacing :shift_jis #\?))))
      (unwind-protect
           (ok (equal "a? b" (read-line (process-protocol:process-stderr handle))))
        (process-protocol:process-wait handle)))))

(deftest launch-replacement-stdin
  (with-programs ("cat")
    (flet ((echo (replacement text)
             (let ((handle (process-protocol:launch
                            '("cat") :external-format (replacing :iso-8859-1 replacement))))
               (unwind-protect
                    (let ((in (process-protocol:process-stdin handle)))
                      (write-line text in)
                      (write-char (char text 0) in)
                      (close in)
                      (let ((out (process-protocol:process-stdout handle)))
                        (list (read-line out) (read-line out nil :eof))))
                 (process-protocol:process-kill handle :force t)
                 (process-protocol:process-wait handle)))))
      (ok (equal '("?a?" "?") (echo #\? "中a文")))
      (ok (equal '("a" :eof) (echo nil "中a文")))
      (testing "a replacement the encoding cannot hold: writing stays strict"
        (ok (signals (echo (code-char #xFFFD) "中")
                     'encoding-protocol:encoding-transcode-error))))))

(deftest run-replacement
  (with-programs ("printf")
    (flet ((out (format &rest options)
             (nth-value 1 (apply #'process-protocol:run '("printf" "a\\377bcdef")
                                 :output :string :external-format format options))))
      (ok (equal "a?bcdef" (out (replacing :utf-8 #\?))))
      (ok (equal "abcdef" (out (replacing :utf-8 nil))))
      (ok (equal "a?b" (out (replacing :utf-8 #\?) :output-limit 3)))
      (ok (signals (out '(:utf-8)) 'process-protocol:process-error)))))

(deftest external-format-option-refused
  (with-programs ("cat")
    (dolist (format '((:utf-8 :newline :crlf) (:utf-8 :replacement) (:utf-8 :replacement "??")))
      (ok (signals (process-protocol:launch '("cat") :external-format format)
                   'process-protocol:process-error))
      (ok (signals (process-protocol:run '("cat") :input "a" :output :string :external-format format)
                   'process-protocol:process-error)))))
