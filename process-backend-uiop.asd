(defsystem "process-backend-uiop"
  :version "0.10.0"
  :description "UIOP backend for process-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "process-protocol" "0.18.0")
               (:version "encoding-protocol" "0.26.0") "encoding-protocol/text-stream" (:version "concurrency-protocol" "0.2.0") (:version "buffer-protocol/octets" "0.7.0") "trivial-gray-streams")

  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "handle")
               (:file "sbcl-unix" :if-feature (:and :sbcl (:not (:or :win32 :windows))))
               (:file "miser-unix" :if-feature (:and :miser (:not (:or :win32 :windows))))
               (:file "unix-group" :if-feature (:and (:or :sbcl :miser) (:not (:or :win32 :windows))))
               (:file "sbcl-windows" :if-feature (:and :sbcl (:or :win32 :windows)))
               (:file "child")
               (:file "abcl" :if-feature :abcl)
               (:file "portable")
               (:file "backend"))
  :in-order-to ((test-op (test-op "process-backend-uiop/tests"))))

(defsystem "process-backend-uiop/tests"
  :depends-on ("process-backend-uiop" (:version "process-protocol" "0.18.0")
               (:version "locale-protocol" "0.2.0")
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test")
               (:file "tree-test")
               (:file "signal-test")
               (:file "inherit-test")
               (:file "directory-test")
               (:file "encoding-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
