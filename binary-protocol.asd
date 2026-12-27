(defsystem "binary-protocol"
  :version "0.3.0"
  :description "Python-struct pack/unpack (stack-binary)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "float-features" "1.1.0.1"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "ieee")
               (:file "format")
               (:file "pack")
               (:file "integers"))
  :in-order-to ((test-op (test-op "binary-protocol/tests"))))

(defsystem "binary-protocol/tests"
  :depends-on ("binary-protocol" "float-features" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "format-test")
               (:file "pack-test")
               (:file "integers-test")
               (:file "ieee-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
