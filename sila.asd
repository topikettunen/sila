(defsystem "sila"
  :version "0.0.1"
  :author "Topi Kettunen <topi@topikettunen.com>"
  :license "Apache 2.0"
  :depends-on ("serapeum")
  :components ((:module "src"
                :components
                ((:file "package")
                 (:file "lexer")
                 (:file "parser")
                 (:file "codegen")
                 (:file "driver"))))
  :description "Sila programming language"
  :in-order-to ((test-op (test-op "sila/tests"))))

(defsystem "sila/tests"
  :author "Topi Kettunen <topi@topikettunen.com>"
  :license "Apache 2.0"
  :depends-on ("sila"
               "rove")
  :components ((:module "tests"
                :components
                ((:file "package")
                 (:file "compiler-tests")
                 (:file "codegen-x86-64-tests"))))
  :description "Test system for sila"
  :perform (test-op (op c) (symbol-call :rove :run c)))
