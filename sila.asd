(defsystem "sila"
  :version "0.0.1"
  :author "Topi Kettunen <topi@topikettunen.com>"
  :license "Apache 2.0"
  :depends-on ("alexandria")
  :components ((:module "src"
                :components
                ((:file "package"))))
  :description "Sila programming language"
  :in-order-to ((test-op (test-op "sila/tests"))))

(defsystem "sila/tests"
  :author "Topi Kettunen <topi@topikettunen.com>"
  :license "Apache 2.0"
  :depends-on ("sila"
               "rove")
  :components ((:module "tests"
                :components
                ((:file "package"))))
  :description "Test system for sila"
  :perform (test-op (op c) (symbol-call :rove :run c)))
