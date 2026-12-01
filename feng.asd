(defsystem "feng"
  :version "0.0.1"
  :author "Lihui Zhang"
  :license "MIT"
  :depends-on ("serapeum" "alexandria" "monsoon" "bordeaux-threads")
  :components ((:module "src"
                :components
                ((:file "main")
                 (:file "pst")
                 (:file "eval")
                 (:file "tt")
                 (:file "search"))))
  :description "A chess engine in Common Lisp"
  :build-operation "program-op"
  :build-pathname "feng"
  :entry-point "feng:main"
  :in-order-to ((test-op (test-op "feng/tests"))))

(defsystem "feng/tests"
  :author "Lihui Zhang"
  :license "MIT"
  :depends-on ("feng"
               "rove")
  :components ((:module "tests"
                :components
                ((:file "main"))))
  :description "Test system for feng"
  :perform (test-op (op c) (symbol-call :rove :run c)))
