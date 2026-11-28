;;;; cl-failpoints.asd

(asdf:defsystem "cl-failpoints"
  :description "Named fault-injection points and systematic failure sweeps for Common Lisp."
  :version "0.0.1"
  :author "Claude (Opus 5.5, Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :license "MIT"
  :depends-on ("bordeaux-threads" "uiop")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "random")
               (:file "core")
               (:file "env")
               (:file "sweep")
               (:file "coverage"))
  :in-order-to ((asdf:test-op (asdf:test-op "cl-failpoints/tests"))))

(asdf:defsystem "cl-failpoints/tests"
  :description "Tests for cl-failpoints."
  :author "Claude (Opus 5.5, Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :license "MIT"
  :depends-on ("cl-failpoints" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "core")
               (:file "scope")
               (:file "env")
               (:file "sweep")
               (:file "coverage"))
  :perform (asdf:test-op (op c)
             (uiop:symbol-call :parachute :test :cl-failpoints/tests)))
