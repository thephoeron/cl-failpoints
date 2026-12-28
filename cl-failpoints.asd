;;;; cl-failpoints.asd

(asdf:defsystem "cl-failpoints"
  :description "Named fault-injection points and systematic failure sweeps for Common Lisp."
  :version "0.0.1"
  :author "Claude (Opus 5.5, Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :license "MIT"
  :homepage "https://github.com/thephoeron/cl-failpoints"
  :bug-tracker "https://github.com/thephoeron/cl-failpoints/issues"
  :source-control (:git "https://github.com/thephoeron/cl-failpoints.git")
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
  :description "The cl-falsify test suite for cl-failpoints."
  :author "Claude (Opus 5.5, Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :license "MIT"
  ;; cl-falsify is in Quicklisp from its 2026-12-26 dist.
  :depends-on ("cl-failpoints" "cl-falsify" "bordeaux-threads" "uiop")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "api")
               (:file "core")
               (:file "scope")
               (:file "env")
               (:file "sweep")
               (:file "coverage"))
  :perform (asdf:test-op (op c)
             (uiop:symbol-call '#:cl-falsify '#:test-system "CL-FAILPOINTS/TESTS:ALL")))
