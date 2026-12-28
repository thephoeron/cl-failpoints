;;;; .github/ci/run-tests.lisp

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

;;;; Load cl-failpoints and its tests from this checkout through Quicklisp
;;;; and run them.  Print CL-FAILPOINTS-TESTS-PASSED and exit with 0 only
;;;; when they pass, and exit with 1 otherwise.  The workflow looks for the
;;;; line as well as the exit code, because on ECL an internal error can end
;;;; the run with exit code 0.
;;;;
;;;; This first version runs the suite as it stood before the move to
;;;; cl-falsify, with Parachute, to record what passed on each Lisp before
;;;; any change.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(format t "~&IMPLEMENTATION: ~A ~A~%"
        (lisp-implementation-type) (lisp-implementation-version))

(push (uiop:getcwd) asdf:*central-registry*)

(handler-case
    (progn
      (ql:quickload '("cl-failpoints" "parachute"))
      (asdf:load-system "cl-failpoints/tests")
      (format t "~&TEST-FRAMEWORK: Parachute ~A~%"
              (asdf:component-version (asdf:find-system "parachute")))
      (let ((report (uiop:symbol-call :parachute :test :cl-failpoints/tests)))
        (if (eq (uiop:symbol-call :parachute :status report) :passed)
            (progn (format t "~&CL-FAILPOINTS-TESTS-PASSED~%")
                   (finish-output)
                   (uiop:quit 0))
            (progn (format *error-output* "~&Some tests failed.~%")
                   (finish-output *error-output*)
                   (uiop:quit 1)))))
  (serious-condition (condition)
    (format *error-output* "~&Test run failed: ~S: ~A~%" (type-of condition) condition)
    (finish-output *error-output*)
    (uiop:quit 1)))
