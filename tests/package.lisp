;;;; tests/package.lisp

(defpackage #:cl-failpoints/tests
  (:use #:cl #:parachute)
  (:local-nicknames (#:fp #:cl-failpoints)))

(in-package #:cl-failpoints/tests)

(define-test cl-failpoints/tests)

(define-test dependencies-load
  :parent cl-failpoints/tests
  (true (find-package '#:bordeaux-threads))
  (true (find-package '#:uiop))
  (true (find-package '#:cl-failpoints))
  (is eq (find-package '#:cl-failpoints) (find-package '#:failpoints)))

(define-test threads-available
  :parent cl-failpoints/tests
  ;; Step 3 relies on a lock and, for the per-thread tests, real threads.
  (true (bt:make-lock "cl-failpoints test lock"))
  (true bt:*supports-threads-p*))
