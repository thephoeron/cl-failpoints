;;;; tests/tools/coverage.lisp

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

;;;; Branch coverage of cl-failpoints under its cl-falsify suite, on SBCL
;;;; with sb-cover.  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/coverage.lisp
;;;; writes an HTML report to ./coverage/ and prints the totals.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(require :sb-cover)
(push (uiop:getcwd) asdf:*central-registry*)
;; The dependencies are loaded first, so that only the library is compiled
;; with coverage instrumentation.
(ql:quickload '("cl-falsify" "bordeaux-threads" "uiop") :silent t)
(declaim (optimize sb-cover:store-coverage-data))
(asdf:load-system "cl-failpoints" :force '("cl-failpoints"))
(declaim (optimize (sb-cover:store-coverage-data 0)))
;; The tests are compiled afresh, so that the FAILPOINT macro's expander
;; is counted for every site they define.
(asdf:load-system "cl-failpoints/tests" :force '("cl-failpoints/tests"))
(cl-falsify:run 'cl-failpoints/tests:all)
(sb-cover:report (merge-pathnames "coverage/" (uiop:getcwd)))
(uiop:quit 0)
