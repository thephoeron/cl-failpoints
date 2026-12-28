;;;; tests/package.lisp

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

;;; The test package uses cl-falsify, and reaches cl-failpoints through its
;;; global nickname FAILPOINTS rather than a package-local nickname, which
;;; CMUCL 21f lacks.

(defpackage #:cl-failpoints/tests
  (:use #:cl #:cl-falsify)
  (:export #:all))
