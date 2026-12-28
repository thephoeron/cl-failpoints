;;;; tests/suite.lisp -- the suites, the fixture, and the failpoint sites
;;;; and helpers the tests share.

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

(in-package #:cl-failpoints/tests)

;;; Run the tests with (asdf:test-system "cl-failpoints"), or
;;; (cl-falsify:run 'cl-failpoints/tests:all).
;;;
;;; Each test states a claim that a run could show to be false.  Tests of one
;;; fixed case run once.  Tests over drawn inputs run 150 trials and ask for a
;;; failure rate below 1/50 at 95% confidence ((trials-needed 1/50) is 149);
;;; the hostile-input test runs 300 for 1/100.  cl-falsify prints the seed of
;;; each run and of each failing trial, and replays a failure from its seed
;;; before it gives a verdict.  A pass corroborates a claim; it never proves
;;; it.
;;;
;;; No string in these files spans two lines, so the tests read the same
;;; whether a checkout has LF or CR LF line endings.

;;; Every test runs with no failpoint enabled, zero counts and the seed 0,
;;; and leaves no failpoint enabled after it.

(deffixture clean-failpoints (run)
  (unwind-protect
       (progn (failpoints:disable-all-failpoints)
              (failpoints:reset-failpoint-counts)
              (failpoints:seed-failpoints 0)
              (funcall run))
    (failpoints:disable-all-failpoints)))

(defsuite all :fixtures (clean-failpoints)
  :documentation "Every test of cl-failpoints.")
(defsuite api :parent all
  :documentation "The package, the system and the documentation.")
(defsuite core :parent all
  :documentation "Sites, actions, modifiers and the generator behind :PROBABILITY.")
(defsuite scope :parent all
  :documentation "WITH-FAILPOINTS scoping, and global state under threads.")
(defsuite env :parent all
  :documentation "Configuration strings and the environment variable.")
(defsuite sweep :parent all
  :documentation "Recording hits, and failure sweeps.")
(defsuite coverage :parent all
  :documentation "Error-path coverage.")

;;; Conditions the tests inject.

(define-condition disk-full (error)
  ((path :initarg :path :reader disk-full-path
         :documentation "The path that could not be written."))
  (:documentation "An error the tests inject, standing for a full disk."))

(define-condition notice (condition) ()
  (:documentation "A condition that is not an error, for the :SIGNAL action."))

;;; Failpoint sites.  The tests are compiled by ASDF, so each site registers
;;; when its compiled file loads.

(defvar *evaluated* 0
  "Counts the evaluations of WRITE-BLOCK's second context argument.")

(defun write-block (key)
  "A site with a docstring and two context arguments, the second of which
counts its evaluations."
  (failpoints:failpoint (test/write-block key (incf *evaluated*))
    "Writing one block."
    (list :wrote key)))

(defun plain-site ()
  "A site with no context arguments, returning :NORMAL."
  (failpoints:failpoint test/plain :normal))

(defun two-values ()
  "A site whose body returns two values."
  (failpoints:failpoint (test/two-values) (values 1 2)))

(defun keyed-site (key)
  "A site whose one context argument is KEY, returning (:NORMAL KEY)."
  (failpoints:failpoint (test/keyed key) (list :normal key)))

;;; Helpers

(defun run-n (n function)
  "Call FUNCTION N times; a list of :FIRED or :NORMAL, one per call."
  (loop repeat n collect (if (eq (funcall function) :normal) :normal :fired)))

(defun in-thread (function)
  "Run FUNCTION in a new thread and return its value."
  (bt:join-thread (bt:make-thread function :name "cl-failpoints test")))

(defun other-package ()
  "A second package for name clashes, made once and using no other."
  (or (find-package '#:cl-failpoints/tests-other)
      (make-package '#:cl-failpoints/tests-other :use '())))

(defun site-entry (name)
  "The plist FIND-FAILPOINT gives for NAME."
  (failpoints:find-failpoint name))

(defun hits-of (name)
  "The hit count of the site NAME."
  (getf (site-entry name) :hits))

(defun triggers-of (name)
  "The trigger count of the site NAME."
  (getf (site-entry name) :triggers))

;;; Generators

(defun maybe (generator)
  "NIL half the time, else a value of GENERATOR."
  (make-generator (lambda (prng)
                    (if (zerop (prng-below prng 2)) nil (draw generator prng)))
                  "NIL or a drawn value"))
