;;;; src/random.lisp — a small seedable PRNG.
;;;;
;;;; Standard CL has no portable way to seed a RANDOM-STATE from an integer,
;;;; so probabilistic failpoints use SplitMix64 instead. The same seed gives
;;;; the same sequence on every implementation, so a failing run can be
;;;; replayed.

(in-package #:cl-failpoints)

(defvar *lock* (bt:make-recursive-lock "cl-failpoints")
  "Guards all mutable global state: the site registry, the global
configuration table, every counter, and the PRNG state.")

(defvar *failpoint-seed* 0
  "Default seed used by SEED-FAILPOINTS, and at load time.")

(defvar *prng-state* 0
  "Current SplitMix64 state, a 64-bit unsigned integer.")

(defun seed-failpoints (&optional (seed *failpoint-seed*))
  "Reset the generator behind :PROBABILITY to SEED (an integer). Returns SEED."
  (check-type seed integer)
  (bt:with-recursive-lock-held (*lock*)
    (setf *prng-state* (ldb (byte 64 0) seed)))
  seed)

(declaim (inline %u64))
(defun %u64 (x)
  "The low 64 bits of the integer X."
  (ldb (byte 64 0) x))

(defun %next-u64 ()
  "Next 64-bit output of SplitMix64. Call with *LOCK* held."
  (let ((z (setf *prng-state* (%u64 (+ *prng-state* #x9E3779B97F4A7C15)))))
    (setf z (%u64 (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9)))
    (setf z (%u64 (* (logxor z (ash z -27)) #x94D049BB133111EB)))
    (logxor z (ash z -31))))

(defun %random-unit ()
  "A double-float uniformly distributed in [0, 1). Call with *LOCK* held."
  (/ (float (ash (%next-u64) -11) 1d0) #.(float (expt 2 53) 1d0)))

(seed-failpoints)
