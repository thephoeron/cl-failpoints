;;;; tests/sweep.lisp -- recording hits and failure sweeps, against a small store.

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

(in-package #:cl-failpoints/tests)

;;; A key/value store whose batch import is meant to be all-or-nothing.
;;; IMPORT-BATCH has a deliberate bug: it applies staged items to the live
;;; data one by one, so a failure part-way through the commit leaves a
;;; partial batch behind.  Failures while staging are harmless, because the
;;; cleanup clears the staging area.  IMPORT-BATCH-FIXED applies to a copy.

(defstruct store
  "The store: its DATA, the items STAGING for a batch, and whether a batch
has it LOCKED."
  (data (make-hash-table))
  (staging '())
  (locked nil))

(defvar *store* (make-store)
  "The store the import functions work on.")

(defvar *batch* '((:a . 1) (:b . 2) (:c . 3))
  "The batch the import functions import.")

(defun reset-store ()
  "Start again with an empty store."
  (setf *store* (make-store)))

(defun store-consistent-p (store)
  "True when STORE is not locked, has nothing staged, and holds all of
*BATCH* or none of it."
  (and (not (store-locked store))
       (null (store-staging store))
       (member (hash-table-count (store-data store)) (list 0 (length *batch*)))
       t))

(defun check-store ()
  "Signal an error unless the store is consistent."
  (assert (store-consistent-p *store*)))

(defun stage-item (store item)
  "Stage ITEM, at a failpoint, offering the restart SKIP-ITEM."
  (restart-case
      (failpoints:failpoint (fixture/stage (car item))
        (push item (store-staging store)))
    (skip-item () :report "Skip this item." nil)))

(defun import-batch (store items)
  "Import ITEMS into STORE.  Not atomic: the commit applies items one by one."
  (setf (store-locked store) t)
  (unwind-protect
       (progn
         (dolist (item items) (stage-item store item))
         (dolist (item (reverse (store-staging store)))
           (failpoints:failpoint (fixture/apply (car item))
             (setf (gethash (car item) (store-data store)) (cdr item))))
         (setf (store-staging store) '()))
    (setf (store-staging store) '()
          (store-locked store) nil)))

(defun import-batch-fixed (store items)
  "Import ITEMS into STORE atomically: apply them to a copy, then swap it in."
  (setf (store-locked store) t)
  (unwind-protect
       (let ((new (make-hash-table)))
         (dolist (item items) (stage-item store item))
         (dolist (item (reverse (store-staging store)))
           (failpoints:failpoint (fixture/apply (car item))
             (setf (gethash (car item) new) (cdr item))))
         (setf (store-data store) new))
    (setf (store-staging store) '()
          (store-locked store) nil)))

(defun run-import () "Import *BATCH*, non-atomically." (import-batch *store* *batch*))
(defun run-fixed-import () "Import *BATCH* atomically." (import-batch-fixed *store* *batch*))

(defun sweep-store (thunk &rest keys)
  "Sweep THUNK, resetting and checking the store around each run."
  (apply #'failpoints:sweep-failpoints thunk :reset #'reset-store :check #'check-store keys))

(defun failing-indexes (report)
  "The indexes of REPORT's runs whose check failed, NIL for the baseline."
  (mapcar #'failpoints:sweep-run-index (failpoints:sweep-report-failures report)))

(defun batch-of (n)
  "A batch of N items with distinct keys."
  (loop for i below n collect (cons (intern (format nil "K~D" i) '#:keyword) i)))

;;; Recording

(deftest record-hits
    (:suite sweep :claim "RECORD-FAILPOINT-HITS returns each hit in order with its arguments and the code's own restarts, and the thunk's values, then leaves nothing armed")
  (reset-store)
  (multiple-value-bind (hits values) (failpoints:record-failpoint-hits #'run-import)
    (expect-equal '(fixture/stage fixture/stage fixture/stage fixture/apply fixture/apply fixture/apply)
                  (mapcar (lambda (h) (getf h :name)) hits))
    (expect-equal '((:a) (:b) (:c) (:a) (:b) (:c)) (mapcar (lambda (h) (getf h :args)) hits))
    (expect-equal '(skip-item) (getf (first hits) :restarts))
    (expect-equal '() (getf (fourth hits) :restarts))
    (expect-equal '(nil) values))
  (expect-equal 3 (hits-of 'fixture/stage))
  (setf *evaluated* 0)
  (write-block 1)
  (expect-equal 0 *evaluated*))

(deftest record-with-configured-failpoint
    (:suite sweep :claim "Recording still lets a configured failpoint fire")
  (failpoints:with-failpoints ((test/plain '(:return :x)))
    (multiple-value-bind (hits values) (failpoints:record-failpoint-hits #'plain-site)
      (expect-equal 1 (length hits))
      (expect-equal '(:x) values))))

;;; Sweeps

(deftest sweep-finds-the-bug
    (:suite sweep :claim "A sweep of the non-atomic import fails exactly the runs that fail the 2nd or 3rd apply, and records what happened in each")
  (let ((report (sweep-store #'run-import)))
    (expect-equal 6 (length (failpoints:sweep-report-hits report)))
    (expect-equal 6 (length (failpoints:sweep-report-runs report)))
    (let ((baseline (failpoints:sweep-report-baseline report)))
      (expect-equal :handled (failpoints:sweep-run-outcome baseline))
      (expect-equal :passed (failpoints:sweep-run-check baseline))
      (expect-equal nil (failpoints:sweep-run-index baseline)))
    (expect-equal '(5 6) (failing-indexes report))
    (let ((run (find 5 (failpoints:sweep-report-runs report) :key #'failpoints:sweep-run-index)))
      (expect-equal 'fixture/apply (failpoints:sweep-run-name run))
      (expect-equal '(:b) (failpoints:sweep-run-args run))
      (expect (failpoints:sweep-run-injected run))
      (expect-equal :escaped (failpoints:sweep-run-outcome run))
      (expect (typep (failpoints:sweep-run-condition run) 'failpoints:injected-failure))
      (expect-equal 5 (failpoints:injected-failure-index (failpoints:sweep-run-condition run)))
      (expect-equal 'fixture/apply (failpoints:injected-failure-name (failpoints:sweep-run-condition run)))
      (expect (search "hit 5 of the sweep" (princ-to-string (failpoints:sweep-run-condition run))))
      (expect-equal :failed (failpoints:sweep-run-check run))
      (expect (failpoints:sweep-run-check-condition run))
      (expect-equal '() (failpoints:sweep-run-new-sites run)))
    (expect (member 'skip-item (failpoints:sweep-run-restarts (first (failpoints:sweep-report-runs report)))))
    (expect-equal '() (remove-if #'failpoints:sweep-run-injected (failpoints:sweep-report-runs report)))))

(deftest sweeps-of-any-batch
    (:suite sweep :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "For a batch of N items a sweep makes 2N runs; the non-atomic import fails runs N+2 to 2N, and the atomic one none")
  (with-factors ((n (integers 1 7)))
    (let ((*batch* (batch-of n)))
      (let ((report (sweep-store #'run-import)))
        (expect-equal (* 2 n) (length (failpoints:sweep-report-runs report)))
        (expect-equal (loop for i from (+ n 2) to (* 2 n) collect i) (failing-indexes report)))
      (expect-equal '() (failing-indexes (sweep-store #'run-fixed-import))))))

(deftest sweep-handled-failures
    (:suite sweep :claim "When the caller handles injected failures with SKIP-ITEM, staging runs end :HANDLED and leave a short batch, which the check rejects")
  (let ((report (sweep-store (lambda ()
                               (handler-bind ((failpoints:injected-failure
                                                (lambda (c) (declare (ignore c))
                                                  (let ((r (find-restart 'skip-item)))
                                                    (when r (invoke-restart r))))))
                                 (run-fixed-import))))))
    (expect-equal '(:handled :handled :handled :escaped :escaped :escaped)
                  (mapcar #'failpoints:sweep-run-outcome (failpoints:sweep-report-runs report)))
    (expect-equal '(1 2 3) (failing-indexes report))))

(deftest sweep-only-and-max-runs
    (:suite sweep :claim ":ONLY limits the hits counted and failed; :MAX-RUNS caps the runs; a negative :MAX-RUNS is refused")
  (let ((report (sweep-store #'run-import :only '(fixture/apply))))
    (expect-equal 3 (length (failpoints:sweep-report-runs report)))
    (expect-equal '(2 3) (failing-indexes report)))
  (expect-equal 2 (length (failpoints:sweep-report-runs (sweep-store #'run-import :max-runs 2))))
  (expect-equal 0 (length (failpoints:sweep-report-runs (sweep-store #'run-import :max-runs 0))))
  (expect-signals error (sweep-store #'run-import :max-runs -1)))

(deftest sweep-inject-action-and-function
    (:suite sweep :claim ":INJECT may be an action or a function of the name and context; a malformed action is refused")
  (let ((report (sweep-store #'run-fixed-import :inject '(:return nil))))
    (expect-equal '(1 2 3 4 5 6) (failing-indexes report))
    (expect (every (lambda (r) (eq :handled (failpoints:sweep-run-outcome r)))
                   (failpoints:sweep-report-runs report))))
  (let ((seen '()))
    (sweep-store #'run-import :only '(fixture/stage)
                              :inject (lambda (name context) (push (list name context) seen) nil))
    (expect-equal '((fixture/stage (:a)) (fixture/stage (:b)) (fixture/stage (:c))) (reverse seen)))
  (expect-signals failpoints:invalid-failpoint-action (sweep-store #'run-import :inject '(:explode))))

(defun branchy ()
  "Reaches TEST/RECOVERY only when TEST/PLAIN fails."
  (handler-case (plain-site)
    (failpoints:injected-failure () (failpoints:failpoint test/recovery :recovered))))

(deftest sweep-divergence
    (:suite sweep :claim "A run that reaches a site the baseline never hit lists it in NEW-SITES; a run whose target hit never comes is not INJECTED")
  (let* ((report (failpoints:sweep-failpoints #'branchy))
         (run (first (failpoints:sweep-report-runs report))))
    (expect-equal 1 (length (failpoints:sweep-report-runs report)))
    (expect-equal :handled (failpoints:sweep-run-outcome run))
    (expect-equal '(test/recovery) (failpoints:sweep-run-new-sites run)))
  (let* ((calls 0)
         (report (failpoints:sweep-failpoints
                  (lambda () (when (= (incf calls) 1) (plain-site)) (plain-site))
                  :inject '(:return :x)))
         (runs (failpoints:sweep-report-runs report)))
    (expect-equal 2 (length runs))
    (expect (failpoints:sweep-run-injected (first runs)))
    (expect (not (failpoints:sweep-run-injected (second runs))))))

(deftest sweep-baseline-problems
    (:suite sweep :claim "A baseline that escapes, or fails its check, is reported, and counts among the failures first")
  (let ((report (failpoints:sweep-failpoints (lambda () (plain-site) (error "baseline broke")))))
    (expect-equal :escaped (failpoints:sweep-run-outcome (failpoints:sweep-report-baseline report)))
    (expect (search "baseline broke" (princ-to-string (failpoints:sweep-run-condition
                                                       (failpoints:sweep-report-baseline report))))))
  (let ((report (failpoints:sweep-failpoints #'plain-site :check (lambda () (error "always")))))
    (expect-equal '(nil 1) (failing-indexes report))))

(deftest sweep-report-printing
    (:suite sweep :claim "PRINT-SWEEP-REPORT prints the summary, the baseline and one line per run; the report prints its counts")
  (let* ((report (sweep-store #'run-import))
         (text (with-output-to-string (s) (failpoints:print-sweep-report report s))))
    (expect (search "6 injection runs over 6 hits at 2 sites; 2 check failures" text))
    (expect (search "Baseline: handled, check passed." text))
    (expect (search "SKIP-ITEM" text))
    (expect (search "check: " text))
    (expect (search "6 runs, 2 failures" (princ-to-string report))))
  (let* ((report (failpoints:sweep-failpoints #'branchy))
         (text (with-output-to-string (s) (failpoints:print-sweep-report report s))))
    (expect (search "NEW SITES: " text))
    (expect (search "TEST/RECOVERY" text :start2 (search "NEW SITES: " text))))
  (let* ((calls 0)
         (report (failpoints:sweep-failpoints
                  (lambda () (when (= (incf calls) 1) (plain-site)) (plain-site))
                  :inject '(:return :x))))
    (expect (search "not-reached" (with-output-to-string (s)
                                    (failpoints:print-sweep-report report s)))))
  (expect (search "0 injection runs over 0 hits at 0 sites"
                  (with-output-to-string (s)
                    (failpoints:print-sweep-report (failpoints:sweep-failpoints (constantly nil)) s)))))

(deftest sweep-leaves-nothing-armed
    (:suite sweep :claim "After a sweep no observer or scope is left, and sites run unarmed again")
  (sweep-store #'run-import)
  (expect-equal nil cl-failpoints::*observer*)
  (expect-equal nil cl-failpoints::*scoped*)
  (expect-equal '(:wrote 1) (write-block 1)))

(defun under-anonymous-restart ()
  "Hits TEST/PLAIN with an anonymous restart and the restart NAMED-ONE visible."
  (restart-case
      (restart-case (plain-site)
        (nil () :report "An anonymous restart." nil))
    (named-one () nil)))

(deftest recorded-restarts-are-named
    (:suite sweep :claim "The restarts recorded at a hit leave out anonymous restarts and the caller's own")
  (with-simple-restart (callers-restart "The caller's own.")
    (let ((hits (failpoints:record-failpoint-hits #'under-anonymous-restart)))
      (expect-equal '(named-one) (getf (first hits) :restarts)))))
