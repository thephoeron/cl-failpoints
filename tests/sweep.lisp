;;;; tests/sweep.lisp — recording and failure sweeps against a small store.

(in-package #:cl-failpoints/tests)

;;; Fixture: a key/value store whose batch import is meant to be
;;; all-or-nothing. IMPORT-BATCH has a deliberate bug: it applies staged
;;; items to the live data one by one, so a failure part-way through the
;;; commit leaves a partial batch behind. Failures while staging are fine,
;;; because the cleanup clears the staging area.

(defstruct store
  (data (make-hash-table))
  (staging '())
  (locked nil))

(defvar *store* (make-store))

(defun reset-store () (setf *store* (make-store)))

(defun store-consistent-p (store)
  "Not locked, nothing staged, and the batch is all there or not at all."
  (and (not (store-locked store))
       (null (store-staging store))
       (member (hash-table-count (store-data store)) '(0 3))))

(defun check-store ()
  (assert (store-consistent-p *store*)))

(defparameter *batch* '((:a . 1) (:b . 2) (:c . 3)))

(defun stage-item (store item)
  (restart-case
      (fp:failpoint (fixture/stage (car item))
        (push item (store-staging store)))
    (skip-item () :report "Skip this item." nil)))

(defun import-batch (store items)
  "Buggy: commit is not atomic."
  (setf (store-locked store) t)
  (unwind-protect
       (progn
         (dolist (item items) (stage-item store item))
         (dolist (item (reverse (store-staging store)))
           (fp:failpoint (fixture/apply (car item))
             (setf (gethash (car item) (store-data store)) (cdr item))))
         (setf (store-staging store) '()))
    (setf (store-staging store) '()
          (store-locked store) nil)))

(defun import-batch-fixed (store items)
  "Applies to a copy, then swaps it in."
  (setf (store-locked store) t)
  (unwind-protect
       (let ((new (make-hash-table)))
         (dolist (item items) (stage-item store item))
         (dolist (item (reverse (store-staging store)))
           (fp:failpoint (fixture/apply (car item))
             (setf (gethash (car item) new) (cdr item))))
         (setf (store-data store) new))
    (setf (store-staging store) '()
          (store-locked store) nil)))

(defun run-import () (import-batch *store* *batch*))
(defun run-fixed-import () (import-batch-fixed *store* *batch*))

(defun sweep (thunk &rest keys)
  (apply #'fp:sweep-failpoints thunk :reset #'reset-store :check #'check-store keys))

(defun failing-indexes (report)
  (mapcar #'fp:sweep-run-index (fp:sweep-report-failures report)))

(define-test sweep
  :parent cl-failpoints/tests)

;;; Recording

(define-test record-hits
  :parent sweep
  (clean
    (reset-store)
    (multiple-value-bind (hits values) (fp:record-failpoint-hits #'run-import)
      (is equal '(fixture/stage fixture/stage fixture/stage
                  fixture/apply fixture/apply fixture/apply)
          (mapcar (lambda (h) (getf h :name)) hits))
      (is equal '((:a) (:b) (:c) (:a) (:b) (:c)) (mapcar (lambda (h) (getf h :args)) hits))
      ;; Only restarts set up by the code under test are listed.
      (is equal '(skip-item) (getf (first hits) :restarts))
      (is equal '() (getf (fourth hits) :restarts))
      (is equal '(nil) values))
    ;; Hits are counted on the sites, and nothing is left armed afterwards.
    (is = 3 (getf (fp:find-failpoint 'fixture/stage) :hits))
    (setf *evaluated* 0)
    (write-block 1)
    (is = 0 *evaluated*)))

(define-test record-with-configured-failpoint
  :parent sweep
  (clean
    (fp:with-failpoints ((test/plain '(:return :x)))
      (multiple-value-bind (hits values) (fp:record-failpoint-hits #'plain-site)
        (is = 1 (length hits))
        (is equal '(:x) values)))))

;;; Sweeps

(define-test sweep-finds-the-bug
  :parent sweep
  (clean
    (let ((report (sweep #'run-import)))
      (is = 6 (length (fp:sweep-report-hits report)))
      (is = 6 (length (fp:sweep-report-runs report)))
      (is eq :handled (fp:sweep-run-outcome (fp:sweep-report-baseline report)))
      (is eq :passed (fp:sweep-run-check (fp:sweep-report-baseline report)))
      ;; Failing the 2nd or 3rd apply leaves a partial batch behind.
      (is equal '(5 6) (failing-indexes report))
      (let ((run (find 5 (fp:sweep-report-runs report) :key #'fp:sweep-run-index)))
        (is eq 'fixture/apply (fp:sweep-run-name run))
        (is equal '(:b) (fp:sweep-run-args run))
        (true (fp:sweep-run-injected run))
        (is eq :escaped (fp:sweep-run-outcome run))
        (true (typep (fp:sweep-run-condition run) 'fp:injected-failure))
        (is = 5 (fp:injected-failure-index (fp:sweep-run-condition run)))
        (true (fp:sweep-run-check-condition run)))
      ;; Restarts visible at each injected hit are captured.
      (true (member 'skip-item (fp:sweep-run-restarts (first (fp:sweep-report-runs report)))))
      (is eq '() (remove-if #'fp:sweep-run-injected (fp:sweep-report-runs report))))))

(define-test sweep-passes-fixed-code
  :parent sweep
  (clean
    (is equal '() (failing-indexes (sweep #'run-fixed-import)))))

(define-test sweep-handled-failures
  :parent sweep
  (clean
    ;; The caller uses the SKIP-ITEM restart: staging failures are handled,
    ;; leaving a 2-item batch, which the invariant rejects.
    (let ((report (sweep (lambda ()
                           (handler-bind ((fp:injected-failure
                                            (lambda (c) (declare (ignore c))
                                              (let ((r (find-restart 'skip-item)))
                                                (when r (invoke-restart r))))))
                             (run-fixed-import))))))
      (is equal '(:handled :handled :handled :escaped :escaped :escaped)
          (mapcar #'fp:sweep-run-outcome (fp:sweep-report-runs report)))
      (is equal '(1 2 3) (failing-indexes report)))))

(define-test sweep-only-and-max-runs
  :parent sweep
  (clean
    (let ((report (sweep #'run-import :only '(fixture/apply))))
      (is = 3 (length (fp:sweep-report-runs report)))
      (is equal '(2 3) (failing-indexes report)))
    (is = 2 (length (fp:sweep-report-runs (sweep #'run-import :max-runs 2))))
    (is = 0 (length (fp:sweep-report-runs (sweep #'run-import :max-runs 0))))))

(define-test sweep-inject-action-and-function
  :parent sweep
  (clean
    ;; Skipping a hit's body instead of signalling: skipping a stage or an
    ;; apply silently loses one item, even in the fixed import.
    (let ((report (sweep #'run-fixed-import :inject '(:return nil))))
      (is equal '(1 2 3 4 5 6) (failing-indexes report))
      (true (every (lambda (r) (eq :handled (fp:sweep-run-outcome r)))
                   (fp:sweep-report-runs report))))
    (let ((seen '()))
      (sweep #'run-import :only '(fixture/stage)
                          :inject (lambda (name context) (push (list name context) seen) nil))
      (is equal '((fixture/stage (:a)) (fixture/stage (:b)) (fixture/stage (:c)))
          (reverse seen)))
    (fail (sweep #'run-import :inject '(:explode)) 'fp:invalid-failpoint-action)
    (fail (sweep #'run-import :max-runs -1))))

(defun branchy ()
  "Reaches TEST/RECOVERY only when TEST/PLAIN fails."
  (handler-case (plain-site)
    (fp:injected-failure () (fp:failpoint test/recovery :recovered))))

(define-test sweep-divergence
  :parent sweep
  (clean
    (let* ((report (fp:sweep-failpoints #'branchy))
           (run (first (fp:sweep-report-runs report))))
      (is = 1 (length (fp:sweep-report-runs report)))
      (is eq :handled (fp:sweep-run-outcome run))
      (is equal '(test/recovery) (fp:sweep-run-new-sites run))))
  (clean
    ;; The second run takes a shorter path, so its target hit never comes.
    (let* ((calls 0)
           (report (fp:sweep-failpoints
                    (lambda () (when (= (incf calls) 1) (plain-site)) (plain-site))
                    :inject '(:return :x)))
           (runs (fp:sweep-report-runs report)))
      (is = 2 (length runs))
      (true (fp:sweep-run-injected (first runs)))
      (false (fp:sweep-run-injected (second runs))))))

(define-test sweep-baseline-problems
  :parent sweep
  (clean
    ;; A baseline that escapes, or fails its check, is reported.
    (let ((report (fp:sweep-failpoints (lambda () (plain-site) (error "baseline broke")))))
      (is eq :escaped (fp:sweep-run-outcome (fp:sweep-report-baseline report))))
    (let ((report (fp:sweep-failpoints #'plain-site :check (lambda () (error "always")))))
      (is equal '(nil 1) (failing-indexes report)))))

(define-test sweep-report-printing
  :parent sweep
  (clean
    (let* ((report (sweep #'run-import))
           (text (with-output-to-string (s) (fp:print-sweep-report report s))))
      (true (search "6 injection runs over 6 hits at 2 sites; 2 check failures" text))
      (true (search "Baseline: handled, check passed." text))
      (true (search "SKIP-ITEM" text))
      (true (search "failed" text))
      (true (search "2 failures" (princ-to-string report))))))

(define-test sweep-leaves-nothing-armed
  :parent sweep
  (clean
    (sweep #'run-import)
    (is eq nil fp::*observer*)
    (is eq nil fp::*scoped*)
    (is equal '(:wrote 1) (write-block 1))))
