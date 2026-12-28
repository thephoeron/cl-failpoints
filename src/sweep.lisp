;;;; src/sweep.lisp — recording failpoint hits, and failure sweeps.
;;;;
;;;; A sweep runs a thunk once to record the ordered failpoint hits it makes,
;;;; then once more per recorded hit, failing only that hit, and checks an
;;;; invariant after every run. This generalises SQLite's "fail the Nth
;;;; allocation" loop to named sites and conditions.
;;;;
;;;; Recording and sweeps observe the current thread only.

(in-package #:cl-failpoints)

(define-condition injected-failure (error)
  ((name :initarg :name :reader injected-failure-name)
   (index :initarg :index :initform nil :reader injected-failure-index))
  (:report (lambda (c s)
             (format s "Injected failure at failpoint ~S~@[ (hit ~D of the sweep)~]."
                     (injected-failure-name c) (injected-failure-index c))))
  (:documentation "The error a sweep signals at each injected hit by default."))

(loop for (reader documentation)
        in '((injected-failure-name "The name of the failpoint where the failure was injected.")
             (injected-failure-index
              "The number, counted from 1, of the hit the sweep failed, or NIL."))
      do (setf (documentation reader 'function) documentation))

(defvar *outer-restarts* '()
  "Restarts that were already visible when recording or a sweep began. They
belong to the caller, not the code under test, so they are not reported.")

(defun %restart-names ()
  "Names of the restarts visible here but not in *OUTER-RESTARTS*,
innermost first, without NILs or duplicates."
  (remove-duplicates
   (loop for restart in (compute-restarts)
         unless (or (member restart *outer-restarts* :test #'eq)
                    (null (restart-name restart)))
           collect (restart-name restart))
   :from-end t))

(defun %hit-record (name args)
  "A plist recording one hit at the failpoint NAME: its context ARGS and the
names of the restarts visible there."
  (list :name name :args (copy-list args) :restarts (%restart-names)))

;;; Recording

(defun record-failpoint-hits (thunk)
  "Call THUNK, recording every failpoint hit it makes in this thread. Returns
two values: a list of plists (:NAME :ARGS :RESTARTS), one per hit in order,
and a list of THUNK's values. :RESTARTS names the restarts visible at the
hit, leaving out those already visible when RECORD-FAILPOINT-HITS was
called. Configured failpoints still fire as usual."
  (let ((hits '())
        (*outer-restarts* (compute-restarts)))
    (let ((values (%observing ((lambda (name args)
                                 (push (%hit-record name args) hits)
                                 nil))
                    (multiple-value-list (funcall thunk)))))
      (values (nreverse hits) values))))

;;; Reports

(defstruct (sweep-run (:constructor %make-sweep-run))
  "One run of a sweep. INDEX is NIL for the baseline run."
  (index nil)
  (name nil)                 ; site whose hit was failed
  (args '())                 ; its context arguments in the baseline
  (restarts '())             ; restart names visible at the injected hit
  (injected nil)             ; true when the targeted hit was reached
  (outcome nil)              ; :HANDLED (thunk returned) or :ESCAPED
  (condition nil)            ; the condition that escaped, if any
  (check :passed)            ; :PASSED or :FAILED
  (check-condition nil)      ; what the check signalled
  (new-sites '()))           ; sites reached that the baseline never hit

(defstruct (sweep-report (:constructor %make-sweep-report))
  "The result of SWEEP-FAILPOINTS."
  (baseline nil)             ; a SWEEP-RUN with INDEX NIL
  (hits '())                 ; the baseline's hits, as from RECORD-FAILPOINT-HITS
  (runs '()))                ; one SWEEP-RUN per injected hit

(loop for (reader documentation)
        in '((sweep-run-index "The number, counted from 1, of the hit this run failed; NIL for the baseline.")
             (sweep-run-name "The name of the failpoint whose hit this run failed.")
             (sweep-run-args "The context arguments the baseline saw at that hit.")
             (sweep-run-restarts "The names of the restarts visible at the failed hit.")
             (sweep-run-injected "True when the run reached the hit it was meant to fail.")
             (sweep-run-outcome ":HANDLED when the thunk returned, :ESCAPED when a condition escaped it.")
             (sweep-run-condition "The serious condition that escaped the thunk, or NIL.")
             (sweep-run-check ":PASSED or :FAILED: whether the check signalled nothing after the run.")
             (sweep-run-check-condition "The condition the check signalled, or NIL.")
             (sweep-run-new-sites "The failpoints this run reached that the baseline never hit.")
             (sweep-report-baseline "The SWEEP-RUN of the baseline, which failed no hit.")
             (sweep-report-hits
              "The baseline's hits, as plists (:NAME :ARGS :RESTARTS), in order.")
             (sweep-report-runs "One SWEEP-RUN for each hit the sweep failed, in order."))
      do (setf (documentation reader 'function) documentation))

(defun sweep-report-failures (report)
  "The runs of REPORT, baseline first if it failed, whose check failed."
  (remove-if-not (lambda (run) (eq (sweep-run-check run) :failed))
                 (cons (sweep-report-baseline report) (sweep-report-runs report))))

(defmethod print-object ((report sweep-report) stream)
  (print-unreadable-object (report stream :type t)
    (format stream "~D run~:P, ~D failure~:P"
            (length (sweep-report-runs report))
            (length (sweep-report-failures report)))))

(defun print-sweep-report (report &optional (stream *standard-output*))
  "Print REPORT as a table, one line per run."
  (let* ((runs (sweep-report-runs report))
         (failures (sweep-report-failures report))
         (base (sweep-report-baseline report)))
    (format stream "~&Sweep: ~D injection run~:P over ~D hit~:P at ~D site~:P; ~D check failure~:P.~%"
            (length runs) (length (sweep-report-hits report))
            (length (remove-duplicates (mapcar (lambda (h) (getf h :name))
                                               (sweep-report-hits report))))
            (length failures))
    (format stream "Baseline: ~(~A~), check ~(~A~).~@[ Escaped: ~A~]~@[ Check: ~A~]~%"
            (sweep-run-outcome base) (sweep-run-check base)
            (sweep-run-condition base) (sweep-run-check-condition base))
    (when runs
      (format stream "~&~4@A  ~30A ~11A ~7A ~A~%" "#" "Site" "Outcome" "Check" "Restarts at site")
      (dolist (run runs)
        (format stream "~4D  ~30A ~11A ~7A ~{~A~^ ~}~@[  NEW SITES: ~{~S~^ ~}~]~%"
                (sweep-run-index run)
                (prin1-to-string (sweep-run-name run))
                (if (sweep-run-injected run)
                    (string-downcase (sweep-run-outcome run))
                    "not-reached")
                (string-downcase (sweep-run-check run))
                (sweep-run-restarts run)
                (sweep-run-new-sites run))
        (when (sweep-run-check-condition run)
          (format stream "        check: ~A~%" (sweep-run-check-condition run))))))
  (values))

;;; Sweeping

(defun %run-once (thunk reset check observer run)
  "RESET, call THUNK with OBSERVER watching, then CHECK; fill in RUN."
  (when reset (funcall reset))
  (handler-case
      (progn (%observing (observer) (funcall thunk))
             (setf (sweep-run-outcome run) :handled))
    (serious-condition (c)
      (setf (sweep-run-outcome run) :escaped
            (sweep-run-condition run) c)))
  (when check
    (handler-case (funcall check)
      (serious-condition (c)
        (setf (sweep-run-check run) :failed
              (sweep-run-check-condition run) c))))
  run)

(defun %injection (inject name args index)
  "The action to perform at an injected hit."
  (declare (ignore args))
  (cond ((null inject) (list :error 'injected-failure :name name :index index))
        ((functionp inject)
         (list :call (lambda (&rest context) (funcall inject name context))))
        (t inject)))

(defun sweep-failpoints (thunk &key check reset inject only max-runs)
  "Sweep failures through THUNK, a function of no arguments.

First RESET (if given) is called and THUNK is run once while every
failpoint hit is recorded; this is the baseline. Then, for each recorded hit
N, RESET is called and THUNK is run again with only its Nth hit failing.
After every run, CHECK (if given) is called; the run's check fails if CHECK
signals a condition. Returning normally, with any value, is a pass, so
(LAMBDA () (ASSERT (CONSISTENT-P))) works.

INJECT is what a failing hit does: NIL (default) signals INJECTED-FAILURE;
an action as for ENABLE-FAILPOINT performs that action; a function is
called with the site name and a list of the context arguments, and its
values are returned from the failpoint.

ONLY, a list of failpoint names, restricts which hits are counted and
failed. MAX-RUNS caps the number of injection runs.

Hit order can depend on earlier failures. A run whose Nth hit is never
reached is reported with INJECTED false, and any site a run reaches that the
baseline never hit is listed in its NEW-SITES.

Returns a SWEEP-REPORT; see SWEEP-REPORT-FAILURES and PRINT-SWEEP-REPORT."
  (unless (or (null inject) (functionp inject))
    (%check-action inject))
  (unless (or (null max-runs) (typep max-runs 'unsigned-byte))
    (error "MAX-RUNS must be a non-negative integer or NIL, not ~S." max-runs))
  (flet ((counted-p (name) (or (null only) (member name only :test #'eq))))
    (let* ((*outer-restarts* (compute-restarts))
           (hits '())
           (baseline (%run-once thunk reset check
                                (lambda (name args)
                                  (push (%hit-record name args) hits)
                                  nil)
                                (%make-sweep-run)))
           (hits (nreverse hits))
           (known (remove-duplicates (mapcar (lambda (h) (getf h :name)) hits)))
           (targets (remove-if-not #'counted-p hits :key (lambda (h) (getf h :name))))
           (targets (if max-runs
                        (subseq targets 0 (min max-runs (length targets)))
                        targets))
           (runs (loop for target in targets
                       for index from 1
                       collect
                       (let ((count 0) (seen '())
                             (run (%make-sweep-run :index index
                                                   :name (getf target :name)
                                                   :args (getf target :args))))
                         (%run-once thunk reset check
                                    (lambda (name args)
                                      (pushnew name seen :test #'eq)
                                      (when (and (counted-p name)
                                                 (= (incf count) index))
                                        (setf (sweep-run-injected run) t
                                              (sweep-run-name run) name
                                              (sweep-run-restarts run) (%restart-names))
                                        (%injection inject name args index)))
                                    run)
                         (setf (sweep-run-new-sites run)
                               (reverse (set-difference seen known :test #'eq)))
                         run))))
      (%make-sweep-report :baseline baseline :hits hits :runs runs))))
