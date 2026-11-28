;;;; src/package.lisp

(defpackage #:cl-failpoints
  (:use #:cl)
  (:nicknames #:failpoints)
  (:documentation "Named fault-injection points and systematic failure sweeps.")
  (:export
   ;; sites
   #:failpoint #:list-failpoints #:find-failpoint #:reset-failpoint-counts
   ;; configuration
   #:enable-failpoint #:disable-failpoint #:disable-all-failpoints
   #:failpoint-enabled-p #:invalid-failpoint-action
   #:with-failpoints #:call-with-failpoints
   #:invalid-failpoint-action-action
   ;; configuration strings
   #:parse-failpoint-spec #:configure-failpoints
   #:configure-failpoints-from-environment
   #:invalid-failpoint-spec #:invalid-failpoint-spec-spec
   #:invalid-failpoint-spec-position #:invalid-failpoint-spec-reason
   ;; recording and sweeps
   #:record-failpoint-hits #:sweep-failpoints
   #:injected-failure #:injected-failure-name #:injected-failure-index
   #:sweep-report #:sweep-report-baseline #:sweep-report-hits #:sweep-report-runs
   #:sweep-report-failures #:print-sweep-report
   #:sweep-run #:sweep-run-index #:sweep-run-name #:sweep-run-args
   #:sweep-run-restarts #:sweep-run-injected #:sweep-run-outcome
   #:sweep-run-condition #:sweep-run-check #:sweep-run-check-condition
   #:sweep-run-new-sites
   ;; coverage
   #:failpoint-coverage #:with-failpoint-coverage #:call-with-failpoint-coverage
   #:coverage-report #:coverage-report-entries #:print-coverage-report
   #:coverage-sites #:coverage-reached #:coverage-unreached
   #:coverage-triggered #:coverage-untriggered
   ;; randomness
   #:*failpoint-seed* #:seed-failpoints))
