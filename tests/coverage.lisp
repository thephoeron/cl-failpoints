;;;; tests/coverage.lisp -- error-path coverage.

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

(in-package #:cl-failpoints/tests)

(defun entry-of (report name)
  "The entry of REPORT for the site NAME."
  (find name (failpoints:coverage-report-entries report) :key (lambda (e) (getf e :name))))

(deftest coverage-counts-unarmed-hits
    (:suite coverage :claim "A measurement counts every hit with nothing enabled, sorts sites into reached, unreached and untriggered, returns the body's values, and leaves nothing armed")
  (reset-store)
  (multiple-value-bind (report values)
      (failpoints:with-failpoint-coverage () (run-import) :done)
    (expect-equal '(:done) values)
    (expect-equal 3 (getf (entry-of report 'fixture/stage) :hits))
    (expect-equal 3 (getf (entry-of report 'fixture/apply) :hits))
    (expect-equal 0 (getf (entry-of report 'fixture/apply) :triggers))
    (expect (search "sweep" (first (getf (entry-of report 'fixture/apply) :files))))
    (expect (member 'fixture/apply (failpoints:coverage-reached report)))
    (expect (member 'fixture/apply (failpoints:coverage-untriggered report)))
    (expect (member 'test/two-values (failpoints:coverage-unreached report)))
    (expect (not (member 'test/two-values (failpoints:coverage-reached report)))))
  (expect-equal nil cl-failpoints::*armed*)
  (run-import)
  (expect-equal 3 (hits-of 'fixture/stage) :description "no hit is counted once it ends"))

(deftest coverage-triggers
    (:suite coverage :claim "A site where an action fired is triggered; :OFF counts the hit but is not a trigger")
  (let ((report (failpoints:with-failpoint-coverage ()
                  (failpoints:with-failpoints ((test/plain '(:return :x) :times 1)
                                               (test/two-values :off))
                    (plain-site) (plain-site) (two-values)))))
    (expect-equal 2 (getf (entry-of report 'test/plain) :hits))
    (expect-equal 1 (getf (entry-of report 'test/plain) :triggers))
    (expect-equal 1 (getf (entry-of report 'test/two-values) :hits))
    (expect-equal 0 (getf (entry-of report 'test/two-values) :triggers))
    (expect (member 'test/plain (failpoints:coverage-triggered report)))
    (expect (member 'test/two-values (failpoints:coverage-untriggered report)))))

(deftest coverage-counts-any-number-of-calls
    (:suite coverage :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A measurement counts as many hits as calls, and as many triggers as firings, for any mix")
  (with-factors ((calls (integers 0 40))
                 (times (integers 0 40)))
    (let ((report (failpoints:with-failpoint-coverage ()
                    (failpoints:with-failpoints ((test/keyed '(:return :x) :times times))
                      (dotimes (i calls) (keyed-site i))))))
      (expect-equal calls (getf (entry-of report 'test/keyed) :hits))
      (expect-equal (min calls times) (getf (entry-of report 'test/keyed) :triggers))
      (expect-equal (and (plusp calls) t)
                    (and (member 'test/keyed (failpoints:coverage-reached report)) t)))))

(deftest coverage-of-a-sweep
    (:suite coverage :claim "Measuring a sweep counts one trigger at each failed hit: three at each site")
  (let ((report (failpoints:with-failpoint-coverage () (sweep-store #'run-import))))
    (expect-equal 3 (getf (entry-of report 'fixture/stage) :triggers))
    (expect-equal 3 (getf (entry-of report 'fixture/apply) :triggers))
    (expect (every (lambda (n) (member n (failpoints:coverage-triggered report)))
                   '(fixture/stage fixture/apply)))))

(deftest coverage-packages
    (:suite coverage :claim ":PACKAGES limits a report to the sites in those packages, and an unknown package is refused")
  (let ((other (other-package)))
    (cl-failpoints::ensure-site (intern "COVERAGE-ONLY" other) nil nil)
    (let ((report (failpoints:with-failpoint-coverage (:packages (list other)) (plain-site))))
      (expect (member (find-symbol "COVERAGE-ONLY" other) (failpoints:coverage-sites report)))
      (expect (every (lambda (n) (eq (symbol-package n) other)) (failpoints:coverage-sites report)))
      (expect (not (member 'test/plain (failpoints:coverage-sites report))))))
  (expect-signals error (failpoints:failpoint-coverage :packages '(#:no-such-package-xyz))))

(deftest coverage-other-threads
    (:suite coverage :claim "A measurement counts hits in other threads")
  (let ((report (failpoints:with-failpoint-coverage () (in-thread #'plain-site))))
    (expect-equal 1 (getf (entry-of report 'test/plain) :hits))))

(deftest coverage-nesting
    (:suite coverage :claim "An inner measurement shares its outer one's counts, and every measurement ends, even on a non-local exit")
  (let (inner)
    (let ((outer (failpoints:with-failpoint-coverage ()
                   (plain-site)
                   (setf inner (failpoints:with-failpoint-coverage () (plain-site)))
                   (plain-site))))
      (expect-equal 2 (getf (entry-of inner 'test/plain) :hits))
      (expect-equal 3 (getf (entry-of outer 'test/plain) :hits))))
  (expect-equal 0 cl-failpoints::*coverage-depth*)
  (catch 'out (failpoints:with-failpoint-coverage () (throw 'out nil)))
  (expect-equal 0 cl-failpoints::*coverage-depth*)
  (expect-equal nil cl-failpoints::*armed*))

(deftest failpoint-coverage-reads-current-counts
    (:suite coverage :claim "FAILPOINT-COVERAGE reports the current counts without resetting them, and CALL-WITH-FAILPOINT-COVERAGE returns the function's values")
  (failpoints:enable-failpoint 'test/plain :off)
  (plain-site) (plain-site)
  (let ((report (failpoints:failpoint-coverage)))
    (expect-equal 2 (getf (entry-of report 'test/plain) :hits)))
  (expect-equal 2 (hits-of 'test/plain))
  (multiple-value-bind (report values)
      (failpoints:call-with-failpoint-coverage (lambda () (values 1 2)))
    (expect (typep report 'failpoints:coverage-report))
    (expect-equal '(1 2) values)))

(deftest coverage-printing
    (:suite coverage :claim "PRINT-COVERAGE-REPORT prints the summary, one line per site and the unreached and untriggered lists, and an empty report divides by nothing")
  (reset-store)
  (let* ((report (failpoints:with-failpoint-coverage () (run-import)))
         (text (with-output-to-string (s) (failpoints:print-coverage-report report s)))
         (n (length (failpoints:coverage-sites report))))
    (expect (search (format nil "Failpoint coverage: ~D sites, 2 reached" n) text))
    (expect (search "0 triggered (0%)" text))
    (expect (search "Never reached:" text))
    (expect (search "Reached but never failed:" text))
    (expect (search "FIXTURE/APPLY" text))
    (expect (search "reached" (princ-to-string report))))
  (let ((empty (failpoints:failpoint-coverage :packages '(#:keyword))))
    (expect (search "0 sites, 0 reached (0%)"
                    (with-output-to-string (s) (failpoints:print-coverage-report empty s))))))
