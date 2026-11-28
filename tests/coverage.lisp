;;;; tests/coverage.lisp — error-path coverage.

(in-package #:cl-failpoints/tests)

(defun entry-of (report name)
  (find name (fp:coverage-report-entries report) :key (lambda (e) (getf e :name))))

(define-test coverage
  :parent cl-failpoints/tests)

(define-test coverage-counts-unarmed-hits
  :parent coverage
  (clean
    (reset-store)
    (multiple-value-bind (report values)
        (fp:with-failpoint-coverage () (run-import) :done)
      (is equal '(:done) values)
      ;; Nothing was enabled, yet every hit was counted.
      (is = 3 (getf (entry-of report 'fixture/stage) :hits))
      (is = 3 (getf (entry-of report 'fixture/apply) :hits))
      (is = 0 (getf (entry-of report 'fixture/apply) :triggers))
      (true (member 'fixture/apply (fp:coverage-reached report)))
      (true (member 'fixture/apply (fp:coverage-untriggered report)))
      (true (member 'test/two-values (fp:coverage-unreached report))))
    ;; Afterwards failpoints are unarmed again and hits are not counted.
    (is eq nil fp::*armed*)
    (run-import)
    (is = 3 (getf (fp:find-failpoint 'fixture/stage) :hits))))

(define-test coverage-triggers
  :parent coverage
  (clean
    (let ((report (fp:with-failpoint-coverage ()
                    (fp:with-failpoints ((test/plain '(:return :x) :times 1)
                                         (test/two-values :off))
                      (plain-site) (plain-site) (two-values)))))
      (is = 2 (getf (entry-of report 'test/plain) :hits))
      (is = 1 (getf (entry-of report 'test/plain) :triggers))
      ;; :OFF counts the hit but is not a trigger.
      (is = 1 (getf (entry-of report 'test/two-values) :hits))
      (is = 0 (getf (entry-of report 'test/two-values) :triggers))
      (true (member 'test/plain (fp:coverage-triggered report)))
      (true (member 'test/two-values (fp:coverage-untriggered report))))))

(define-test coverage-of-a-sweep
  :parent coverage
  (clean
    (let ((report (fp:with-failpoint-coverage () (sweep #'run-import))))
      ;; Six runs, each failing one hit: three at each site.
      (is = 3 (getf (entry-of report 'fixture/stage) :triggers))
      (is = 3 (getf (entry-of report 'fixture/apply) :triggers))
      (true (every (lambda (n) (member n (fp:coverage-triggered report)))
                   '(fixture/stage fixture/apply))))))

(define-test coverage-packages
  :parent coverage
  (clean
    (let ((other (or (find-package '#:cl-failpoints/tests-other)
                     (make-package '#:cl-failpoints/tests-other :use '()))))
      (fp::ensure-site (intern "COVERAGE-ONLY" other) nil nil)
      (let ((report (fp:with-failpoint-coverage (:packages (list other)) (plain-site))))
        (is equal (list (find-symbol "COVERAGE-ONLY" other))
            (remove-if-not (lambda (n) (string= (symbol-name n) "COVERAGE-ONLY"))
                           (fp:coverage-sites report)))
        (true (every (lambda (n) (eq (symbol-package n) other)) (fp:coverage-sites report)))
        (false (member 'test/plain (fp:coverage-sites report)))))
    (fail (fp:failpoint-coverage :packages '(#:no-such-package-xyz)))))

(define-test coverage-other-threads
  :parent coverage
  (clean
    (let ((report (fp:with-failpoint-coverage ()
                    (bt:join-thread (bt:make-thread #'plain-site)))))
      (is = 1 (getf (entry-of report 'test/plain) :hits)))))

(define-test coverage-nesting
  :parent coverage
  (clean
    (let (inner)
      (let ((outer (fp:with-failpoint-coverage ()
                     (plain-site)
                     (setf inner (fp:with-failpoint-coverage () (plain-site)))
                     (plain-site))))
        ;; The inner measurement does not reset the outer one's counts.
        (is = 2 (getf (entry-of inner 'test/plain) :hits))
        (is = 3 (getf (entry-of outer 'test/plain) :hits))))
    (is = 0 fp::*coverage-depth*)
    ;; A non-local exit still ends the measurement.
    (catch 'out (fp:with-failpoint-coverage () (throw 'out nil)))
    (is = 0 fp::*coverage-depth*)
    (is eq nil fp::*armed*)))

(define-test coverage-printing
  :parent coverage
  (clean
    (reset-store)
    (let* ((report (fp:with-failpoint-coverage () (run-import)))
           (text (with-output-to-string (s) (fp:print-coverage-report report s)))
           (n (length (fp:coverage-sites report))))
      (true (search (format nil "Failpoint coverage: ~D sites, 2 reached" n) text))
      (true (search "0 triggered (0%)" text))
      (true (search "Never reached:" text))
      (true (search "Reached but never failed:" text))
      (true (search "FIXTURE/APPLY" text))
      (true (search "reached" (princ-to-string report)))))
  ;; No sites at all: no division by zero.
  (let ((empty (fp:failpoint-coverage :packages '(#:keyword))))
    (true (search "0 sites, 0 reached (0%)"
                  (with-output-to-string (s) (fp:print-coverage-report empty s))))))
