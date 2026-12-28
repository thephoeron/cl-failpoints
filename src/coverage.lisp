;;;; src/coverage.lisp — error-path coverage from the site counters.
;;;;
;;;; A site is REACHED when its FAILPOINT form ran at least once, and
;;;; TRIGGERED when an action other than :OFF fired there (a configured
;;;; failpoint or a sweep's injection). A reached site that was never
;;;; triggered marks an error path whose failure handling was never tested.
;;;;
;;;; Counters are global and shared by all threads, so coverage covers every
;;;; thread, and concurrent coverage measurements are not isolated.

(in-package #:cl-failpoints)

(defstruct (coverage-report (:constructor %make-coverage-report (entries)))
  "Hit and trigger counts for a set of sites. ENTRIES is a list of plists
(:NAME :FILES :HITS :TRIGGERS), sorted by name."
  (entries '() :read-only t))

(setf (documentation 'coverage-report-entries 'function)
      "The plists (:NAME :FILES :HITS :TRIGGERS) of a COVERAGE-REPORT, sorted by name.")

(defun %names-where (report predicate)
  "The names of the entries of REPORT for which PREDICATE is true."
  (loop for entry in (coverage-report-entries report)
        when (funcall predicate entry) collect (getf entry :name)))

(defun coverage-sites (report)
  "Names of every site in REPORT."
  (%names-where report (constantly t)))

(defun coverage-reached (report)
  "Names of the sites in REPORT that were hit at least once."
  (%names-where report (lambda (e) (plusp (getf e :hits)))))

(defun coverage-unreached (report)
  "Names of the sites in REPORT that were never hit."
  (%names-where report (lambda (e) (zerop (getf e :hits)))))

(defun coverage-triggered (report)
  "Names of the sites in REPORT where an action fired at least once."
  (%names-where report (lambda (e) (plusp (getf e :triggers)))))

(defun coverage-untriggered (report)
  "Names of the sites in REPORT that were hit but where no action ever fired:
error paths whose failure handling was not exercised."
  (%names-where report (lambda (e) (and (plusp (getf e :hits))
                                        (zerop (getf e :triggers))))))

(defun %percent (part whole)
  "PART as a whole-number percentage of WHOLE, or 0 when WHOLE is 0."
  (if (zerop whole) 0 (round (* 100 part) whole)))

(defmethod print-object ((report coverage-report) stream)
  (print-unreadable-object (report stream :type t)
    (let ((n (length (coverage-sites report))))
      (format stream "~D site~:P, ~D reached, ~D triggered"
              n (length (coverage-reached report)) (length (coverage-triggered report))))))

(defun %site-in-packages-p (name packages)
  "True when PACKAGES is empty or holds the home package of the symbol NAME."
  (or (null packages)
      (member (symbol-package name) packages :test #'eq)))

(defun failpoint-coverage (&key packages)
  "A COVERAGE-REPORT from the current hit and trigger counts of every
registered site, or only those whose names are in PACKAGES (a list of
package designators). Hits are counted only while failpoints are armed:
while some failpoint is enabled, or inside WITH-FAILPOINT-COVERAGE."
  (let ((packages (mapcar (lambda (p)
                            (or (find-package p) (error "No package named ~S." p)))
                          packages)))
    (%make-coverage-report
     (loop for site in (list-failpoints)
           when (%site-in-packages-p (getf site :name) packages)
             collect (list :name (getf site :name)
                           :files (getf site :files)
                           :hits (getf site :hits)
                           :triggers (getf site :triggers))))))

(defun print-coverage-report (report &optional (stream *standard-output*))
  "Print REPORT: a summary line, one line per site, and the sites never
reached or never triggered."
  (let* ((n (length (coverage-sites report)))
         (reached (coverage-reached report))
         (triggered (coverage-triggered report)))
    (format stream "~&Failpoint coverage: ~D site~:P, ~D reached (~D%), ~D triggered (~D%).~%"
            n (length reached) (%percent (length reached) n)
            (length triggered) (%percent (length triggered) n))
    (dolist (entry (coverage-report-entries report))
      (format stream "  ~40A hits ~6D  triggers ~6D~%"
              (prin1-to-string (getf entry :name)) (getf entry :hits) (getf entry :triggers)))
    (let ((unreached (coverage-unreached report))
          (untriggered (coverage-untriggered report)))
      (when unreached
        (format stream "Never reached:~{ ~S~}~%" unreached))
      (when untriggered
        (format stream "Reached but never failed:~{ ~S~}~%" untriggered))))
  (values))

(defun call-with-failpoint-coverage (thunk &key packages)
  "Call THUNK with every failpoint armed, so all hits are counted, in every
thread. Returns two values: a COVERAGE-REPORT (see FAILPOINT-COVERAGE for
PACKAGES) and a list of THUNK's values. The site counters are reset first,
unless another coverage measurement is already active, in which case the
counts are shared with it."
  (bt:with-recursive-lock-held (*lock*)
    (when (zerop *coverage-depth*)
      (reset-failpoint-counts))
    (incf *coverage-depth*)
    (%rearm))
  (let ((values (unwind-protect (multiple-value-list (funcall thunk))
                  (bt:with-recursive-lock-held (*lock*)
                    (decf *coverage-depth*)
                    (%rearm)))))
    (values (failpoint-coverage :packages packages) values)))

(defmacro with-failpoint-coverage ((&key packages) &body body)
  "Run BODY as by CALL-WITH-FAILPOINT-COVERAGE. Returns the COVERAGE-REPORT
and a list of BODY's values."
  `(call-with-failpoint-coverage (lambda () ,@body) :packages ,packages))
