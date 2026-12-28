;;;; tests/tools/deliberate-breaks.lisp

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

;;;; Shows that the tests can fail: for each break, a fresh SBCL loads the
;;;; library, breaks it on purpose, compiles the tests afresh (so that a
;;;; broken macro reaches them and every site registers through the broken
;;;; code), and runs the tests aimed at the break, each of which must end
;;;; falsified.  A last fresh SBCL runs the whole suite on the unbroken
;;;; library, which must pass.  Each break lives only in its own child
;;;; process, so nothing needs restoring.  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/deliberate-breaks.lisp

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "cl-failpoints/tests" :silent t)

;;; Each break is (DESCRIPTION FORM TEST-NAMES).  FORM is evaluated in the
;;; child, in CL-USER, after the library is loaded and before the tests are
;;; compiled; a FORM written (:AFTER-TESTS FORM) is evaluated after they
;;; are compiled.  Most breaks wrap a function in one that changes what it
;;; does; a few replace an internal function with a copy that differs in
;;; one place.

(defparameter *breaks*
  '(;; The package and the system
    ("a 55th symbol is exported"
     (export (intern "EXTRA" '#:cl-failpoints) '#:cl-failpoints)
     ("EXPORTS-ARE-THE-PUBLISHED-API"))
    ("SWEEP-FAILPOINTS has no docstring"
     (setf (documentation 'failpoints:sweep-failpoints 'function) nil)
     ("OPERATORS-ARE-DEFINED-AND-DOCUMENTED"))
    ("SWEEP-RUN has no docstring"
     (setf (documentation 'failpoints:sweep-run 'type) nil)
     ("TYPES-AND-VARIABLE-ARE-DOCUMENTED"))
    ("the system's version isn't MAJOR.MINOR.PATCH"
     (setf (asdf:component-version (asdf:find-system "cl-failpoints")) "0.1")
     ("SYSTEM-IS-WELL-FORMED"))
    ("bordeaux-threads says there are no threads"
     (setf bt:*supports-threads-p* nil)
     ("THREADS-ARE-AVAILABLE"))
    ;; Sites and the macro
    ("a site's docstring isn't recorded"
     (let ((old (fdefinition 'cl-failpoints::ensure-site)))
       (setf (fdefinition 'cl-failpoints::ensure-site)
             (lambda (name file documentation)
               (declare (ignore documentation))
               (funcall old name file nil))))
     ("REGISTRY-DESCRIBES-SITES"))
    ("failpoints stay armed with nothing enabled"
     (setf (fdefinition 'cl-failpoints::%rearm)
           (lambda () (setf cl-failpoints::*armed* t)))
     ("UNARMED-SITES-COST-NOTHING" "RECORD-HITS" "COVERAGE-COUNTS-UNARMED-HITS"
      "COVERAGE-NESTING"))
    ("a lone string body is taken as a docstring"
     (let ((old (macro-function 'failpoints:failpoint)))
       (setf (macro-function 'failpoints:failpoint)
             (lambda (form env)
               (if (and (stringp (third form)) (null (cdddr form)))
                   '(progn nil)
                   (funcall old form env)))))
     ("DOCSTRING-ONLY-WITH-MORE-FORMS"))
    (":CL-FAILPOINTS-DISABLE is ignored"
     (let ((old (macro-function 'failpoints:failpoint)))
       (setf (macro-function 'failpoints:failpoint)
             (lambda (form env)
               (let ((*features* (remove :cl-failpoints-disable *features*)))
                 (funcall old form env)))))
     ("COMPILED-OUT"))
    ("FAILPOINT takes any name"
     (let ((old (macro-function 'failpoints:failpoint)))
       (setf (macro-function 'failpoints:failpoint)
             (lambda (form env)
               (let ((spec (second form)))
                 (if (or (and (consp spec) (not (and (car spec) (symbolp (car spec)))))
                         (and (atom spec) (not (symbolp spec))))
                     `(progn ,@(cddr form))
                     (funcall old form env))))))
     ("BAD-SITE-NAMES"))
    ;; Actions
    ("an action doesn't do what it says"
     (let ((old (fdefinition 'cl-failpoints::%perform)))
       (setf (fdefinition 'cl-failpoints::%perform)
             (lambda (name action args body)
               (if (or (eq action :off)
                       (and (consp action)
                            (member (first action) '(:error :signal :warn :return :sleep :call
                                                     :invoke-restart))))
                   (progn (funcall body) nil)
                   (funcall old name action args body)))))
     ("ACTION-ERROR" "ACTION-SIGNAL" "ACTION-WARN" "ACTION-RETURN" "ACTION-SLEEP"
      "ACTION-CALL" "ACTION-INVOKE-RESTART" "ACTION-OFF"))
    (":BREAK runs the body without entering the debugger"
     (let ((old (fdefinition 'cl-failpoints::%perform)))
       (setf (fdefinition 'cl-failpoints::%perform)
             (lambda (name action args body)
               (if (eq action :break) (funcall body) (funcall old name action args body)))))
     ("ACTION-BREAK"))
    ("any action and modifier is accepted"
     (setf (fdefinition 'cl-failpoints::%check-action) #'identity)
     ("INVALID-ACTIONS-ENABLE-NOTHING" "INVALID-ACTION-REPORT"))
    ;; Enabling, disabling and counts
    ("DISABLE-FAILPOINT always says there was nothing"
     (let ((old (fdefinition 'failpoints:disable-failpoint)))
       (setf (fdefinition 'failpoints:disable-failpoint)
             (lambda (name) (funcall old name) nil)))
     ("ENABLE-AND-DISABLE"))
    ("DISABLE-ALL-FAILPOINTS does nothing"
     (setf (fdefinition 'failpoints:disable-all-failpoints) (lambda () (values)))
     ("DISABLE-ALL"))
    ("RESET-FAILPOINT-COUNTS does nothing"
     (setf (fdefinition 'failpoints:reset-failpoint-counts) (lambda () (values)))
     ("RESET-COUNTS"))
    (":AFTER skips one hit too few"
     (let ((old (fdefinition 'failpoints:enable-failpoint)))
       (setf (fdefinition 'failpoints:enable-failpoint)
             (lambda (name action &rest keys &key (after 0) &allow-other-keys)
               (apply old name action :after (max 0 (1- after)) keys))))
     ("FIXED-MODIFIERS" "MODIFIERS-AGREE-WITH-THE-ORACLE"))
    (":TIMES fires once too often"
     (let ((old (fdefinition 'failpoints:enable-failpoint)))
       (setf (fdefinition 'failpoints:enable-failpoint)
             (lambda (name action &rest keys &key times &allow-other-keys)
               (apply old name action :times (and times (1+ times)) keys))))
     ("FIXED-MODIFIERS" "MODIFIERS-AGREE-WITH-THE-ORACLE" "CONCURRENT-COUNTERS-STAY-EXACT"))
    (":WHEN is ignored"
     (let ((old (fdefinition 'failpoints:enable-failpoint)))
       (setf (fdefinition 'failpoints:enable-failpoint)
             (lambda (name action &rest keys)
               (let ((keys (copy-list keys)))
                 (remf keys :when)
                 (apply old name action keys)))))
     ("MODIFIERS-AGREE-WITH-THE-ORACLE"))
    (":PROBABILITY P acts as 1/20 + 9P/10"
     (let ((old (fdefinition 'failpoints:enable-failpoint)))
       (setf (fdefinition 'failpoints:enable-failpoint)
             (lambda (name action &rest keys &key probability &allow-other-keys)
               (apply old name action
                      :probability (and probability (+ 1/20 (* 9/10 probability)))
                      keys))))
     ("PROBABILITY-EXTREMES" "PROBABILITY-GIVES-THE-RATE"))
    ("SEED-FAILPOINTS doesn't reseed"
     (setf (fdefinition 'failpoints:seed-failpoints)
           (lambda (&optional (seed failpoints:*failpoint-seed*)) seed))
     ("PROBABILITY-IS-REPRODUCIBLE" "SPLITMIX64-KNOWN-ANSWERS" "SPLITMIX64-AGREES-WITH-CL-FALSIFY"))
    ("SplitMix64 uses the wrong increment"
     (setf (fdefinition 'cl-failpoints::%next-u64)
           (lambda ()
             (let ((z (setf cl-failpoints::*prng-state*
                            (ldb (byte 64 0) (+ cl-failpoints::*prng-state* #x9E3779B97F4A7C13)))))
               (setf z (ldb (byte 64 0) (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9)))
               (setf z (ldb (byte 64 0) (* (logxor z (ash z -27)) #x94D049BB133111EB)))
               (logxor z (ash z -31)))))
     ("SPLITMIX64-KNOWN-ANSWERS" "SPLITMIX64-AGREES-WITH-CL-FALSIFY"))
    ("the unit float takes 52 bits, not 53"
     (setf (fdefinition 'cl-failpoints::%random-unit)
           (lambda ()
             (/ (float (ash (cl-failpoints::%next-u64) -12) 1d0) (float (expt 2 52) 1d0))))
     ("SPLITMIX64-AGREES-WITH-CL-FALSIFY"))
    ("enabling again keeps the old counts"
     (let ((old (fdefinition 'failpoints:enable-failpoint)))
       (setf (fdefinition 'failpoints:enable-failpoint)
             (lambda (name action &rest keys)
               (let ((previous (gethash name cl-failpoints::*configs*)))
                 (apply old name action keys)
                 (when previous
                   (let ((new (gethash name cl-failpoints::*configs*)))
                     (setf (cl-failpoints::config-seen new) (cl-failpoints::config-seen previous)
                           (cl-failpoints::config-fired new) (cl-failpoints::config-fired previous))))
                 name))))
     ("REENABLING-RESETS-COUNTERS"))
    ("LIST-FAILPOINTS leaves out uninterned names"
     (let ((old (fdefinition 'failpoints:list-failpoints)))
       (setf (fdefinition 'failpoints:list-failpoints)
             (lambda ()
               (remove-if-not (lambda (p) (symbol-package (getf p :name))) (funcall old)))))
     ("UNINTERNED-SITE-NAMES"))
    ;; Scopes and threads
    ("a scope enables its failpoints globally, for good"
     (setf (fdefinition 'failpoints:call-with-failpoints)
           (lambda (specs thunk)
             (dolist (spec specs) (apply #'failpoints:enable-failpoint spec))
             (funcall thunk)))
     ("SCOPED-ENABLE" "SCOPE-IS-PER-THREAD" "SCOPED-SHADOWS-GLOBAL" "CONCURRENT-SCOPES-ARE-SEPARATE"))
    ("WITH-FAILPOINTS quotes its forms"
     (setf (macro-function 'failpoints:with-failpoints)
           (lambda (form env)
             (declare (ignore env))
             `(failpoints:call-with-failpoints ',(second form) (lambda () ,@(cddr form)))))
     ("SCOPED-FORMS-ARE-EVALUATED"))
    ("a scope drops its modifiers"
     (let ((old (fdefinition 'failpoints:call-with-failpoints)))
       (setf (fdefinition 'failpoints:call-with-failpoints)
             (lambda (specs thunk)
               (funcall old (mapcar (lambda (s) (list (first s) (second s))) specs) thunk))))
     ("SCOPED-MODIFIERS" "CONCURRENT-SCOPES-ARE-SEPARATE"))
    ("an outer scope shadows an inner one"
     (setf (fdefinition 'failpoints:call-with-failpoints)
           (lambda (specs thunk)
             (let ((cl-failpoints::*scoped*
                     (append cl-failpoints::*scoped*
                             (mapcar (lambda (s)
                                       (cons (first s)
                                             (apply #'cl-failpoints::%make-checked-config s)))
                                     specs))))
               (funcall thunk))))
     ("SCOPED-NESTING"))
    ("a global configuration shadows a scope"
     (setf (fdefinition 'cl-failpoints::%find-config)
           (lambda (name)
             (or (and cl-failpoints::*armed* (gethash name cl-failpoints::*configs*))
                 (cdr (assoc name cl-failpoints::*scoped*)))))
     ("SCOPED-SHADOWS-GLOBAL"))
    ("a scope rebinds *ARMED*, so global changes inside it are lost"
     (let ((old (fdefinition 'failpoints:call-with-failpoints)))
       (setf (fdefinition 'failpoints:call-with-failpoints)
             (lambda (specs thunk)
               (let ((cl-failpoints::*armed* cl-failpoints::*armed*))
                 (funcall old specs thunk)))))
     ("GLOBAL-CHANGE-INSIDE-SCOPE"))
    ("a scope skips the specs it can't validate"
     (let ((old (fdefinition 'failpoints:call-with-failpoints)))
       (setf (fdefinition 'failpoints:call-with-failpoints)
             (lambda (specs thunk)
               (funcall old (remove-if (lambda (s)
                                         (handler-case (progn (apply #'cl-failpoints::%make-checked-config s) nil)
                                           (error () t)))
                                       specs)
                        thunk))))
     ("SCOPED-INVALID-SPEC"))
    ("CALL-WITH-FAILPOINTS returns only the first value"
     (let ((old (fdefinition 'failpoints:call-with-failpoints)))
       (setf (fdefinition 'failpoints:call-with-failpoints)
             (lambda (specs thunk) (values (funcall old specs thunk)))))
     ("CALL-WITH-FAILPOINTS"))
    ("only the thread that loaded the library sees global configurations"
     (let ((main (bt:current-thread)) (old (fdefinition 'cl-failpoints::%find-config)))
       (setf (fdefinition 'cl-failpoints::%find-config)
             (lambda (name)
               (if (eq (bt:current-thread) main)
                   (funcall old name)
                   (cdr (assoc name cl-failpoints::*scoped*))))))
     ("GLOBAL-IS-SHARED" "CONCURRENT-COUNTERS-STAY-EXACT"))
    ;; Configuration strings
    ("warn parses as signal"
     (setf (cdr (assoc "WARN" cl-failpoints::*action-names* :test #'string=)) :signal)
     ("PARSE-ACTIONS"))
    ("a percentage isn't divided by 100"
     (let ((old (fdefinition 'failpoints:parse-failpoint-spec)))
       (setf (fdefinition 'failpoints:parse-failpoint-spec)
             (lambda (string &rest keys)
               (mapcar (lambda (spec)
                         (let ((spec (copy-list spec)))
                           (when (getf (cddr spec) :probability)
                             (setf (getf (cddr spec) :probability) (* 100 (getf (cddr spec) :probability))))
                           spec))
                       (apply old string keys)))))
     ("PARSE-MODIFIERS" "WRITTEN-SPECS-READ-BACK"))
    ("a carriage return isn't whitespace"
     (let ((old (fdefinition 'failpoints:parse-failpoint-spec)))
       (setf (fdefinition 'failpoints:parse-failpoint-spec)
             (lambda (string &rest keys)
               (when (find (code-char 13) string)
                 (error 'failpoints:invalid-failpoint-spec :spec string :position 0 :reason "return"))
               (apply old string keys))))
     ("PARSE-ENTRIES"))
    ("bare names aren't looked up among the sites"
     (setf (fdefinition 'cl-failpoints::%resolve-failpoint-name) #'cl-failpoints::%resolve-symbol)
     ("PARSE-NAMES"))
    ("every parse error is reported at position 0"
     (let ((old (fdefinition 'failpoints:parse-failpoint-spec)))
       (setf (fdefinition 'failpoints:parse-failpoint-spec)
             (lambda (string &rest keys)
               (handler-case (apply old string keys)
                 (failpoints:invalid-failpoint-spec (e)
                   (error 'failpoints:invalid-failpoint-spec
                          :spec string :position 0
                          :reason (failpoints:invalid-failpoint-spec-reason e)))))))
     ("PARSE-ERRORS-POINT-AT-THE-TOKEN"))
    ("0.0.1's number reader: the reader's own error escapes"
     (setf (fdefinition 'cl-failpoints::%parse-number)
           (lambda (s)
             (with-standard-io-syntax
               (let ((*read-eval* nil) (*read-default-float-format* 'double-float))
                 (values (read-from-string s))))))
     ("UNREPRESENTABLE-NUMBERS" "HOSTILE-SPECS-FAIL-CLEANLY"))
    ("unknown symbols are interned"
     (setf (fdefinition 'cl-failpoints::%resolve-symbol)
           (lambda (token package fail)
             (declare (ignore fail))
             (let ((colon (position #\: token)))
               (if (eql colon 0)
                   (intern (string-upcase (string-left-trim ":" token)) '#:keyword)
                   (intern (string-upcase (string-left-trim ":" (subseq token (or colon 0))))
                           (if colon
                               (or (find-package (string-upcase (subseq token 0 colon))) package)
                               package))))))
     ("PARSE-IS-INERT" "HOSTILE-SPECS-FAIL-CLEANLY"))
    ("CONFIGURE-FAILPOINTS enables entries one at a time"
     (setf (fdefinition 'failpoints:configure-failpoints)
           (lambda (string &key (package *package*))
             (let ((names '()))
               (dolist (part (uiop:split-string string :separator ";") (nreverse names))
                 (dolist (spec (failpoints:parse-failpoint-spec part :package package))
                   (apply #'failpoints:enable-failpoint spec)
                   (push (first spec) names))))))
     ("CONFIGURE-FAILPOINTS-ALL-OR-NOTHING"))
    ("a parsed :RETURN loses its values"
     (let ((old (fdefinition 'failpoints:parse-failpoint-spec)))
       (setf (fdefinition 'failpoints:parse-failpoint-spec)
             (lambda (string &rest keys)
               (mapcar (lambda (spec)
                         (if (and (consp (second spec)) (eq :return (first (second spec))))
                             (list* (first spec) '(:return) (cddr spec))
                             spec))
                       (apply old string keys)))))
     ("SPEC-IN-A-SCOPE" "PARSE-ACTIONS"))
    ("the environment variable is never read"
     (setf (fdefinition 'failpoints:configure-failpoints-from-environment)
           (lambda (&key variable package) (declare (ignore variable package)) nil))
     ("CONFIGURE-FROM-ENVIRONMENT"))
    ;; Recording and sweeps
    ("recorded hits have no restarts"
     (setf (fdefinition 'cl-failpoints::%hit-record)
           (lambda (name args) (list :name name :args (copy-list args) :restarts '())))
     ("RECORD-HITS" "RECORDED-RESTARTS-ARE-NAMED"))
    ("RECORD-FAILPOINT-HITS loses the thunk's values"
     (let ((old (fdefinition 'failpoints:record-failpoint-hits)))
       (setf (fdefinition 'failpoints:record-failpoint-hits)
             (lambda (thunk) (values (funcall old thunk) '()))))
     ("RECORD-WITH-CONFIGURED-FAILPOINT"))
    ("an injected failure has no index"
     (let ((old (fdefinition 'cl-failpoints::%injection)))
       (setf (fdefinition 'cl-failpoints::%injection)
             (lambda (inject name args index)
               (declare (ignore index))
               (funcall old inject name args nil))))
     ("SWEEP-FINDS-THE-BUG"))
    ("a sweep leaves out its last run"
     (let ((old (fdefinition 'failpoints:sweep-failpoints)))
       (setf (fdefinition 'failpoints:sweep-failpoints)
             (lambda (thunk &rest keys)
               (let ((report (apply old thunk keys)))
                 (setf (failpoints:sweep-report-runs report)
                       (butlast (failpoints:sweep-report-runs report)))
                 report))))
     ("SWEEP-FINDS-THE-BUG" "SWEEPS-OF-ANY-BATCH"))
    ("every run is reported as escaped"
     (let ((old (fdefinition 'cl-failpoints::%run-once)))
       (setf (fdefinition 'cl-failpoints::%run-once)
             (lambda (thunk reset check observer run)
               (let ((run (funcall old thunk reset check observer run)))
                 (setf (failpoints:sweep-run-outcome run) :escaped)
                 run))))
     ("SWEEP-HANDLED-FAILURES" "SWEEP-INJECT-ACTION-AND-FUNCTION" "SWEEP-DIVERGENCE"
      "SWEEP-REPORT-PRINTING"))
    (":ONLY is ignored"
     (let ((old (fdefinition 'failpoints:sweep-failpoints)))
       (setf (fdefinition 'failpoints:sweep-failpoints)
             (lambda (thunk &rest keys)
               (let ((keys (copy-list keys)))
                 (remf keys :only)
                 (apply old thunk keys)))))
     ("SWEEP-ONLY-AND-MAX-RUNS"))
    (":INJECT is ignored"
     (setf (fdefinition 'cl-failpoints::%injection)
           (lambda (inject name args index)
             (declare (ignore inject args))
             (list :error 'failpoints:injected-failure :name name :index index)))
     ("SWEEP-INJECT-ACTION-AND-FUNCTION"))
    ("NEW-SITES and INJECTED are never set"
     (let ((old (fdefinition 'failpoints:sweep-failpoints)))
       (setf (fdefinition 'failpoints:sweep-failpoints)
             (lambda (thunk &rest keys)
               (let ((report (apply old thunk keys)))
                 (dolist (run (failpoints:sweep-report-runs report) report)
                   (setf (failpoints:sweep-run-new-sites run) '()
                         (failpoints:sweep-run-injected run) t))))))
     ("SWEEP-DIVERGENCE"))
    ("the baseline isn't checked"
     (let ((old (fdefinition 'cl-failpoints::%run-once)))
       (setf (fdefinition 'cl-failpoints::%run-once)
             (lambda (thunk reset check observer run)
               (funcall old thunk reset (and (failpoints:sweep-run-index run) check) observer run))))
     ("SWEEP-BASELINE-PROBLEMS"))
    ("PRINT-SWEEP-REPORT prints nothing"
     (setf (fdefinition 'failpoints:print-sweep-report)
           (lambda (report &optional stream) (declare (ignore report stream)) (values)))
     ("SWEEP-REPORT-PRINTING"))
    ("a sweep leaves an observer behind"
     (let ((old (fdefinition 'failpoints:sweep-failpoints)))
       (setf (fdefinition 'failpoints:sweep-failpoints)
             (lambda (thunk &rest keys)
               (prog1 (apply old thunk keys)
                 (setf cl-failpoints::*observer* (constantly nil))))))
     ("SWEEP-LEAVES-NOTHING-ARMED"))
    ;; Coverage
    (":OFF counts as a trigger"
     (setf (fdefinition 'cl-failpoints::%hit)
           (lambda (site args body)
             (bt:with-recursive-lock-held (cl-failpoints::*lock*)
               (incf (cl-failpoints::site-hits site)))
             (flet ((perform (action)
                      (bt:with-recursive-lock-held (cl-failpoints::*lock*)
                        (incf (cl-failpoints::site-triggers site)))
                      (cl-failpoints::%perform (cl-failpoints::site-name site) action args body)))
               (let ((injected (and cl-failpoints::*observer*
                                    (funcall cl-failpoints::*observer* (cl-failpoints::site-name site) args))))
                 (when injected (return-from cl-failpoints::%hit (perform injected))))
               (let ((config (cl-failpoints::%find-config (cl-failpoints::site-name site))))
                 (if (and config (cl-failpoints::%fires-p config args))
                     (perform (cl-failpoints::config-action config))
                     (funcall body))))))
     ("COVERAGE-TRIGGERS" "ACTION-OFF"))
    ("a sweep's injections aren't counted as triggers"
     (setf (fdefinition 'cl-failpoints::%hit)
           (lambda (site args body)
             (bt:with-recursive-lock-held (cl-failpoints::*lock*)
               (incf (cl-failpoints::site-hits site)))
             (let ((injected (and cl-failpoints::*observer*
                                  (funcall cl-failpoints::*observer* (cl-failpoints::site-name site) args))))
               (when injected
                 (return-from cl-failpoints::%hit
                   (cl-failpoints::%perform (cl-failpoints::site-name site) injected args body))))
             (let ((config (cl-failpoints::%find-config (cl-failpoints::site-name site))))
               (if (and config (cl-failpoints::%fires-p config args))
                   (let ((action (cl-failpoints::config-action config)))
                     (unless (eq action :off)
                       (bt:with-recursive-lock-held (cl-failpoints::*lock*)
                         (incf (cl-failpoints::site-triggers site))))
                     (cl-failpoints::%perform (cl-failpoints::site-name site) action args body))
                   (funcall body)))))
     ("COVERAGE-OF-A-SWEEP"))
    ("a coverage report counts one hit too few"
     (let ((old (fdefinition 'failpoints:failpoint-coverage)))
       (setf (fdefinition 'failpoints:failpoint-coverage)
             (lambda (&rest keys)
               (let ((report (apply old keys)))
                 (dolist (entry (failpoints:coverage-report-entries report) report)
                   (setf (getf entry :hits) (max 0 (1- (getf entry :hits)))))))))
     ("COVERAGE-COUNTS-ANY-NUMBER-OF-CALLS" "COVERAGE-COUNTS-UNARMED-HITS" "COVERAGE-OTHER-THREADS"
      "FAILPOINT-COVERAGE-READS-CURRENT-COUNTS" "COVERAGE-NESTING"))
    (":PACKAGES is ignored"
     (let ((old (fdefinition 'failpoints:failpoint-coverage)))
       (setf (fdefinition 'failpoints:failpoint-coverage)
             (lambda (&key packages)
               (dolist (p packages) (or (find-package p) (error "No package named ~S." p)))
               (funcall old))))
     ("COVERAGE-PACKAGES"))
    ("a coverage measurement doesn't arm failpoints"
     (setf (fdefinition 'cl-failpoints::%rearm)
           (lambda ()
             (setf cl-failpoints::*armed* (plusp (hash-table-count cl-failpoints::*configs*)))))
     ("COVERAGE-OTHER-THREADS" "COVERAGE-COUNTS-UNARMED-HITS"))
    ("every coverage measurement resets the counts"
     (let ((old (fdefinition 'failpoints:call-with-failpoint-coverage)))
       (setf (fdefinition 'failpoints:call-with-failpoint-coverage)
             (lambda (thunk &rest keys)
               (failpoints:reset-failpoint-counts)
               (apply old thunk keys))))
     ("COVERAGE-NESTING"))
    ("FAILPOINT-COVERAGE resets the counts"
     (let ((old (fdefinition 'failpoints:failpoint-coverage)))
       (setf (fdefinition 'failpoints:failpoint-coverage)
             (lambda (&rest keys)
               (prog1 (apply old keys) (failpoints:reset-failpoint-counts)))))
     ("FAILPOINT-COVERAGE-READS-CURRENT-COUNTS"))
    ("PRINT-COVERAGE-REPORT prints nothing"
     (setf (fdefinition 'failpoints:print-coverage-report)
           (lambda (report &optional stream) (declare (ignore report stream)) (values)))
     ("COVERAGE-PRINTING"))))

(defun child-setup ()
  "Evals that load the library and the test framework in a child SBCL, but
not the tests, which the child compiles after the break."
  (list "(load (merge-pathnames \"quicklisp/setup.lisp\" (user-homedir-pathname)))"
        (format nil "(push ~S asdf:*central-registry*)" (namestring (uiop:getcwd)))
        "(ql:quickload '(\"cl-failpoints\" \"cl-falsify\" \"bordeaux-threads\" \"uiop\") :silent t)"))

(defun child-load-tests ()
  "Evals that compile and load the tests afresh in the child, letting
compilation warnings that a break causes through, so that the tests run and
record the break."
  (list "(let ((asdf:*compile-file-warnings-behaviour* :ignore)
      (asdf:*compile-file-failure-behaviour* :ignore))
  (handler-bind ((warning (function muffle-warning))
                 (error (lambda (c) (format t \"~&CHILD-ERROR ~S: ~A~%\" (type-of c) c))))
    (asdf:load-system \"cl-failpoints/tests\" :force '(\"cl-failpoints/tests\"))))"))

(defun child-script (break-form test-names)
  "Evals for a child SBCL: load, break, compile the tests, run TEST-NAMES,
print each verdict.  A BREAK-FORM of the form (:AFTER-TESTS FORM) runs FORM
after the tests are compiled instead."
  (let* ((*package* (find-package :cl-user))
         (after (and (consp break-form) (eq (first break-form) :after-tests)))
         (break-eval (format nil "(handler-bind ((warning (function muffle-warning))) ~S)"
                             (if after (second break-form) break-form))))
    (append (child-setup)
            (unless after (list break-eval))
            (child-load-tests)
            (when after (list break-eval))
            (list (format nil "(dolist (name (quote ~S))
  (let ((test (find-symbol name \"CL-FAILPOINTS/TESTS\")))
    (format t \"~~%VERDICT ~~A ~~A~~%\" name
            (if test
                (cl-falsify:result-verdict
                 (first (cl-falsify:report-results (cl-falsify:run test :print nil))))
                \"NO-SUCH-TEST\"))))" test-names)
                  "(uiop:quit 0)"))))

(defun run-child (evals)
  "Run a fresh SBCL with EVALS, returning everything it printed."
  (uiop:run-program (list* (namestring sb-ext:*runtime-pathname*)
                           "--noinform" "--non-interactive" "--no-userinit"
                           (loop for e in evals append (list "--eval" e)))
                    :output :string :error-output :output :ignore-error-status t))

(defun verdicts (output)
  "The VERDICT lines of OUTPUT, without their prefix."
  (with-input-from-string (in output)
    (loop for line = (read-line in nil) while line
          when (and (> (length line) 8) (string= "VERDICT " line :end2 8))
            collect (subseq line 8))))

;;; With the environment variable BREAKS set, only the breaks whose
;;; descriptions contain its value run, and the check that every test is
;;; aimed at is left out.

(let* ((failures 0) (n 0) (checks 0)
       (only (let ((value (uiop:getenv "BREAKS"))) (and value (plusp (length value)) value)))
       (breaks (if only
                   (remove-if-not (lambda (b) (search only (first b) :test #'char-equal)) *breaks*)
                   *breaks*))
       (all-tests (remove-if #'cl-falsify:test-pending
                             (cl-falsify:list-tests 'cl-failpoints/tests:all)))
       (untargeted (set-difference (mapcar (lambda (test) (symbol-name (cl-falsify:test-name test)))
                                           all-tests)
                                   (loop for b in *breaks* append (third b))
                                   :test #'string=)))
  (when (and untargeted (not only))
    (format t "~&No break is aimed at: ~{~A~^, ~}~%" untargeted)
    (incf failures))
  (dolist (b breaks)
    (destructuring-bind (description form tests) b
      (incf n)
      (incf checks (length tests))
      (let* ((output (run-child (child-script form tests)))
             (vs (verdicts output))
             (caught (and (= (length vs) (length tests))
                          (every (lambda (v) (search "FALSIFIED" v)) vs))))
        (unless caught (incf failures))
        (format t "~&~:[NOT CAUGHT~;caught    ~]  ~A~%~{            ~A~%~}" caught description vs)
        (unless vs
          (format t "~&            no verdicts; the child's errors:~%")
          (with-input-from-string (in output)
            (loop for line = (read-line in nil) while line
                  when (or (search "CHILD-ERROR" line) (search "Unhandled" line) (search "error" line))
                    do (format t "            ~A~%" line))))
        (finish-output))))
  (let* ((output (run-child (append (child-setup) (child-load-tests)
                                    (list "(format t \"~&VERDICT all ~A~%\" (cl-falsify:report-passed-p (cl-falsify:run (quote cl-failpoints/tests:all) :print nil)))"
                                          "(uiop:quit 0)"))))
         (clean (equal (verdicts output) '("all T"))))
    (format t "~&~D of ~D breaks caught (~D test verdicts); unbroken suite ~:[FAILED~;passes~]~%"
            (- n failures) n checks clean)
    (uiop:quit (if (and clean (zerop failures)) 0 1))))
