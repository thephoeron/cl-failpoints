;;;; tests/api.lisp -- the package, the system and the documentation.

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

(in-package #:cl-failpoints/tests)

(defparameter +exports+
  '("FAILPOINT" "LIST-FAILPOINTS" "FIND-FAILPOINT" "RESET-FAILPOINT-COUNTS"
    "ENABLE-FAILPOINT" "DISABLE-FAILPOINT" "DISABLE-ALL-FAILPOINTS"
    "FAILPOINT-ENABLED-P" "INVALID-FAILPOINT-ACTION" "WITH-FAILPOINTS"
    "CALL-WITH-FAILPOINTS" "INVALID-FAILPOINT-ACTION-ACTION"
    "PARSE-FAILPOINT-SPEC" "CONFIGURE-FAILPOINTS"
    "CONFIGURE-FAILPOINTS-FROM-ENVIRONMENT" "INVALID-FAILPOINT-SPEC"
    "INVALID-FAILPOINT-SPEC-SPEC" "INVALID-FAILPOINT-SPEC-POSITION"
    "INVALID-FAILPOINT-SPEC-REASON" "RECORD-FAILPOINT-HITS" "SWEEP-FAILPOINTS"
    "INJECTED-FAILURE" "INJECTED-FAILURE-NAME" "INJECTED-FAILURE-INDEX"
    "SWEEP-REPORT" "SWEEP-REPORT-BASELINE" "SWEEP-REPORT-HITS"
    "SWEEP-REPORT-RUNS" "SWEEP-REPORT-FAILURES" "PRINT-SWEEP-REPORT"
    "SWEEP-RUN" "SWEEP-RUN-INDEX" "SWEEP-RUN-NAME" "SWEEP-RUN-ARGS"
    "SWEEP-RUN-RESTARTS" "SWEEP-RUN-INJECTED" "SWEEP-RUN-OUTCOME"
    "SWEEP-RUN-CONDITION" "SWEEP-RUN-CHECK" "SWEEP-RUN-CHECK-CONDITION"
    "SWEEP-RUN-NEW-SITES" "FAILPOINT-COVERAGE" "WITH-FAILPOINT-COVERAGE"
    "CALL-WITH-FAILPOINT-COVERAGE" "COVERAGE-REPORT" "COVERAGE-REPORT-ENTRIES"
    "PRINT-COVERAGE-REPORT" "COVERAGE-SITES" "COVERAGE-REACHED"
    "COVERAGE-UNREACHED" "COVERAGE-TRIGGERED" "COVERAGE-UNTRIGGERED"
    "*FAILPOINT-SEED*" "SEED-FAILPOINTS")
  "The names of the symbols cl-failpoints 0.0.1 exports, which later
versions keep.")

(defparameter +types+
  '("INVALID-FAILPOINT-ACTION" "INVALID-FAILPOINT-SPEC" "INJECTED-FAILURE"
    "SWEEP-REPORT" "SWEEP-RUN" "COVERAGE-REPORT")
  "The exported names of condition types and structure types.")

(defun exported (name)
  "The external symbol NAME of CL-FAILPOINTS, or NIL."
  (multiple-value-bind (symbol status) (find-symbol name '#:cl-failpoints)
    (and (eq status :external) symbol)))

(defun semantic-version-p (string)
  "True when STRING is a Semantic Versioning 2.0.0 core version,
MAJOR.MINOR.PATCH, with no leading zeros."
  (flet ((part-p (part)
           (and (plusp (length part))
                (every #'digit-char-p part)
                (or (= 1 (length part)) (char/= #\0 (char part 0))))))
    (and (stringp string)
         (let ((parts (loop with start = 0
                            for dot = (position #\. string :start start)
                            collect (subseq string start dot)
                            while dot do (setf start (1+ dot)))))
           (and (= 3 (length parts)) (every #'part-p parts))))))

(deftest exports-are-the-published-api
    (:suite api :claim "CL-FAILPOINTS exports exactly the 54 symbols of 0.0.1, under the nickname FAILPOINTS too")
  (let ((external '()))
    (do-external-symbols (s '#:cl-failpoints) (push (symbol-name s) external))
    (expect-equal (sort (copy-list +exports+) #'string<) (sort external #'string<)))
  (expect (eq (find-package '#:cl-failpoints) (find-package '#:failpoints))))

(defstruct (docstring-probe (:constructor nil) (:copier nil) (:predicate nil))
  "A structure whose one accessor is given a docstring, to see whether this
Lisp keeps it."
  (slot nil))

(setf (documentation 'docstring-probe-slot 'function) "A docstring this Lisp may drop.")

(defun keeps-accessor-docstrings-p ()
  "True when this Lisp keeps a docstring set on a structure accessor.  The
standard lets an implementation drop docstrings (CLHS DOCUMENTATION); ECL
21.2.1 drops these."
  (stringp (documentation 'docstring-probe-slot 'function)))

(defun structure-accessor-name-p (name)
  "True when NAME is the name of an exported structure accessor."
  (some (lambda (prefix) (and (> (length name) (length prefix))
                              (string= prefix name :end2 (length prefix))))
        '("SWEEP-RUN-" "SWEEP-REPORT-" "COVERAGE-REPORT-")))

(deftest operators-are-defined-and-documented
    (:suite api :claim "Every exported name that isn't a type or the seed variable names a function or macro with a docstring, structure accessors included where this Lisp keeps their docstrings")
  (observe :keeps-accessor-docstrings (keeps-accessor-docstrings-p))
  (dolist (name +exports+)
    (unless (or (member name +types+ :test #'string=) (string= name "*FAILPOINT-SEED*"))
      (let ((symbol (exported name)))
        (expect (fboundp symbol) (format nil "~A is fbound" name))
        (when (or (keeps-accessor-docstrings-p)
                  (not (structure-accessor-name-p name))
                  (string= name "SWEEP-REPORT-FAILURES"))
          (expect (stringp (documentation symbol 'function))
                  (format nil "~A has a docstring" name)))))))

(deftest types-and-variable-are-documented
    (:suite api :claim "The exported types are classes with docstrings, and *FAILPOINT-SEED* is a bound, documented integer")
  (dolist (name +types+)
    (let ((symbol (exported name)))
      (expect (find-class symbol nil) (format nil "~A is a class" name))
      (expect (stringp (documentation symbol 'type)) (format nil "~A has a docstring" name))))
  (expect (integerp failpoints:*failpoint-seed*))
  (expect (stringp (documentation 'failpoints:*failpoint-seed* 'variable))))

(deftest system-is-well-formed
    (:suite api :claim "The system has a Semantic Versioning version, the MIT licence, and depends on bordeaux-threads and uiop only")
  (let ((system (asdf:find-system "cl-failpoints")))
    (expect (semantic-version-p (asdf:component-version system)))
    (expect-equal "MIT" (asdf:system-license system))
    (expect-equal '("bordeaux-threads" "uiop")
                  (sort (mapcar #'string-downcase (asdf:system-depends-on system)) #'string<))
    (expect (stringp (asdf:system-description system)))))

(deftest threads-are-available
    (:suite api :claim "This Lisp has threads, which the per-thread tests need")
  (expect bt:*supports-threads-p*)
  (expect (in-thread (constantly t))))
