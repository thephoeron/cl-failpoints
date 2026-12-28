;;;; tests/env.lisp -- configuration strings and the environment variable.

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

(in-package #:cl-failpoints/tests)

(defun parse (string)
  "Parse STRING with this package for bare symbols."
  (failpoints:parse-failpoint-spec string :package '#:cl-failpoints/tests))

(defun spec-error (string)
  "The INVALID-FAILPOINT-SPEC that parsing STRING signals, or NIL."
  (handler-case (progn (parse string) nil)
    (failpoints:invalid-failpoint-spec (e) e)))

(defun error-position (string)
  "Where parsing STRING fails, or NIL if it doesn't."
  (let ((e (spec-error string)))
    (and e (failpoints:invalid-failpoint-spec-position e))))

(deftest parse-actions
    (:suite env :claim "Each action name parses to its action, with its arguments as numbers, strings and symbols")
  (expect-equal '((test/plain :off)) (parse "test/plain=off"))
  (expect-equal '((test/plain :break)) (parse "test/plain = BREAK"))
  (expect-equal '((test/plain (:error disk-full :path "/x")))
                (parse "test/plain=error(disk-full, :path, \"/x\")"))
  (expect-equal '((test/plain (:error "Boom ~A" 7))) (parse "test/plain=error(\"Boom ~A\", 7)"))
  (expect-equal '((test/plain (:signal notice))) (parse "test/plain=signal(notice)"))
  (expect-equal '((test/plain (:warn "careful"))) (parse "test/plain=warn(\"careful\")"))
  (expect-equal '((test/plain (:return 1 -2 3/4 :k nil))) (parse "test/plain=return(1, -2, 3/4, :k, nil)"))
  (expect-equal '((test/plain (:return))) (parse "test/plain=return()"))
  (expect-equal '((test/plain (:sleep 0.5d0))) (parse "test/plain=sleep(0.5)"))
  (expect-equal '((test/plain (:return 1d-3 -1d3 1.5d2))) (parse "test/plain=return(1e-3, -1e+3, 1.5e2)"))
  (expect-equal '((test/plain (:call list))) (parse "test/plain=call(cl:list)"))
  (expect-equal '((test/plain (:invoke-restart use-value 7))) (parse "test/plain=invoke-restart(use-value,7)")))

(deftest parse-modifiers
    (:suite env :claim "N>, N% and N* parse to :AFTER, :PROBABILITY as a fraction, and :TIMES, in that order")
  (expect-equal '((test/plain (:return :x) :times 3)) (parse "test/plain=3*return(:x)"))
  (expect-equal '((test/plain (:return :x) :after 2)) (parse "test/plain=2>return(:x)"))
  (expect-equal '((test/plain (:return :x) :probability 1/10)) (parse "test/plain=10%return(:x)"))
  (expect-equal '((test/plain (:return :x) :probability 0.125d0)) (parse "test/plain=12.5%return(:x)"))
  (expect-equal '((test/plain :off :after 2 :probability 1/2 :times 1))
                (parse "test/plain=2>50%1*off")))

(deftest parse-entries
    (:suite env :claim "Entries are separated by semicolons; empty entries and whitespace are ignored; separators in strings are characters")
  (expect-equal '() (parse ""))
  (expect-equal '() (parse " ; ;"))
  (expect-equal '((test/plain :off) (test/two-values (:return 1)))
                (parse " test/plain=off ; test/two-values = return(1) ;"))
  (expect-equal '((test/plain (:error "a;b,c)\"d"))) (parse "test/plain=error(\"a;b,c)\\\"d\")"))
  (expect-equal '((test/plain :off) (test/two-values :off))
                (parse (format nil "test/plain=off;~C~Ctest/two-values=off~C" #\Return #\Newline #\Tab))
                :description "carriage returns, newlines and tabs are whitespace"))

(deftest parse-names
    (:suite env :claim "Bare names find a registered site from any package; qualified names find their symbol; ambiguous bare names are refused")
  (expect-equal '((test/plain :off))
                (failpoints:parse-failpoint-spec "TEST/PLAIN=off" :package '#:cl-user))
  (expect-equal '((test/plain :off)) (parse "cl-failpoints/tests::test/plain=off"))
  (expect-equal '((test/plain :off)) (parse "cl-failpoints/tests:test/plain=off"))
  (expect-equal '((test/not-yet-loaded :off)) (parse "test/not-yet-loaded=off"))
  (let ((other (other-package)))
    (cl-failpoints::ensure-site (intern "TEST/DUP" other) nil nil)
    (cl-failpoints::ensure-site 'test/dup nil nil)
    (let ((e (spec-error "test/dup=off")))
      (expect e)
      (expect (search "ambiguous" (failpoints:invalid-failpoint-spec-reason e))))
    (expect-equal '((test/dup :off)) (parse "cl-failpoints/tests::test/dup=off"))))

(deftest parse-errors-point-at-the-token
    (:suite env :claim "A malformed spec signals INVALID-FAILPOINT-SPEC at the offending token, and its report shows a caret there")
  (expect-equal 11 (error-position "test/plain off"))
  (expect-equal 11 (error-position "test/plain=explode"))
  (expect-equal 13 (error-position "test/plain=2>explode"))
  (expect-equal 0 (error-position "no-such-failpoint-xyz=off"))
  (expect-equal 17 (error-position "test/plain=error(no-such-condition-xyz)"))
  (expect-equal 23 (error-position "test/plain=return(1, 2 3)"))
  (dolist (bad '("test/plain=return(1" "test/plain=error(\"unterminated" "test/plain=error(\"a\\"
                 "test/plain=off test/two-values=off" "test/plain=off; test/plain=break"
                 "test/plain=off(1)" "test/plain=150%off" "test/plain=1.5*off" "test/plain=1*1*off"
                 "test/plain=sleep(-1)" "test/plain=error()" "no-such-package-xyz::foo=off"
                 "test/plain=return(cl:::list)" "test/plain=return(:)" "test/plain=return(cl:)"
                 "test/plain=" "=off" "test/plain=return(1,)" "test/plain=return(1.)"
                 "test/plain=return(1.e5)"))
    (expect (error-position bad) bad))
  (let ((e (spec-error "test/plain=explode")))
    (expect-equal "test/plain=explode" (failpoints:invalid-failpoint-spec-spec e))
    (expect (search "unknown action" (failpoints:invalid-failpoint-spec-reason e)))
    (let ((text (princ-to-string e)))
      (expect (search "position 11" text))
      (expect (search (format nil "test/plain=explode~%             ^") text)))))

(deftest unrepresentable-numbers
    (:suite env :claim "A number token the reader can't turn into a number signals INVALID-FAILPOINT-SPEC at the token, in a value or a modifier (fixed in 0.0.2)")
  (expect-equal 18 (error-position "test/plain=return(1/0)"))
  (expect-equal 11 (error-position "test/plain=1/0>off"))
  (expect-equal 11 (error-position "test/plain=1e99999%off")))

(deftest parse-is-inert
    (:suite env :claim "Parsing evaluates nothing and interns no symbol but keywords")
  (let ((*read-eval* t))
    (expect (error-position "test/plain=return(#.(error \"evaluated\"))")))
  (expect (error-position "test/plain=return(surely-not-interned-xyzzy)"))
  (expect (not (find-symbol "SURELY-NOT-INTERNED-XYZZY" '#:cl-failpoints/tests)))
  (expect (error-position "test/plain=return(1e)"))
  (expect (not (find-symbol "1E" '#:cl-failpoints/tests))))

(defparameter +spec-pieces+
  '(("test/plain" "test/two-values" "cl-failpoints/tests::test/plain" "x" "" ":k" "cl:::list")
    ("=" " = " "" "==")
    ("" "2>" "50%" "3*" "1/0>" "0/0%" "1e99999%" "150%" "-1*" "1.5>" "2>2>" "1e-3%")
    ("off" "break" "error" "return" "sleep" "call" "invoke-restart" "explode" "")
    ("" "()" "(" ")" "(1" "(1/0)" "(1e99999)" "(:k, \"s\")" "(\"a\\" "(cl:list, 3/4)" "(#.x)"
     "(1,,2)" "(-0.5e+2)" "(surely-not-interned-xyzzy)")
    ("" ";" "; test/plain=off" ";;" "(" "\""))
  "Pieces of configuration strings, one list for each part of an entry, in
order: names, equals signs, modifiers, actions, argument lists, and what
follows.  Many are malformed on purpose.")

(defun spec-strings ()
  "Configuration strings built from one piece of each part of +SPEC-PIECES+,
with up to two characters then replaced by characters of the grammar:
mostly malformed, often in their numbers."
  (make-generator
   (lambda (prng)
     (let* ((alphabet "test/plain=offreturn()\",;:>%*+-./1234567890eE #\\")
            (text (apply #'concatenate 'string
                         (mapcar (lambda (choices) (nth (prng-below prng (length choices)) choices))
                                 +spec-pieces+))))
       (when (plusp (length text))
         (dotimes (i (prng-below prng 3))
           (setf (char text (prng-below prng (length text)))
                 (char alphabet (prng-below prng (length alphabet))))))
       text))
   "configuration strings, mostly malformed"))

(defun count-symbols (package)
  "How many symbols PACKAGE has, its own and inherited."
  (let ((n 0)) (do-symbols (s package n) (declare (ignore s)) (incf n))))

(deftest hostile-specs-fail-cleanly
    (:suite env :trials 300 :evidence (:max-failure-rate 1/100)
     :claim "Any string either parses to a list of specs or signals INVALID-FAILPOINT-SPEC, never another condition, and interns nothing in the package it reads bare names in")
  (with-factors ((text (spec-strings)))
    ;; A fresh, empty package for each trial, so that a symbol a failed
    ;; trial interned can't hide the same fault when the trial is replayed.
    (let* ((package (make-package (symbol-name (gensym "CL-FAILPOINTS-HOSTILE-")) :use '()))
           (outcome (unwind-protect
                         (handler-case
                             (progn (failpoints:parse-failpoint-spec text :package package) :parsed)
                           (failpoints:invalid-failpoint-spec () :invalid)
                           (serious-condition (c) (type-of c)))
                      (observe :interned (count-symbols package))
                      (expect-equal 0 (count-symbols package) :description "nothing was interned")
                      (delete-package package))))
      (observe :outcome outcome)
      (expect (member outcome '(:parsed :invalid)) (format nil "~S gave ~S" text outcome)))))

(deftest written-specs-read-back
    (:suite env :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A spec written with any modifiers and a :RETURN of integers and keywords parses back to that spec")
  (with-factors ((after (maybe (integers 0 50)))
                 (percent (maybe (integers 0 100)))
                 (times (maybe (integers 0 50)))
                 (return-values (list-of (one-of '(0 1 -7 42 :a :key)) :max-length 4)))
    (let ((text (format nil "test/plain=~@[~D>~]~@[~D%~]~@[~D*~]return(~{~(~S~)~^, ~})"
                        after percent times return-values)))
      (observe :text text)
      (expect-equal (list (list* 'test/plain (cons :return return-values)
                                 (append (and after (list :after after))
                                         (and percent (list :probability (/ percent 100)))
                                         (and times (list :times times)))))
                    (parse text)))))

(deftest configure-failpoints-all-or-nothing
    (:suite env :claim "CONFIGURE-FAILPOINTS enables every spec globally and returns the names, or enables nothing if any spec is bad")
  (expect-equal '(test/plain test/two-values)
                (failpoints:configure-failpoints "test/plain=1*return(:x); test/two-values=return(:y)"
                                                 :package '#:cl-failpoints/tests))
  (expect-equal '(:fired :normal) (run-n 2 #'plain-site))
  (expect-equal :y (two-values))
  (failpoints:disable-all-failpoints)
  (expect-signals failpoints:invalid-failpoint-spec
                  (failpoints:configure-failpoints "test/plain=off; test/two-values=explode"
                                                   :package '#:cl-failpoints/tests))
  (expect-equal nil (failpoints:failpoint-enabled-p 'test/plain))
  (expect-signals error (failpoints:parse-failpoint-spec "x=off" :package '#:no-such-package-xyz)))

(deftest spec-in-a-scope
    (:suite env :claim "A parsed spec can be passed straight to CALL-WITH-FAILPOINTS")
  (expect-equal :x (failpoints:call-with-failpoints (parse "test/plain=return(:x)") #'plain-site)))

(defun set-environment-variable (name value)
  "Set the environment variable NAME to VALUE with UIOP, returning true, or
return NIL where UIOP can't set one on this Lisp (ABCL, for one)."
  (handler-case (progn (setf (uiop:getenv name) value) t)
    (error () nil)))

(deftest configure-from-environment
    (:suite env :claim "CONFIGURE-FAILPOINTS-FROM-ENVIRONMENT does nothing for an unset or blank variable, and configures from a set one (skipped where UIOP can't set variables)")
  (expect-equal nil (failpoints:configure-failpoints-from-environment
                     :variable "CL_FAILPOINTS_TEST_SURELY_UNSET"))
  (unless (set-environment-variable "CL_FAILPOINTS_TEST" "  ")
    (skip-trial))
  (unwind-protect
       (progn
         (expect-equal nil (failpoints:configure-failpoints-from-environment
                            :variable "CL_FAILPOINTS_TEST"))
         (set-environment-variable "CL_FAILPOINTS_TEST" "test/plain=return(:env)")
         (expect-equal '(test/plain)
                       (failpoints:configure-failpoints-from-environment
                        :variable "CL_FAILPOINTS_TEST" :package '#:cl-failpoints/tests))
         (expect-equal :env (plain-site)))
    (set-environment-variable "CL_FAILPOINTS_TEST" "")))
