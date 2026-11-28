;;;; tests/env.lisp — configuration strings and the environment variable.

(in-package #:cl-failpoints/tests)

#+sbcl (eval-when (:compile-toplevel :load-toplevel :execute) (require :sb-posix))

(defun parse (string)
  (fp:parse-failpoint-spec string :package '#:cl-failpoints/tests))

(defun spec-error (string)
  "The INVALID-FAILPOINT-SPEC that parsing STRING signals, or NIL."
  (handler-case (progn (parse string) nil)
    (fp:invalid-failpoint-spec (e) e)))

(defun error-position (string)
  (let ((e (spec-error string)))
    (and e (fp:invalid-failpoint-spec-position e))))

(define-test env
  :parent cl-failpoints/tests)

(define-test parse-actions
  :parent env
  (is equal '((test/plain :off)) (parse "test/plain=off"))
  (is equal '((test/plain :break)) (parse "test/plain = BREAK"))
  (is equal '((test/plain (:error disk-full :path "/x")))
      (parse "test/plain=error(disk-full, :path, \"/x\")"))
  (is equal '((test/plain (:error "Boom ~A" 7))) (parse "test/plain=error(\"Boom ~A\", 7)"))
  (is equal '((test/plain (:signal notice))) (parse "test/plain=signal(notice)"))
  (is equal '((test/plain (:warn "careful"))) (parse "test/plain=warn(\"careful\")"))
  (is equal '((test/plain (:return 1 -2 3/4 :k nil))) (parse "test/plain=return(1, -2, 3/4, :k, nil)"))
  (is equal '((test/plain (:return))) (parse "test/plain=return()"))
  (is equal '((test/plain (:sleep 0.5d0))) (parse "test/plain=sleep(0.5)"))
  (is equal '((test/plain (:call list))) (parse "test/plain=call(cl:list)"))
  (is equal '((test/plain (:invoke-restart use-value 7))) (parse "test/plain=invoke-restart(use-value,7)")))

(define-test parse-modifiers
  :parent env
  (is equal '((test/plain (:return :x) :times 3)) (parse "test/plain=3*return(:x)"))
  (is equal '((test/plain (:return :x) :after 2)) (parse "test/plain=2>return(:x)"))
  (is equal '((test/plain (:return :x) :probability 1/10)) (parse "test/plain=10%return(:x)"))
  (is equal '((test/plain (:return :x) :probability 0.125d0)) (parse "test/plain=12.5%return(:x)"))
  (is equal '((test/plain :off :after 2 :probability 1/2 :times 1))
      (parse "test/plain=2>50%1*off")))

(define-test parse-entries
  :parent env
  (is equal '() (parse ""))
  (is equal '() (parse " ; ;"))
  (is equal '((test/plain :off) (test/two-values (:return 1)))
      (parse " test/plain=off ; test/two-values = return(1) ;"))
  ;; Separators inside strings are just characters.
  (is equal '((test/plain (:error "a;b,c)\"d")))
      (parse "test/plain=error(\"a;b,c)\\\"d\")")))

(define-test parse-names
  :parent env
  ;; Bare names find a registered site from any package.
  (is equal '((test/plain :off))
      (fp:parse-failpoint-spec "TEST/PLAIN=off" :package '#:cl-user))
  ;; Qualified names, internal or external.
  (is equal '((test/plain :off)) (parse "cl-failpoints/tests::test/plain=off"))
  (is equal '((test/plain :off)) (parse "cl-failpoints/tests:test/plain=off"))
  ;; A name with no site yet resolves to an existing symbol in PACKAGE.
  (is equal '((test/not-yet-loaded :off)) (parse "test/not-yet-loaded=off"))
  ;; Ambiguous bare names must be qualified.
  (let ((other (or (find-package '#:cl-failpoints/tests-other)
                   (make-package '#:cl-failpoints/tests-other :use '()))))
    (fp::ensure-site (intern "TEST/DUP" other) nil nil)
    (fp::ensure-site 'test/dup nil nil)
    (let ((e (spec-error "test/dup=off")))
      (true e)
      (true (search "ambiguous" (fp:invalid-failpoint-spec-reason e))))
    (is equal '((test/dup :off)) (parse "cl-failpoints/tests::test/dup=off"))))

(define-test parse-errors
  :parent env
  ;; Positions point at the offending token.
  (is = 11 (error-position "test/plain off"))
  (is = 11 (error-position "test/plain=explode"))
  (is = 13 (error-position "test/plain=2>explode"))
  (is = 0 (error-position "no-such-failpoint-xyz=off"))
  (is = 17 (error-position "test/plain=error(no-such-condition-xyz)"))
  (is = 23 (error-position "test/plain=return(1, 2 3)"))
  (true (error-position "test/plain=return(1"))
  (true (error-position "test/plain=error(\"unterminated"))
  (true (error-position "test/plain=off test/two-values=off"))
  (true (error-position "test/plain=off; test/plain=break"))
  (true (error-position "test/plain=off(1)"))
  (true (error-position "test/plain=150%off"))
  (true (error-position "test/plain=1.5*off"))
  (true (error-position "test/plain=1*1*off"))
  (true (error-position "test/plain=sleep(-1)"))
  (true (error-position "test/plain=error()"))
  (true (error-position "no-such-package-xyz::foo=off"))
  (true (error-position "test/plain=return(cl:::list)"))
  ;; The report shows the spec and a caret under the position.
  (let ((text (princ-to-string (spec-error "test/plain=explode"))))
    (true (search "position 11" text))
    (true (search (format nil "test/plain=explode~%             ^") text))))

(define-test parse-is-inert
  :parent env
  ;; Nothing is evaluated, and unknown symbols are not interned.
  (let ((*read-eval* t))
    (true (error-position "test/plain=return(#.(error \"evaluated\"))")))
  (true (error-position "test/plain=return(surely-not-interned-xyzzy)"))
  (false (find-symbol "SURELY-NOT-INTERNED-XYZZY" '#:cl-failpoints/tests))
  (true (error-position "test/plain=return(1e)"))
  (false (find-symbol "1E" '#:cl-failpoints/tests)))

(define-test configure-failpoints
  :parent env
  (clean
    (is equal '(test/plain test/two-values)
        (fp:configure-failpoints "test/plain=1*return(:x); test/two-values=return(:y)"
                                 :package '#:cl-failpoints/tests))
    (is equal '(:fired :normal) (run-n 2 #'plain-site))
    (is eq :y (two-values))
    ;; All or nothing: a bad entry enables nothing.
    (fp:disable-all-failpoints)
    (fail (fp:configure-failpoints "test/plain=off; test/two-values=explode"
                                   :package '#:cl-failpoints/tests)
        'fp:invalid-failpoint-spec)
    (is eq nil (fp:failpoint-enabled-p 'test/plain))))

(define-test spec-with-scope
  :parent env
  (clean
    (is eq :x (fp:call-with-failpoints (parse "test/plain=return(:x)") #'plain-site))))

(define-test configure-from-environment
  :parent env
  (clean
    (is eq nil (fp:configure-failpoints-from-environment
                :variable "CL_FAILPOINTS_TEST_SURELY_UNSET"))
    #+sbcl
    (unwind-protect
         (progn
           (sb-posix:setenv "CL_FAILPOINTS_TEST" "  " 1)
           (is eq nil (fp:configure-failpoints-from-environment :variable "CL_FAILPOINTS_TEST"))
           (sb-posix:setenv "CL_FAILPOINTS_TEST" "test/plain=return(:env)" 1)
           (is equal '(test/plain)
               (fp:configure-failpoints-from-environment :variable "CL_FAILPOINTS_TEST"))
           (is eq :env (plain-site)))
      (sb-posix:unsetenv "CL_FAILPOINTS_TEST"))))
