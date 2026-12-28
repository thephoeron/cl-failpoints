;;;; tests/core.lisp -- sites, actions, modifiers and the generator.

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

(in-package #:cl-failpoints/tests)

;;; Registry and macro

(deftest registry-describes-sites
    (:suite core :claim "FIND-FAILPOINT and LIST-FAILPOINTS describe a loaded site by its name, docstring, file and action, and know no other")
  (let ((site (site-entry 'test/write-block)))
    (expect site)
    (expect-equal "Writing one block." (getf site :documentation))
    (expect (search "suite" (first (getf site :files))) "the file that holds the FAILPOINT form")
    (expect-equal nil (getf site :action)))
  (let ((names (mapcar (lambda (p) (getf p :name)) (failpoints:list-failpoints))))
    (expect (member 'test/plain names))
    (expect-equal names (sort (copy-list names) #'string<
                              :key (lambda (n) (format nil "~A::~A"
                                                       (let ((p (symbol-package n)))
                                                         (if p (package-name p) ""))
                                                       (symbol-name n))))
                  :description "sorted by package and name"))
  (expect-equal nil (failpoints:find-failpoint 'test/never-defined)))

(deftest unarmed-sites-cost-nothing
    (:suite core :claim "With nothing enabled, a site runs its body, evaluates no context arguments and counts no hit")
  (setf *evaluated* 0)
  (expect-equal '(:wrote 1) (write-block 1))
  (expect-values '(1 2) (two-values))
  (expect-equal 0 *evaluated*)
  (expect-equal 0 (hits-of 'test/write-block)))

(deftest docstring-only-with-more-forms
    (:suite core :claim "A lone string body is the value, not a docstring, as in DEFUN")
  (expect-equal "just a value" (failpoints:failpoint test/string-body "just a value")))

(deftest compiled-out
    (:suite core :claim "With :CL-FAILPOINTS-DISABLE in *FEATURES*, FAILPOINT expands to PROGN of its body, without its docstring")
  (let ((*features* (cons :cl-failpoints-disable *features*)))
    (expect-equal '(progn (foo)) (macroexpand-1 '(failpoints:failpoint (x/y 1 2) (foo))))
    (expect-equal '(progn (foo)) (macroexpand-1 '(failpoints:failpoint x/y "doc" (foo))))))

(deftest bad-site-names
    (:suite core :claim "FAILPOINT refuses NIL, strings and other non-symbols as names, at macroexpansion")
  (expect-signals error (macroexpand-1 '(failpoints:failpoint (nil) 1)))
  (expect-signals error (macroexpand-1 '(failpoints:failpoint ("name") 1)))
  (expect-signals error (macroexpand-1 '(failpoints:failpoint 3 1))))

;;; Actions

(deftest action-error
    (:suite core :claim ":ERROR signals its condition with its arguments, counting one hit and one trigger")
  (failpoints:enable-failpoint 'test/write-block '(:error disk-full :path "/x"))
  (expect-equal "/x" (handler-case (write-block 1) (disk-full (e) (disk-full-path e))))
  (failpoints:enable-failpoint 'test/plain '(:error "Boom ~A" 7))
  (expect-equal "Boom 7" (handler-case (plain-site) (simple-error (e) (princ-to-string e))))
  (let ((site (site-entry 'test/write-block)))
    (expect-equal 1 (getf site :hits))
    (expect-equal 1 (getf site :triggers))
    (expect-equal '(:error disk-full :path "/x") (getf site :action))))

(deftest action-signal
    (:suite core :claim ":SIGNAL signals its condition; when nobody handles it, the body runs")
  (failpoints:enable-failpoint 'test/plain '(:signal notice))
  (expect-equal :normal (plain-site))
  (expect-equal :caught (handler-case (plain-site) (notice () :caught))))

(deftest action-warn
    (:suite core :claim ":WARN warns, then runs the body")
  (failpoints:enable-failpoint 'test/plain '(:warn "careful"))
  (let ((warned nil))
    (expect-equal :normal (handler-bind ((warning (lambda (w) (setf warned t) (muffle-warning w))))
                            (plain-site)))
    (expect warned)))

(deftest action-return
    (:suite core :claim ":RETURN skips the body and returns its values, none included")
  (failpoints:enable-failpoint 'test/two-values '(:return :a :b :c))
  (expect-values '(:a :b :c) (two-values))
  (failpoints:enable-failpoint 'test/two-values '(:return))
  (expect-values '() (two-values)))

(deftest action-sleep
    (:suite core :claim ":SLEEP waits about as long as asked, then runs the body")
  (failpoints:enable-failpoint 'test/plain '(:sleep 0.05))
  (let ((start (get-internal-real-time)))
    (expect-equal :normal (plain-site))
    (expect (>= (- (get-internal-real-time) start) (* 0.04 internal-time-units-per-second)))))

(deftest action-call
    (:suite core :claim ":CALL returns what its function returns when applied to the context arguments")
  (setf *evaluated* 0)
  (failpoints:enable-failpoint 'test/write-block (list :call (lambda (key n) (list :called key n))))
  (expect-equal '(:called 9 1) (write-block 9))
  (failpoints:enable-failpoint 'test/plain '(:call list))
  (expect-equal '() (plain-site)))

(deftest action-invoke-restart
    (:suite core :claim ":INVOKE-RESTART invokes its restart with its arguments, and signals CONTROL-ERROR when there is none")
  (failpoints:enable-failpoint 'test/plain '(:invoke-restart use-value 7))
  (expect-equal 7 (restart-case (plain-site) (use-value (v) v)))
  (expect-signals control-error (plain-site)))

(deftest action-break
    (:suite core :claim ":BREAK enters the debugger, and the body runs when it continues (SBCL only: BREAK ignores the portable *DEBUGGER-HOOK*)")
  #+sbcl
  (progn
    (failpoints:enable-failpoint 'test/plain :break)
    (let ((broke nil))
      (let ((sb-ext:*invoke-debugger-hook*
              (lambda (c hook) (declare (ignore c hook))
                (setf broke t) (invoke-restart 'continue))))
        (expect-equal :normal (plain-site)))
      (expect broke)))
  #-sbcl
  (skip-trial))

(deftest action-off
    (:suite core :claim ":OFF runs the body and counts each hit, without a trigger")
  (failpoints:enable-failpoint 'test/plain :off)
  (expect-equal '(:normal :normal) (list (plain-site) (plain-site)))
  (expect-equal 2 (hits-of 'test/plain))
  (expect-equal 0 (triggers-of 'test/plain)))

(deftest invalid-actions-enable-nothing
    (:suite core :claim "Malformed actions and modifiers signal INVALID-FAILPOINT-ACTION and enable nothing")
  (dolist (bad '(:explode (:explode) "x" (:error) (:error 3) (:sleep) (:sleep -1)
                 (:sleep 1 2) (:call) (:call 3) (:invoke-restart) (:invoke-restart 3)))
    (expect-signals failpoints:invalid-failpoint-action
                    (failpoints:enable-failpoint 'test/plain bad)))
  (dolist (modifiers '((:probability 2) (:probability -1/2) (:probability "half") (:times -1)
                       (:after 1.5) (:when 3)))
    (expect-signals failpoints:invalid-failpoint-action
                    (apply #'failpoints:enable-failpoint 'test/plain :off modifiers)))
  (expect-signals error (failpoints:enable-failpoint nil :off))
  (expect-equal nil (failpoints:failpoint-enabled-p 'test/plain)))

(deftest invalid-action-report
    (:suite core :claim "INVALID-FAILPOINT-ACTION names the action and says why")
  (let ((c (handler-case (failpoints:enable-failpoint 'test/plain '(:sleep -1))
             (failpoints:invalid-failpoint-action (c) c))))
    (expect-equal '(:sleep -1) (failpoints:invalid-failpoint-action-action c))
    (expect (search ":SLEEP needs one non-negative number" (princ-to-string c)))))

;;; Enabling and disabling

(deftest enable-and-disable
    (:suite core :claim "DISABLE-FAILPOINT ends a configuration and says whether there was one; a name with no site can be configured")
  (failpoints:enable-failpoint 'test/plain '(:return :x))
  (expect-equal :x (plain-site))
  (expect (failpoints:disable-failpoint 'test/plain))
  (expect (not (failpoints:disable-failpoint 'test/plain)))
  (expect-equal :normal (plain-site))
  (expect-equal 'test/not-yet-loaded (failpoints:enable-failpoint 'test/not-yet-loaded :off))
  (expect-equal :off (failpoints:failpoint-enabled-p 'test/not-yet-loaded)))

(deftest disable-all
    (:suite core :claim "DISABLE-ALL-FAILPOINTS ends every global configuration and returns no values")
  (failpoints:enable-failpoint 'test/plain '(:return :x))
  (failpoints:enable-failpoint 'test/two-values '(:return :y))
  (expect-values '() (failpoints:disable-all-failpoints))
  (expect-equal '(:normal (1 2)) (list (plain-site) (multiple-value-list (two-values)))))

(deftest reset-counts
    (:suite core :claim "RESET-FAILPOINT-COUNTS zeroes every hit and trigger count")
  (failpoints:enable-failpoint 'test/plain '(:return :x))
  (plain-site)
  (expect-values '() (failpoints:reset-failpoint-counts))
  (expect-equal '(0 0) (list (hits-of 'test/plain) (triggers-of 'test/plain))))

;;; Modifiers

(deftest fixed-modifiers
    (:suite core :claim ":TIMES, :AFTER and both together fire on the hits their counts say")
  (failpoints:enable-failpoint 'test/plain '(:return :x) :times 2)
  (expect-equal '(:fired :fired :normal :normal) (run-n 4 #'plain-site))
  (failpoints:enable-failpoint 'test/plain '(:return :x) :times 0)
  (expect-equal '(:normal) (run-n 1 #'plain-site))
  (failpoints:enable-failpoint 'test/plain '(:return :x) :after 2)
  (expect-equal '(:normal :normal :fired :fired) (run-n 4 #'plain-site))
  (failpoints:enable-failpoint 'test/plain '(:return :x) :after 1 :times 1)
  (expect-equal '(:normal :fired :normal :normal) (run-n 4 #'plain-site)))

(defun modifier-oracle (keys after times when-even-p)
  "What a site with :AFTER AFTER, :TIMES TIMES (or NIL) and, when
WHEN-EVEN-P, a :WHEN predicate for even keys, does on hits with KEYS:
:FIRED or :NORMAL for each, by the rules in ENABLE-FAILPOINT's docstring."
  (let ((seen 0) (fired 0))
    (loop for key in keys
          collect (if (and (or (not when-even-p) (evenp key))
                           (> (incf seen) after)
                           (or (null times) (< fired times)))
                      (progn (incf fired) :fired)
                      :normal))))

(deftest modifiers-agree-with-the-oracle
    (:suite core :trials 150 :evidence (:max-failure-rate 1/50)
     :claim ":WHEN, :AFTER and :TIMES together fire on exactly the hits their documented rules give")
  (with-factors ((keys (list-of (integers 0 9) :max-length 15))
                 (after (integers 0 5))
                 (times (maybe (integers 0 5)))
                 (when-even-p (booleans)))
    (apply #'failpoints:enable-failpoint 'test/keyed '(:return :x) :after after
           (append (and times (list :times times))
                   (and when-even-p (list :when #'evenp))))
    (expect-equal (modifier-oracle keys after times when-even-p)
                  (mapcar (lambda (k) (if (eq (keyed-site k) :x) :fired :normal)) keys))
    (expect-equal (length keys) (hits-of 'test/keyed) :description "every hit is counted")))

(deftest probability-extremes
    (:suite core :claim ":PROBABILITY 0 never fires and 1 always does")
  (failpoints:enable-failpoint 'test/plain '(:return :x) :probability 0)
  (expect (not (find :fired (run-n 200 #'plain-site))))
  (failpoints:enable-failpoint 'test/plain '(:return :x) :probability 1)
  (expect (not (find :normal (run-n 200 #'plain-site)))))

(deftest probability-is-reproducible
    (:suite core :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "The same seed gives the same firings, whatever the probability")
  (with-factors ((seed (integers 0 (1- (expt 2 64))))
                 (p (one-of '(1/100 1/10 1/4 1/2 3/4 0.3d0))))
    (failpoints:enable-failpoint 'test/plain '(:return :x) :probability p)
    (failpoints:seed-failpoints seed)
    (let ((first (run-n 200 #'plain-site)))
      (failpoints:seed-failpoints seed)
      (expect-equal first (run-n 200 #'plain-site)))))

(deftest probability-gives-the-rate
    (:suite core :trials 20
     :claim "Over 4000 hits the share that fire lies in the 99.99% Wilson interval around it for the requested probability; a pass allows a false alarm about once in 500 runs")
  (with-factors ((seed (integers 0 (1- (expt 2 64))))
                 (p (one-of '(1/20 1/4 1/2 9/10))))
    (failpoints:enable-failpoint 'test/plain '(:return :x) :probability p)
    (failpoints:seed-failpoints seed)
    (let ((fired (count :fired (run-n 4000 #'plain-site))))
      (observe :fired fired)
      (multiple-value-bind (low high) (wilson-interval fired 4000 :confidence 9999/10000)
        (expect (<= low p high) (format nil "~D of 4000 fired for p = ~A" fired p))))))

(deftest reenabling-resets-counters
    (:suite core :claim "Enabling a failpoint again starts its :TIMES and :AFTER counts afresh")
  (failpoints:enable-failpoint 'test/plain '(:return :x) :times 1)
  (expect-equal '(:fired :normal) (run-n 2 #'plain-site))
  (failpoints:enable-failpoint 'test/plain '(:return :x) :times 1)
  (expect-equal '(:fired :normal) (run-n 2 #'plain-site)))

;;; The generator behind :PROBABILITY

(deftest splitmix64-known-answers
    (:suite core :claim "From seed 0 the generator gives SplitMix64's first four outputs, and SEED-FAILPOINTS returns its seed")
  (expect-equal 0 (failpoints:seed-failpoints 0))
  (expect-equal '(#xE220A8397B1DCDAF #x6E789E6AA1B965F4 #x06C45D188009454F #xF88BB8A8724C81EC)
                (loop repeat 4 collect (cl-failpoints::%next-u64)))
  (expect-equal 0 failpoints:*failpoint-seed* :description "the default seed")
  (expect-signals type-error (failpoints:seed-failpoints 1.5)))

(deftest splitmix64-agrees-with-cl-falsify
    (:suite core :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "For any seed, the generator and its unit floats agree with cl-falsify's SplitMix64, written separately")
  (with-factors ((seed (integers (- (expt 2 70)) (expt 2 70))))
    (failpoints:seed-failpoints seed)
    (let ((oracle (make-prng seed)))
      (expect-equal (loop repeat 8 collect (prng-next oracle))
                    (loop repeat 8 collect (cl-failpoints::%next-u64)))
      (let ((u (cl-failpoints::%random-unit)))
        (expect-equal (prng-float oracle) u)
        (expect (and (<= 0 u) (< u 1)))))))

(defun loose-site ()
  "A site whose name is an uninterned symbol."
  (failpoints:failpoint #:loose :loose))

(deftest uninterned-site-names
    (:suite core :claim "A site may be named by an uninterned symbol; LIST-FAILPOINTS still lists and sorts it")
  (failpoints:with-failpoints () (loose-site))
  (let ((names (mapcar (lambda (p) (getf p :name)) (failpoints:list-failpoints))))
    (expect (find "LOOSE" names :key #'symbol-name :test #'string=))
    (expect (null (symbol-package (find "LOOSE" names :key #'symbol-name :test #'string=))))))
