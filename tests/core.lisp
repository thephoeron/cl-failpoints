;;;; tests/core.lisp — sites, actions and modifiers.

(in-package #:cl-failpoints/tests)

(defmacro clean (&body body)
  "Run BODY with no failpoints enabled before or after, and a fixed seed."
  `(unwind-protect
        (progn (fp:disable-all-failpoints)
               (fp:reset-failpoint-counts)
               (fp:seed-failpoints 0)
               ,@body)
     (fp:disable-all-failpoints)))

(define-condition disk-full (error)
  ((path :initarg :path :reader disk-full-path)))

(define-condition notice (condition) ())

;;; Sites used by the tests. Compiled by ASDF, so registration happens at
;;; load time from a compiled file.

(defvar *evaluated* 0)

(defun write-block (key)
  (fp:failpoint (test/write-block key (incf *evaluated*))
    "Writing one block."
    (list :wrote key)))

(defun plain-site ()
  (fp:failpoint test/plain :normal))

(defun two-values ()
  (fp:failpoint (test/two-values) (values 1 2)))

(define-test core
  :parent cl-failpoints/tests)

;;; Registry and macro

(define-test registry
  :parent core
  (clean
    (let ((site (fp:find-failpoint 'test/write-block)))
      (true site)
      (is string= "Writing one block." (getf site :documentation))
      (true (search "core" (first (getf site :files))))
      (is eq nil (getf site :action)))
    (true (find 'test/plain (fp:list-failpoints) :key (lambda (p) (getf p :name))))
    (is eq nil (fp:find-failpoint 'test/never-defined))))

(define-test unarmed
  :parent core
  (clean
    (setf *evaluated* 0)
    (is equal '(:wrote 1) (write-block 1))
    (is equal '(1 2) (multiple-value-list (two-values)))
    ;; Context arguments are not evaluated and hits are not counted.
    (is = 0 *evaluated*)
    (is = 0 (getf (fp:find-failpoint 'test/write-block) :hits))))

(define-test doc-string-only-when-more-forms
  :parent core
  (clean
    (is string= "just a value" (fp:failpoint test/string-body "just a value"))))

(define-test compile-out
  :parent core
  (let ((*features* (cons :cl-failpoints-disable *features*)))
    (is equal '(progn (foo)) (macroexpand-1 '(fp:failpoint (x/y 1 2) (foo))))))

(define-test bad-name
  :parent core
  (fail (macroexpand-1 '(fp:failpoint (nil) 1)))
  (fail (macroexpand-1 '(fp:failpoint ("name") 1))))

;;; Actions

(define-test action-error
  :parent core
  (clean
    (fp:enable-failpoint 'test/write-block '(:error disk-full :path "/x"))
    (is string= "/x" (handler-case (write-block 1) (disk-full (e) (disk-full-path e))))
    (fp:enable-failpoint 'test/plain '(:error "Boom ~A" 7))
    (is string= "Boom 7" (handler-case (plain-site) (simple-error (e) (princ-to-string e))))
    (let ((site (fp:find-failpoint 'test/write-block)))
      (is = 1 (getf site :hits))
      (is = 1 (getf site :triggers))
      (is equal '(:error disk-full :path "/x") (getf site :action)))))

(define-test action-signal
  :parent core
  (clean
    ;; A plain CONDITION, not an ERROR: Parachute handles errors signalled
    ;; inside a test form, which would hide the "unhandled" case.
    (fp:enable-failpoint 'test/plain '(:signal notice))
    ;; Unhandled: SIGNAL returns and the body runs.
    (is eq :normal (plain-site))
    ;; Handled by a non-local exit.
    (is eq :caught (handler-case (plain-site) (notice () :caught)))))

(define-test action-warn
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain '(:warn "careful"))
    (let ((warned nil))
      (is eq :normal (handler-bind ((warning (lambda (w) (setf warned t) (muffle-warning w))))
                       (plain-site)))
      (true warned))))

(define-test action-return
  :parent core
  (clean
    (fp:enable-failpoint 'test/two-values '(:return :a :b :c))
    (is equal '(:a :b :c) (multiple-value-list (two-values)))
    (fp:enable-failpoint 'test/two-values '(:return))
    (is equal '() (multiple-value-list (two-values)))))

(define-test action-sleep
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain '(:sleep 0.05))
    (let ((start (get-internal-real-time)))
      (is eq :normal (plain-site))
      (true (>= (- (get-internal-real-time) start)
                (* 0.04 internal-time-units-per-second))))))

(define-test action-call
  :parent core
  (clean
    (setf *evaluated* 0)
    (fp:enable-failpoint 'test/write-block (list :call (lambda (key n) (list :called key n))))
    (is equal '(:called 9 1) (write-block 9))
    (fp:enable-failpoint 'test/plain '(:call list))
    (is equal '() (plain-site))))

(define-test action-invoke-restart
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain '(:invoke-restart use-value 7))
    (is = 7 (restart-case (plain-site) (use-value (v) v)))
    ;; No such restart: INVOKE-RESTART signals a CONTROL-ERROR.
    (fail (plain-site) 'control-error)))

#+sbcl
(define-test action-break
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain :break)
    (let ((broke nil))
      (let ((sb-ext:*invoke-debugger-hook*
              (lambda (c hook) (declare (ignore c hook))
                (setf broke t) (invoke-restart 'continue))))
        (is eq :normal (plain-site)))
      (true broke))))

(define-test action-off
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain :off)
    (is eq :normal (plain-site))
    (is eq :normal (plain-site))
    (is = 2 (getf (fp:find-failpoint 'test/plain) :hits))))

(define-test invalid-actions
  :parent core
  (clean
    (dolist (bad '(:explode (:explode) "x" (:error) (:error 3) (:sleep) (:sleep -1)
                   (:sleep 1 2) (:call) (:call 3) (:invoke-restart) (:invoke-restart 3)))
      (fail (fp:enable-failpoint 'test/plain bad) 'fp:invalid-failpoint-action))
    (fail (fp:enable-failpoint 'test/plain :off :probability 2) 'fp:invalid-failpoint-action)
    (fail (fp:enable-failpoint 'test/plain :off :times -1) 'fp:invalid-failpoint-action)
    (fail (fp:enable-failpoint 'test/plain :off :after 1.5) 'fp:invalid-failpoint-action)
    (fail (fp:enable-failpoint 'test/plain :off :when 3) 'fp:invalid-failpoint-action)
    (fail (fp:enable-failpoint nil :off))
    ;; Nothing was enabled by the failed calls.
    (is eq nil (fp:failpoint-enabled-p 'test/plain))))

;;; Enabling and disabling

(define-test enable-disable
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain '(:return :x))
    (is eq :x (plain-site))
    (true (fp:disable-failpoint 'test/plain))
    (false (fp:disable-failpoint 'test/plain))
    (is eq :normal (plain-site))
    ;; A name with no site yet can be configured.
    (fp:enable-failpoint 'test/not-yet-loaded :off)
    (is eq :off (fp:failpoint-enabled-p 'test/not-yet-loaded))))

;;; Modifiers

(defun run-n (n fn)
  "Call FN N times; list of :FIRED or :NORMAL."
  (loop repeat n collect (if (eq (funcall fn) :normal) :normal :fired)))

(define-test modifier-times
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain '(:return :x) :times 2)
    (is equal '(:fired :fired :normal :normal) (run-n 4 #'plain-site))
    (fp:enable-failpoint 'test/plain '(:return :x) :times 0)
    (is equal '(:normal) (run-n 1 #'plain-site))))

(define-test modifier-after
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain '(:return :x) :after 2)
    (is equal '(:normal :normal :fired :fired) (run-n 4 #'plain-site))))

(define-test modifier-after-and-times
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain '(:return :x) :after 1 :times 1)
    (is equal '(:normal :fired :normal :normal) (run-n 4 #'plain-site))))

(define-test modifier-when
  :parent core
  (clean
    (fp:enable-failpoint 'test/write-block '(:return :x) :when (lambda (key n) (declare (ignore n)) (evenp key)))
    (is equal '((:wrote 1) :x (:wrote 3) :x) (mapcar #'write-block '(1 2 3 4)))
    ;; :AFTER counts only hits that pass :WHEN.
    (fp:enable-failpoint 'test/write-block '(:return :x)
                         :when (lambda (key n) (declare (ignore n)) (evenp key)) :after 1)
    (is equal '((:wrote 2) (:wrote 3) :x) (mapcar #'write-block '(2 3 4)))))

(define-test modifier-probability
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain '(:return :x) :probability 0)
    (is eq nil (find :fired (run-n 100 #'plain-site)))
    (fp:enable-failpoint 'test/plain '(:return :x) :probability 1)
    (is eq nil (find :normal (run-n 100 #'plain-site)))
    ;; Roughly the requested rate, and reproducible from the seed.
    (fp:enable-failpoint 'test/plain '(:return :x) :probability 1/4)
    (fp:seed-failpoints 123)
    (let ((a (run-n 2000 #'plain-site)))
      (fp:seed-failpoints 123)
      (is equal a (run-n 2000 #'plain-site))
      (true (< 400 (count :fired a) 600)))))

(define-test reenable-resets-counters
  :parent core
  (clean
    (fp:enable-failpoint 'test/plain '(:return :x) :times 1)
    (is equal '(:fired :normal) (run-n 2 #'plain-site))
    (fp:enable-failpoint 'test/plain '(:return :x) :times 1)
    (is equal '(:fired :normal) (run-n 2 #'plain-site))))

;;; PRNG

(define-test splitmix64
  :parent core
  ;; Reference outputs of SplitMix64 for seed 0.
  (fp:seed-failpoints 0)
  (is = #xE220A8397B1DCDAF (fp::%next-u64))
  (is = #x6E789E6AA1B965F4 (fp::%next-u64))
  (fp:seed-failpoints 0)
  (let ((u (fp::%random-unit)))
    (true (and (<= 0 u) (< u 1)))))
