;;;; tests/scope.lisp -- WITH-FAILPOINTS scoping, and global state under threads.

;;;; Copyright (c) 2026, the cl-failpoints authors.  MIT License; see LICENSE.

(in-package #:cl-failpoints/tests)

(deftest scoped-enable
    (:suite scope :claim "WITH-FAILPOINTS enables a failpoint for its body only, ending on a normal return and on a non-local exit")
  (expect-equal :x (failpoints:with-failpoints ((test/plain '(:return :x)))
                     (plain-site)))
  (expect-equal :normal (plain-site))
  (catch 'out
    (failpoints:with-failpoints ((test/plain '(:return :x)))
      (throw 'out nil)))
  (expect-equal :normal (plain-site))
  (expect-equal nil (failpoints:failpoint-enabled-p 'test/plain)))

(deftest scoped-forms-are-evaluated
    (:suite scope :claim "The action and modifier forms of WITH-FAILPOINTS are evaluated, the name is not")
  (let ((action (list :return :from-variable))
        (n 1))
    (failpoints:with-failpoints ((test/plain action :times n))
      (expect-equal :from-variable (plain-site))
      (expect-equal :normal (plain-site)))))

(deftest scoped-modifiers
    (:suite scope :claim "Modifiers work in a scope as they do globally")
  (failpoints:with-failpoints ((test/plain '(:return :x) :after 1 :times 1))
    (expect-equal '(:normal :fired :normal) (run-n 3 #'plain-site))))

(deftest scoped-nesting
    (:suite scope :claim "An inner scope shadows an outer one for its body only")
  (failpoints:with-failpoints ((test/plain '(:return :outer)))
    (expect-equal :outer (plain-site))
    (failpoints:with-failpoints ((test/plain '(:return :inner)))
      (expect-equal :inner (plain-site)))
    (expect-equal :outer (plain-site))))

(deftest scoped-shadows-global
    (:suite scope :claim "A scope shadows a global configuration, and FIND-FAILPOINT and FAILPOINT-ENABLED-P report the scope's action")
  (failpoints:enable-failpoint 'test/plain '(:return :global))
  (failpoints:with-failpoints ((test/plain :off))
    (expect-equal :normal (plain-site))
    (expect-equal :off (failpoints:failpoint-enabled-p 'test/plain))
    (expect-equal :off (getf (site-entry 'test/plain) :action)))
  (expect-equal :global (plain-site)))

(deftest global-change-inside-scope
    (:suite scope :claim "Enabling or disabling globally inside a scope changes the global state, which outlives the scope")
  (failpoints:with-failpoints ((test/plain '(:return :x)))
    (failpoints:enable-failpoint 'test/two-values '(:return :global)))
  (expect-equal :global (two-values))
  (failpoints:with-failpoints ((test/plain '(:return :x)))
    (failpoints:disable-failpoint 'test/two-values))
  (expect-values '(1 2) (two-values)))

(deftest scoped-invalid-spec
    (:suite scope :claim "A scope validates every spec before its body runs, and its macro refuses a NIL name")
  (let ((ran nil))
    (expect-signals failpoints:invalid-failpoint-action
                    (failpoints:with-failpoints ((test/plain :off) (test/two-values '(:explode)))
                      (setf ran t)))
    (expect (not ran)))
  (expect-signals error (macroexpand-1 '(failpoints:with-failpoints ((nil :off)) 1)))
  (expect-signals error (macroexpand-1 '(failpoints:with-failpoints (("name" :off)) 1))))

(deftest call-with-failpoints
    (:suite scope :claim "CALL-WITH-FAILPOINTS takes specs as lists and a function, and returns its values")
  (expect-equal :x (failpoints:call-with-failpoints '((test/plain (:return :x) :times 1))
                                                    #'plain-site))
  (expect-values '(1 2) (failpoints:call-with-failpoints '() #'two-values)))

;;; Threads

(deftest scope-is-per-thread
    (:suite scope :claim "A scope is seen only by its own thread: not by threads it starts, and not by others")
  (failpoints:with-failpoints ((test/plain '(:return :mine)))
    (expect-equal :mine (plain-site))
    (expect-equal :normal (in-thread #'plain-site))
    (expect-equal nil (in-thread (lambda () (failpoints:failpoint-enabled-p 'test/plain)))))
  (let ((inside (bt:make-semaphore)) (release (bt:make-semaphore)))
    (let ((thread (bt:make-thread
                   (lambda ()
                     (failpoints:with-failpoints ((test/plain '(:return :theirs)))
                       (bt:signal-semaphore inside)
                       (bt:wait-on-semaphore release)
                       (plain-site))))))
      (bt:wait-on-semaphore inside)
      (expect-equal :normal (plain-site))
      (bt:signal-semaphore release)
      (expect-equal :theirs (bt:join-thread thread)))))

(deftest global-is-shared
    (:suite scope :claim "A global configuration is seen by every thread")
  (failpoints:enable-failpoint 'test/plain '(:return :global))
  (expect-equal :global (in-thread #'plain-site)))

(defun hammer (threads calls function)
  "Call FUNCTION CALLS times in each of THREADS threads at once; the number
of calls that didn't return :NORMAL."
  (let ((workers (loop repeat threads
                       collect (bt:make-thread
                                (lambda () (loop repeat calls
                                                 count (not (eq (funcall function) :normal))))))))
    (reduce #'+ (mapcar #'bt:join-thread workers))))

(deftest concurrent-counters-stay-exact
    (:suite scope :trials 30 :evidence (:max-failure-rate 1/10)
     :claim ":AFTER, :TIMES and the hit and trigger counts stay exact when several threads hit one site at once")
  (with-factors ((threads (integers 2 8))
                 (calls (integers 50 1500))
                 (after (integers 0 300))
                 (times (integers 0 400)))
    (failpoints:enable-failpoint 'test/plain '(:return :x) :after after :times times)
    (let ((total (* threads calls))
          (fired (hammer threads calls #'plain-site)))
      (expect-equal (min times (max 0 (- total after))) fired)
      (expect-equal total (hits-of 'test/plain))
      (expect-equal fired (triggers-of 'test/plain)))))

(deftest concurrent-scopes-are-separate
    (:suite scope :claim "Each thread's scope keeps its own :TIMES count: eight threads, all inside their scopes at once, three firings each")
  (let ((total 0) (lock (bt:make-lock))
        (ready (bt:make-semaphore)) (start (bt:make-semaphore)))
    (let ((threads (loop repeat 8
                         collect (bt:make-thread
                                  (lambda ()
                                    (let ((n (failpoints:with-failpoints ((test/plain '(:return :x) :times 3))
                                               ;; Every thread enters its scope before any hits the site.
                                               (bt:signal-semaphore ready)
                                               (bt:wait-on-semaphore start)
                                               (count :fired (run-n 10 #'plain-site)))))
                                      (bt:with-lock-held (lock) (incf total n))))))))
      (dotimes (i 8) (bt:wait-on-semaphore ready))
      (dotimes (i 8) (bt:signal-semaphore start))
      (mapc #'bt:join-thread threads))
    (expect-equal 24 total)))
