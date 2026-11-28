;;;; tests/scope.lisp — WITH-FAILPOINTS scoping and thread safety.

(in-package #:cl-failpoints/tests)

(defun in-thread (fn)
  "Run FN in a new thread and return its value."
  (bt:join-thread (bt:make-thread fn :name "cl-failpoints test")))

(define-test scope
  :parent cl-failpoints/tests)

(define-test scoped-enable
  :parent scope
  (clean
    (is eq :x (fp:with-failpoints ((test/plain '(:return :x)))
                (plain-site)))
    ;; Ends with the scope, including on a non-local exit.
    (is eq :normal (plain-site))
    (catch 'out
      (fp:with-failpoints ((test/plain '(:return :x)))
        (throw 'out nil)))
    (is eq :normal (plain-site))
    (is eq nil (fp:failpoint-enabled-p 'test/plain))))

(define-test scoped-forms-are-evaluated
  :parent scope
  (clean
    (let ((action (list :return :from-variable))
          (n 1))
      (fp:with-failpoints ((test/plain action :times n))
        (is eq :from-variable (plain-site))
        (is eq :normal (plain-site))))))

(define-test scoped-modifiers
  :parent scope
  (clean
    (fp:with-failpoints ((test/plain '(:return :x) :after 1 :times 1))
      (is equal '(:normal :fired :normal) (run-n 3 #'plain-site)))))

(define-test scoped-nesting
  :parent scope
  (clean
    (fp:with-failpoints ((test/plain '(:return :outer)))
      (is eq :outer (plain-site))
      (fp:with-failpoints ((test/plain '(:return :inner)))
        (is eq :inner (plain-site)))
      (is eq :outer (plain-site)))))

(define-test scoped-shadows-global
  :parent scope
  (clean
    (fp:enable-failpoint 'test/plain '(:return :global))
    (fp:with-failpoints ((test/plain :off))
      (is eq :normal (plain-site))
      (is eq :off (fp:failpoint-enabled-p 'test/plain))
      (is eq :off (getf (fp:find-failpoint 'test/plain) :action)))
    (is eq :global (plain-site))))

(define-test global-change-inside-scope
  :parent scope
  (clean
    ;; *ARMED* must change globally even while a scope is active.
    (fp:with-failpoints ((test/plain '(:return :x)))
      (fp:enable-failpoint 'test/two-values '(:return :global)))
    (is eq :global (two-values))
    (fp:with-failpoints ((test/plain '(:return :x)))
      (fp:disable-failpoint 'test/two-values))
    (is equal '(1 2) (multiple-value-list (two-values)))))

(define-test scoped-invalid-spec
  :parent scope
  (clean
    (let ((ran nil))
      (fail (fp:with-failpoints ((test/plain :off) (test/two-values '(:explode)))
              (setf ran t))
          'fp:invalid-failpoint-action)
      (false ran)))
  (fail (macroexpand-1 '(fp:with-failpoints ((nil :off)) 1))))

(define-test call-with-failpoints
  :parent scope
  (clean
    (is eq :x (fp:call-with-failpoints '((test/plain (:return :x) :times 1))
                                       #'plain-site))))

;;; Threads

(define-test scope-is-per-thread
  :parent scope
  (clean
    (fp:with-failpoints ((test/plain '(:return :mine)))
      (is eq :mine (plain-site))
      ;; A thread started inside the scope does not inherit it.
      (is eq :normal (in-thread #'plain-site))
      (is eq nil (in-thread (lambda () (fp:failpoint-enabled-p 'test/plain)))))
    ;; A scope in another thread does not leak into this one.
    (let ((inside (bt:make-semaphore)) (release (bt:make-semaphore)))
      (let ((thread (bt:make-thread
                     (lambda ()
                       (fp:with-failpoints ((test/plain '(:return :theirs)))
                         (bt:signal-semaphore inside)
                         (bt:wait-on-semaphore release)
                         (plain-site))))))
        (bt:wait-on-semaphore inside)
        (is eq :normal (plain-site))
        (bt:signal-semaphore release)
        (is eq :theirs (bt:join-thread thread))))))

(define-test global-is-shared
  :parent scope
  (clean
    (fp:enable-failpoint 'test/plain '(:return :global))
    (is eq :global (in-thread #'plain-site))))

(defun hammer (threads calls fn)
  "Call FN CALLS times in each of THREADS threads; total number of non-:NORMAL results."
  (let ((workers (loop repeat threads
                       collect (bt:make-thread
                                (lambda () (loop repeat calls
                                                 count (not (eq (funcall fn) :normal))))))))
    (reduce #'+ (mapcar #'bt:join-thread workers))))

(define-test concurrent-counters
  :parent scope
  (clean
    ;; :TIMES, :AFTER and the hit counts stay exact under contention.
    (fp:enable-failpoint 'test/plain '(:return :x) :after 100 :times 250)
    (is = 250 (hammer 8 2000 #'plain-site))
    (let ((site (fp:find-failpoint 'test/plain)))
      (is = 16000 (getf site :hits))
      (is = 250 (getf site :triggers)))))

(define-test concurrent-scopes
  :parent scope
  (clean
    ;; Each thread's scope has its own :TIMES counter: 8 threads x 3 firings.
    (let ((total 0) (lock (bt:make-lock)))
      (mapc #'bt:join-thread
            (loop repeat 8
                  collect (bt:make-thread
                           (lambda ()
                             (let ((n (fp:with-failpoints ((test/plain '(:return :x) :times 3))
                                        (count :fired (run-n 10 #'plain-site)))))
                               (bt:with-lock-held (lock) (incf total n)))))))
      (is = 24 total))))
