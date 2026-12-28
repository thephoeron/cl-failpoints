;;;; src/core.lisp — failpoint sites, actions, modifiers.
;;;;
;;;; Configuration lives in two places: a global table shared by all
;;;; threads (ENABLE-FAILPOINT), and a dynamically bound list private to
;;;; the current thread (WITH-FAILPOINTS), which shadows the global table.
;;;; Global state and all counters are guarded by *LOCK*; user code
;;;; (:WHEN predicates and actions) never runs with the lock held.

(in-package #:cl-failpoints)

;;; Sites

(defstruct (site (:constructor %make-site (name)))
  "One named failpoint. Every FAILPOINT form with the same name shares it."
  (name nil :type symbol :read-only t)
  (files '() :type list)                ; where FAILPOINT forms with this name live
  (documentation nil)
  (hits 0 :type unsigned-byte)          ; times reached while armed
  (triggers 0 :type unsigned-byte))     ; times an action fired

(defvar *sites* (make-hash-table :test #'eq)
  "Registered sites: name -> SITE.")

(defun ensure-site (name file documentation)
  "Find or create the site called NAME, recording FILE and DOCUMENTATION.
Called once per FAILPOINT form, at load time."
  (bt:with-recursive-lock-held (*lock*)
    (let ((site (or (gethash name *sites*)
                    (setf (gethash name *sites*) (%make-site name)))))
      (when file (pushnew file (site-files site) :test #'string=))
      (when documentation (setf (site-documentation site) documentation))
      site)))

;;; Configuration

(define-condition invalid-failpoint-action (error)
  ((action :initarg :action :reader invalid-failpoint-action-action)
   (reason :initarg :reason :reader %reason
           :documentation "Why the action or modifier is malformed, as a string."))
  (:report (lambda (c s)
             (format s "Invalid failpoint action ~S: ~A"
                     (invalid-failpoint-action-action c) (%reason c))))
  (:documentation "Signalled by ENABLE-FAILPOINT for a malformed action or modifier."))

(setf (documentation 'invalid-failpoint-action-action 'function)
      "The malformed action of an INVALID-FAILPOINT-ACTION.")
(setf (documentation '%reason 'function)
      "Why an INVALID-FAILPOINT-ACTION's action or modifier is malformed.")

(defstruct (config (:constructor %make-config))
  "How one failpoint is configured: its ACTION, its modifiers PROBABILITY,
TIMES, AFTER and WHEN, and the counters SEEN and FIRED that the modifiers
use."
  (action nil)
  (probability nil)
  (times nil)
  (after 0 :type unsigned-byte)
  (when nil)
  (seen 0 :type unsigned-byte)          ; hits that passed :WHEN
  (fired 0 :type unsigned-byte))        ; times the action ran

(defvar *configs* (make-hash-table :test #'eq)
  "Globally enabled failpoints: name -> CONFIG. Guarded by *LOCK*.")

(defvar *armed* nil
  "True when any failpoint is enabled globally. Never dynamically bound, so
setting it from inside WITH-FAILPOINTS still changes the global value.")

(defvar *scoped* '()
  "Alist (name . CONFIG) of failpoints enabled by WITH-FAILPOINTS in the
current thread, innermost first. Dynamically bound, so private to a thread.
An entry (NIL . NIL) is a marker that arms failpoints for an observer
without configuring any; failpoint names are never NIL.")

(defvar *observer* nil
  "NIL, or a function of (NAME ARGS) called on every hit in this thread
before any configuration is consulted. It returns NIL to let the hit
proceed, or an action to perform instead (as for ENABLE-FAILPOINT, not
re-validated). Bound by recording and sweeps; see sweep.lisp.")

(defmacro %observing ((observer) &body body)
  "Run BODY with OBSERVER watching every hit in this thread."
  `(let ((*observer* ,observer)
         (*scoped* (cons '(nil) *scoped*)))
     ,@body))

(defvar *coverage-depth* 0
  "Number of active WITH-FAILPOINT-COVERAGE extents, in any thread. While
it is positive, failpoints stay armed so that every hit is counted.
Guarded by *LOCK*.")

(defun %rearm ()
  "Call with *LOCK* held."
  (setf *armed* (or (plusp (hash-table-count *configs*))
                    (plusp *coverage-depth*))))

(defun %find-config (name)
  "The CONFIG in effect for NAME in this thread, or NIL."
  (let ((scoped (assoc name *scoped* :test #'eq)))
    (if scoped
        (cdr scoped)
        (and *armed*
             (bt:with-recursive-lock-held (*lock*)
               (values (gethash name *configs*)))))))

(defun %invalid (action reason &rest args)
  "Signal INVALID-FAILPOINT-ACTION for ACTION, with REASON, a format control,
applied to ARGS."
  (error 'invalid-failpoint-action :action action
                                   :reason (apply #'format nil reason args)))

(defmacro ecase-or-invalid (action key &body clauses)
  "CASE on KEY, signalling INVALID-FAILPOINT-ACTION for an unknown key."
  `(case ,key
     ,@clauses
     (t (%invalid ,action "unknown action kind ~S." ,key))))

(defun %check-action (action)
  "Signal INVALID-FAILPOINT-ACTION unless ACTION is well formed."
  (cond ((member action '(:break :off)) action)
        ((not (and (consp action) (keywordp (first action))))
         (%invalid action "expected :BREAK, :OFF or a list starting with a keyword."))
        (t
         (destructuring-bind (kind &rest args) action
           (ecase-or-invalid action kind
             ((:error :signal :warn)
              (unless (and args (or (symbolp (first args)) (stringp (first args))
                                    (typep (first args) 'condition)))
                (%invalid action "~S needs a condition type, condition or format string." kind)))
             (:return nil)
             (:sleep
              (unless (and (= (length args) 1) (realp (first args)) (>= (first args) 0))
                (%invalid action ":SLEEP needs one non-negative number of seconds.")))
             (:call
              (unless (and (= (length args) 1)
                           (or (functionp (first args)) (symbolp (first args))))
                (%invalid action ":CALL needs one function designator.")))
             (:invoke-restart
              (unless (and args (or (symbolp (first args)) (typep (first args) 'restart)))
                (%invalid action ":INVOKE-RESTART needs a restart name or restart."))))
           action))))

(defun enable-failpoint (name action &key probability times (after 0) when)
  "Configure the failpoint NAME to perform ACTION. Replaces any earlier
configuration of NAME, and resets its modifier counters.

ACTION is one of:
  (:ERROR datum &rest args)   call ERROR with DATUM and ARGS
  (:SIGNAL datum &rest args)  call SIGNAL; if it returns, run the body
  (:WARN datum &rest args)    call WARN, then run the body
  (:RETURN &rest values)      skip the body and return VALUES
  (:SLEEP seconds)            sleep, then run the body
  (:CALL function)            skip the body and return what FUNCTION returns
                              when applied to the failpoint's context arguments
  (:INVOKE-RESTART restart &rest args)
  :BREAK                      call BREAK, then run the body on continue
  :OFF                        run the body (counts hits only)

Modifiers, applied in this order to each hit:
  :WHEN        a function of the context arguments; hits where it returns
               false are ignored entirely
  :AFTER n     skip the first N hits that pass :WHEN
  :TIMES n     fire at most N times, then behave as :OFF
  :PROBABILITY p  fire with probability P (a real in [0, 1]); see
               SEED-FAILPOINTS

NAME need not be registered yet: a site loaded later picks the
configuration up.

The configuration is global: every thread sees it, except where
WITH-FAILPOINTS shadows NAME in that thread."
  (let ((config (%make-checked-config name action :probability probability
                                      :times times :after after :when when)))
    (bt:with-recursive-lock-held (*lock*)
      (setf (gethash name *configs*) config)
      (%rearm)))
  name)

(defun %make-checked-config (name action &key probability times (after 0) when)
  "Validate NAME, ACTION and the modifiers, and return a fresh CONFIG."
  (check-type name (and symbol (not null)))
  (%check-action action)
  (unless (or (null probability) (and (realp probability) (<= 0 probability 1)))
    (%invalid action ":PROBABILITY must be a real between 0 and 1, not ~S." probability))
  (unless (or (null times) (typep times 'unsigned-byte))
    (%invalid action ":TIMES must be a non-negative integer, not ~S." times))
  (unless (typep after 'unsigned-byte)
    (%invalid action ":AFTER must be a non-negative integer, not ~S." after))
  (unless (or (null when) (functionp when) (symbolp when))
    (%invalid action ":WHEN must be a function designator, not ~S." when))
  (%make-config :action action :probability probability :times times
                :after after :when when))

(defun disable-failpoint (name)
  "Remove any global configuration of NAME. Returns true if there was one.
Does not affect WITH-FAILPOINTS scopes."
  (bt:with-recursive-lock-held (*lock*)
    (prog1 (remhash name *configs*) (%rearm))))

(defun disable-all-failpoints ()
  "Remove every global failpoint configuration. Does not affect
WITH-FAILPOINTS scopes."
  (bt:with-recursive-lock-held (*lock*)
    (clrhash *configs*)
    (%rearm))
  (values))

(defun failpoint-enabled-p (name)
  "The action in effect for NAME in this thread, or NIL. :OFF counts as
enabled, since it still counts hits and can shadow a global setting."
  (let ((config (%find-config name)))
    (and config (config-action config))))

;;; Scoped configuration

(defun call-with-failpoints (specs thunk)
  "Call THUNK with the failpoints in SPECS enabled in the current thread
only. Each spec is a list (NAME ACTION &rest MODIFIERS) as for
ENABLE-FAILPOINT. Every spec is validated before THUNK runs. The settings
shadow global ones and outer scopes, are not seen by other threads
(including threads THUNK creates), and end when THUNK returns or exits."
  (let ((scoped *scoped*))
    (dolist (spec specs)
      (destructuring-bind (name action &rest modifiers) spec
        (push (cons name (apply #'%make-checked-config name action modifiers))
              scoped)))
    (let ((*scoped* scoped))
      (funcall thunk))))

(defmacro with-failpoints ((&rest bindings) &body body)
  "Run BODY with failpoints enabled in the current thread only. Each binding
is (NAME ACTION-FORM &rest MODIFIER-FORMS): NAME is not evaluated, while
ACTION-FORM and the modifier forms are, so a literal action needs quoting:

  (with-failpoints ((store/write-block '(:error disk-full) :after 2 :times 1))
    (run-import))

See CALL-WITH-FAILPOINTS for the scoping rules."
  `(call-with-failpoints
    (list ,@(mapcar (lambda (b)
                      (destructuring-bind (name action &rest modifiers) b
                        (unless (and (symbolp name) name)
                          (error "Failpoint name must be a non-NIL symbol, not ~S." name))
                        `(list ',name ,action ,@modifiers)))
                    bindings))
    (lambda () ,@body)))

;;; Registry queries

(defun %site-plist (site)
  "The plist describing SITE that FIND-FAILPOINT and LIST-FAILPOINTS return."
  (list :name (site-name site)
        :files (reverse (site-files site))
        :documentation (site-documentation site)
        :hits (site-hits site)
        :triggers (site-triggers site)
        :action (failpoint-enabled-p (site-name site))))

(defun find-failpoint (name)
  "A plist describing the registered site NAME, or NIL. :ACTION is the
action in effect in this thread."
  (let ((site (bt:with-recursive-lock-held (*lock*) (gethash name *sites*))))
    (and site (%site-plist site))))

(defun list-failpoints ()
  "Plists describing every registered site, sorted by name. Each has :NAME,
:FILES, :DOCUMENTATION, :HITS, :TRIGGERS and :ACTION (the action in effect
in this thread)."
  (let ((sites '()))
    (bt:with-recursive-lock-held (*lock*)
      (maphash (lambda (k site) (declare (ignore k)) (push site sites)) *sites*))
    (mapcar #'%site-plist
            (sort sites #'string<
                  :key (lambda (s) (let ((n (site-name s)))
                                     (format nil "~A::~A"
                                             (if (symbol-package n)
                                                 (package-name (symbol-package n))
                                                 "")
                                             (symbol-name n))))))))

(defun reset-failpoint-counts ()
  "Zero the hit and trigger counts of every site."
  (bt:with-recursive-lock-held (*lock*)
    (maphash (lambda (k site) (declare (ignore k))
               (setf (site-hits site) 0 (site-triggers site) 0))
             *sites*))
  (values))

;;; Hitting a site

(defun %fires-p (config args)
  "Apply the modifiers of CONFIG to one hit with context ARGS. The :WHEN
predicate runs without the lock; the counters and PRNG are updated under
it, so :AFTER and :TIMES stay exact across threads."
  (and (or (null (config-when config)) (apply (config-when config) args))
       (bt:with-recursive-lock-held (*lock*)
         (when (and (> (incf (config-seen config)) (config-after config))
                    (or (null (config-times config))
                        (< (config-fired config) (config-times config)))
                    (or (null (config-probability config))
                        (< (%random-unit) (config-probability config))))
           (incf (config-fired config))
           t))))

(defun %perform (name action args body)
  "Perform ACTION, already validated, at the failpoint NAME, whose context
arguments are ARGS and whose normal code is the thunk BODY. Returns what
the action returns, or BODY's values for the actions that run it."
  (if (symbolp action)
      (ecase action
        (:off (funcall body))
        (:break (break "Failpoint ~S triggered." name) (funcall body)))
      (destructuring-bind (kind &rest params) action
        (ecase kind
          (:error (apply #'error params))
          (:signal (apply #'signal params) (funcall body))
          (:warn (apply #'warn params) (funcall body))
          (:return (values-list params))
          (:sleep (sleep (first params)) (funcall body))
          (:call (apply (first params) args))
          (:invoke-restart (apply #'invoke-restart params))))))

(defun %hit (site args body)
  "Called by an armed FAILPOINT form. BODY is a thunk for the normal code."
  (bt:with-recursive-lock-held (*lock*)
    (incf (site-hits site)))
  (flet ((perform (action)
           ;; :OFF only counts hits, so it is not a trigger.
           (unless (eq action :off)
             (bt:with-recursive-lock-held (*lock*)
               (incf (site-triggers site))))
           (%perform (site-name site) action args body)))
    (let ((injected (and *observer* (funcall *observer* (site-name site) args))))
      (when injected
        (return-from %hit (perform injected))))
    (let ((config (%find-config (site-name site))))
      (if (and config (%fires-p config args))
          (perform (config-action config))
          (funcall body)))))

;;; The macro

(defmacro failpoint (spec &body body)
  "Mark BODY as a failpoint. SPEC is NAME or (NAME &rest ARGS): NAME is a
symbol naming the site, and the ARGS forms are context passed to :WHEN and
:CALL. ARGS are evaluated only when some failpoint is enabled, so they
should have no side effects. As with DEFUN, a leading string in a BODY of
more than one form is documentation.

When nothing is enabled, BODY runs after testing two special variables.
When :CL-FAILPOINTS-DISABLE is in *FEATURES* at macroexpansion time, the
form expands to (PROGN ,@BODY) and the site is not registered."
  (destructuring-bind (name &rest args) (if (consp spec) spec (list spec))
    (unless (and (symbolp name) name)
      (error "Failpoint name must be a non-NIL symbol, not ~S." name))
    (let ((doc (when (and (stringp (first body)) (rest body)) (pop body)))
          (file (let ((f (or *compile-file-truename* *load-truename*)))
                  (and f (namestring f)))))
      (if (member :cl-failpoints-disable *features*)
          `(progn ,@body)
          (let ((fn (gensym "FAILPOINT-BODY")))
            `(flet ((,fn () ,@body))
               (declare (dynamic-extent #',fn))
               (if (or *armed* *scoped*)
                   (%hit (load-time-value (ensure-site ',name ,file ,doc))
                         (list ,@args) #',fn)
                   (,fn))))))))
