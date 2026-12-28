;;;; src/env.lisp — configure failpoints from a string or environment variable.
;;;;
;;;; Grammar (whitespace is allowed around tokens):
;;;;
;;;;   spec      := entry { ";" entry }          ; empty entries are ignored
;;;;   entry     := name "=" term
;;;;   term      := { modifier } action [ "(" [ value { "," value } ] ")" ]
;;;;   modifier  := integer ">"                  ; :AFTER   skip N hits first
;;;;              | number "%"                   ; :PROBABILITY  N percent
;;;;              | integer "*"                  ; :TIMES   fire at most N times
;;;;   action    := off | break | error | signal | warn | return | sleep
;;;;              | call | invoke-restart        ; case-insensitive
;;;;   value     := number | string | symbol
;;;;
;;;; Example: "store/write-block = 2>50%1*error(disk-full, :path, \"/tmp\")"
;;;;
;;;; Nothing is evaluated and no symbol is interned, except keywords. Names
;;;; and symbols are upcased. A symbol is PKG:NAME, PKG::NAME, :KEYWORD, or
;;;; a bare NAME looked up in the PACKAGE argument. A bare failpoint name is
;;;; first looked up among the registered sites.

(in-package #:cl-failpoints)

(define-condition invalid-failpoint-spec (error)
  ((spec :initarg :spec :reader invalid-failpoint-spec-spec)
   (position :initarg :position :reader invalid-failpoint-spec-position)
   (reason :initarg :reason :reader invalid-failpoint-spec-reason))
  (:report (lambda (c s)
             (format s "Invalid failpoint spec at position ~D: ~A~%  ~A~%  ~A^"
                     (invalid-failpoint-spec-position c)
                     (invalid-failpoint-spec-reason c)
                     (invalid-failpoint-spec-spec c)
                     (make-string (invalid-failpoint-spec-position c)
                                  :initial-element #\Space))))
  (:documentation "Signalled for a malformed failpoint configuration string."))

(loop for (reader documentation)
        in '((invalid-failpoint-spec-spec "The configuration string that failed to parse.")
             (invalid-failpoint-spec-position
              "The position in the string, counted from 0, where parsing failed.")
             (invalid-failpoint-spec-reason "What was wrong there, as a string."))
      do (setf (documentation reader 'function) documentation))

;;; Tokens

(defun %number-token-p (s)
  "True when S is [sign] digits [ \"/\" digits | [\".\" digits] [exponent] ]."
  (let ((i 0) (n (length s)))
    (labels ((digits () (let ((start i))
                          (loop while (and (< i n) (digit-char-p (char s i))) do (incf i))
                          (> i start)))
             (at (chars) (and (< i n) (find (char s i) chars))))
      (when (at "+-") (incf i))
      (and (digits)
           (cond ((at "/") (incf i) (digits))
                 (t (when (at ".") (incf i) (unless (digits) (return-from %number-token-p nil)))
                    (when (at "eEdDfFsSlL")
                      (incf i) (when (at "+-") (incf i))
                      (unless (digits) (return-from %number-token-p nil)))
                    t))
           (= i n)))))

(defun %parse-number (s)
  "Parse S, already checked by %NUMBER-TOKEN-P. Floats default to doubles.
Returns the number, or NIL when this Lisp's reader can't make one from S:
a ratio with a zero denominator, or a float outside its range. Which floats
are out of range depends on the implementation."
  (handler-case
      (with-standard-io-syntax
        (let ((*read-eval* nil) (*read-default-float-format* 'double-float))
          (values (read-from-string s))))
    (error () nil)))

(defun %resolve-symbol (token package fail)
  "The existing symbol TOKEN names, or call FAIL. Interns only keywords."
  (let ((colon (position #\: token)))
    (flet ((lookup (name pkg)
             (multiple-value-bind (symbol status) (find-symbol (string-upcase name) pkg)
               (unless status
                 (funcall fail "no symbol named ~A in package ~A"
                          (string-upcase name) (package-name pkg)))
               symbol)))
      (cond ((eql colon 0)
             (let ((name (string-left-trim ":" token)))
               (when (or (zerop (length name)) (find #\: name))
                 (funcall fail "malformed keyword ~S" token))
               (intern (string-upcase name) '#:keyword)))
            (colon
             (let* ((pkg-name (subseq token 0 colon))
                    (name (string-left-trim ":" (subseq token colon)))
                    (pkg (find-package (string-upcase pkg-name))))
               (unless pkg (funcall fail "no package named ~A" (string-upcase pkg-name)))
               (when (or (zerop (length name)) (find #\: name)
                         (> (- (length token) colon (length name)) 2))
                 (funcall fail "malformed symbol ~S" token))
               (lookup name pkg)))
            (t (lookup token package))))))

(defun %resolve-failpoint-name (token package fail)
  "Symbol naming a failpoint. A bare name matching exactly one registered
site's name resolves to it; otherwise as %RESOLVE-SYMBOL."
  (if (find #\: token)
      (%resolve-symbol token package fail)
      (let* ((name (string-upcase token))
             (matches (bt:with-recursive-lock-held (*lock*)
                        (loop for symbol being the hash-keys of *sites*
                              when (string= (symbol-name symbol) name) collect symbol))))
        (cond ((null (rest matches))
               (or (first matches)
                   (%resolve-symbol token package
                                    (lambda (&rest args)
                                      (declare (ignore args))
                                      (funcall fail "no failpoint named ~A is loaded, and no symbol ~A exists in ~A; qualify it with its package"
                                               name name (package-name package))))))
              (t (funcall fail "~A is ambiguous: ~{~S~^, ~}; qualify it with its package"
                          name (sort (mapcar (lambda (s) (format nil "~S" s)) matches)
                                     #'string<)))))))

;;; Parser

(defparameter *action-names*
  '(("OFF" . :off) ("BREAK" . :break) ("ERROR" . :error) ("SIGNAL" . :signal)
    ("WARN" . :warn) ("RETURN" . :return) ("SLEEP" . :sleep) ("CALL" . :call)
    ("INVOKE-RESTART" . :invoke-restart))
  "The action names a configuration string may use, each with its action
keyword.")

(defun parse-failpoint-spec (string &key (package *package*))
  "Parse STRING (see the grammar at the top of env.lisp) into a list of specs
(NAME ACTION &rest MODIFIERS), suitable for CALL-WITH-FAILPOINTS. Every spec
is validated. Signals INVALID-FAILPOINT-SPEC on any error."
  (let ((pos 0) (len (length string))
        (package (or (find-package package) (error "No package ~S." package)))
        (specs '()))
    (labels ((fail (control &rest args)
               (error 'invalid-failpoint-spec :spec string :position (min pos len)
                                              :reason (apply #'format nil control args)))
             (fail-at (where control &rest args)
               (setf pos where)
               (apply #'fail control args))
             (peek () (and (< pos len) (char string pos)))
             (skip-ws ()
               (loop while (and (peek) (member (peek) '(#\Space #\Tab #\Newline #\Return)))
                     do (incf pos)))
             (token-char-p (c)
               (and c (not (member c '(#\; #\= #\( #\) #\, #\" #\Space #\Tab #\Newline #\Return)))))
             (token (what)
               (skip-ws)
               (let ((start pos))
                 (loop while (token-char-p (peek)) do (incf pos))
                 (when (= start pos) (fail "expected ~A" what))
                 (values (subseq string start pos) start)))
             (string-literal ()
               (incf pos)               ; opening quote
               (with-output-to-string (out)
                 (loop
                   (let ((c (peek)))
                     (cond ((null c) (fail "unterminated string"))
                           ((char= c #\") (incf pos) (return))
                           ((char= c #\\)
                            (incf pos)
                            (unless (peek) (fail "unterminated string"))
                            (write-char (peek) out) (incf pos))
                           (t (write-char c out) (incf pos)))))))
             (number-value (tok start)
               ;; TOK, a number token found at START, as a number.
               (or (%parse-number tok)
                   (fail-at start "~A is not a number this Lisp can represent" tok)))
             (value ()
               (skip-ws)
               (if (eql (peek) #\")
                   (string-literal)
                   (multiple-value-bind (tok start) (token "a number, string or symbol")
                     (if (%number-token-p tok)
                         (number-value tok start)
                         (%resolve-symbol tok package
                                          (lambda (&rest args) (apply #'fail-at start args)))))))
             (arguments ()
               ;; After "(": values separated by commas, then ")".
               (incf pos)
               (skip-ws)
               (if (eql (peek) #\))
                   (progn (incf pos) '())
                   (loop collect (value)
                         do (skip-ws)
                            (case (peek)
                              (#\, (incf pos))
                              (#\) (incf pos) (loop-finish))
                              (t (fail "expected \",\" or \")\""))))))
             (modifiers (tok start)
               ;; Leading N>, N%, N* groups of TOK; returns plist and the rest.
               (let ((i 0) (plist '()))
                 (loop
                   (let ((mark (position-if (lambda (c) (find c ">%*")) tok :start i)))
                     (unless (and mark (> mark i) (%number-token-p (subseq tok i mark)))
                       (return))
                     (let* ((n (number-value (subseq tok i mark) (+ start i)))
                            (key (ecase (char tok mark) (#\> :after) (#\% :probability) (#\* :times))))
                       (when (getf plist key)
                         (fail-at (+ start i) "~(~S~) given twice" key))
                       (case key
                         ((:after :times)
                          (unless (typep n 'unsigned-byte)
                            (fail-at (+ start i) "~(~S~) needs a non-negative integer, not ~A" key n)))
                         (:probability
                          (unless (and (realp n) (<= 0 n 100))
                            (fail-at (+ start i) "a percentage must be between 0 and 100, not ~A" n))
                          (setf n (if (floatp n) (/ n 100) (/ (rational n) 100)))))
                       (setf (getf plist key) n
                             i (1+ mark)))))
                 (values (loop for key in '(:after :probability :times)
                               when (getf plist key) append (list key (getf plist key)))
                         (subseq tok i) (+ start i))))
             (entry ()
               (multiple-value-bind (name-tok name-start) (token "a failpoint name")
                 (let ((name (%resolve-failpoint-name
                              name-tok package (lambda (&rest args) (apply #'fail-at name-start args)))))
                   (when (assoc name specs)
                     (fail-at name-start "failpoint ~S configured twice" name))
                   (skip-ws)
                   (unless (eql (peek) #\=) (fail "expected \"=\" after the failpoint name"))
                   (incf pos)
                   (multiple-value-bind (term term-start) (token "an action")
                     (multiple-value-bind (mods action-tok action-start) (modifiers term term-start)
                       (let ((kind (cdr (assoc action-tok *action-names* :test #'string-equal))))
                         (unless kind
                           (fail-at action-start "unknown action ~S; expected one of ~{~(~A~)~^, ~}"
                                    action-tok (mapcar #'car *action-names*)))
                         (skip-ws)
                         (let* ((args (when (eql (peek) #\() (arguments)))
                                (action (cond ((member kind '(:off :break))
                                               (when args
                                                 (fail-at action-start "~(~A~) takes no arguments" kind))
                                               kind)
                                              (t (cons kind args)))))
                           (handler-case
                               (apply #'%make-checked-config name action mods)
                             (invalid-failpoint-action (e)
                               (fail-at action-start "~A" e)))
                           (push (list* name action mods) specs)))))))))
      (loop
        (skip-ws)
        (cond ((null (peek)) (return))
              ((eql (peek) #\;) (incf pos))
              (t (entry)
                 (skip-ws)
                 (case (peek)
                   ((nil) (return))
                   (#\; (incf pos))
                   (t (fail "expected \";\" or the end of the spec"))))))
      (nreverse specs))))

;;; Applying a spec

(defun configure-failpoints (string &key (package *package*))
  "Parse STRING with PARSE-FAILPOINT-SPEC and enable every failpoint in it
globally. Nothing is enabled unless the whole string is valid. Returns the
list of names enabled."
  (let ((specs (parse-failpoint-spec string :package package)))
    (dolist (spec specs)
      (apply #'enable-failpoint spec))
    (mapcar #'first specs)))

(defun configure-failpoints-from-environment (&key (variable "CL_FAILPOINTS")
                                                   (package *package*))
  "Configure failpoints from the environment variable VARIABLE, as by
CONFIGURE-FAILPOINTS. Returns the names enabled, or NIL when VARIABLE is
unset or empty."
  (let ((value (uiop:getenv variable)))
    (when (and value (plusp (length (string-trim '(#\Space #\Tab) value))))
      (configure-failpoints value :package package))))
