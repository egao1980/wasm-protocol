(in-package #:wasm-protocol)

;;; Slice 4: host functions. Contract stub: to implement.

(defclass host-function (function-extern)
  ((type :initarg :type :reader host-function-type)
   (function :initarg :function :reader host-function-function)
   (name :initarg :name :initform nil :reader host-function-name)
   (identity :initform :unknown))
  (:documentation "A function written in Lisp, importable by any engine. TYPE is a
func-type, FUNCTION is called with wasm values and returns the results as
multiple values, NAME is a string for reports or NIL."))

(defun designator-val-type (designator)
  (if (typep designator 'val-type) designator (make-val-type designator)))

(defun make-host-function (type function &key name)
  "A host-function of TYPE: a func-type, or a list (params results) of val-type
designators such as '((:i32 :i32) (:i32))."
  (make-instance
   'host-function
   :type (etypecase type
           (func-type type)
           (list (destructuring-bind (params results) type
                   (make-instance 'func-type
                                  :params (mapcar (lambda (d) (cons nil (designator-val-type d)))
                                                  params)
                                  :results (mapcar #'designator-val-type results)))))
   :function (coerce function 'function)
   :name name))

(defmethod extern-type ((function host-function))
  (let ((type (host-function-type function)))
    (make-instance 'func-type :params (copy-list (func-type-params type))
                              :results (copy-list (func-type-results type)))))

(defun host-type-identity (object type)
  "The identity of host OBJECT's func-type TYPE, cached in its IDENTITY slot; NIL
when TYPE names a type index (a host type has no type context)."
  (let ((cached (slot-value object 'identity)))
    (if (eq cached :unknown)
        (setf (slot-value object 'identity)
              (handler-case (func-type-identity type)
                (wasm-validation-error () nil)))
        cached)))

(defmethod extern-type-identity ((function host-function))
  (host-type-identity function (host-function-type function)))

(defun convert-host-results (results types)
  (unless (and (listp results) (= (length results) (length types)))
    (error 'wasm-value-error
           :value results
           :message (format nil "arity mismatch: ~D result~:P, expected ~D"
                            (if (listp results) (length results) 0) (length types))))
  (mapcar #'to-wasm-value results types))

(defmethod call-function ((function host-function) args &key fuel max-depth)
  "Call the host function. A Lisp error that is not a trap, uncaught exception,
host error or not-supported is signalled again as wasm-host-error from a handler
of the original (its restarts stay live), with :CALL *CURRENT-CALL* and the
restarts USE-VALUE (a list of results) and RETRY-INSTRUCTION (call the host
function again). A wasm-exception passes through as it is, so a wasm try_table
above can catch it. Results are converted against the result types outside the
handler."
  (declare (ignore fuel max-depth))
  (convert-host-results
   (block call
     (loop
       (block attempt
         (handler-bind
             ((error (lambda (c)
                       (unless (typep c '(or wasm-trap wasm-exception wasm-host-error wasm-not-supported))
                         (restart-case (error 'wasm-host-error :cause c :function function
                                                               :arguments args
                                                               :call *current-call*)
                           (use-value (results)
                             :report "Return RESULTS (a list) from the host function."
                             :interactive (lambda ()
                                            (format *query-io* "Results (evaluated list): ")
                                            (force-output *query-io*)
                                            (list (eval (read *query-io*))))
                             (return-from call results))
                           (retry-instruction ()
                             :report "Call the host function again."
                             (return-from attempt)))))))
           (return-from call
             (multiple-value-list (apply (host-function-function function) args)))))))
   (func-type-results (host-function-type function))))

;;; Tags and exceptions (3.0 slice 4)

(defclass host-tag (tag-extern)
  ((identity :initform :unknown))
  (:documentation "A tag made by MAKE-HOST-TAG."))

(defun make-host-tag (params &key name)
  "A fresh tag-extern whose type has PARAMS (val-types, as MAKE-VAL-TYPE gives
them, or their designators) and no results. NAME (\"e\" for $e) is used in
reports. Each call makes a new tag: tags compare with EQ. Its type identity
(EXTERN-TYPE-IDENTITY) is that of a final singleton function type."
  (make-instance 'host-tag
                 :type (make-instance 'func-type
                                      :params (mapcar (lambda (d) (cons nil (designator-val-type d)))
                                                      params)
                                      :results '())
                 :name name))

(defmethod extern-type-identity ((tag host-tag))
  (host-type-identity tag (tag-extern-func-type tag)))

(defmethod extern-type ((tag tag-extern))
  (let ((type (tag-extern-func-type tag)))
    (make-instance 'func-type :params (copy-list (func-type-params type)) :results '())))

(defun make-exception-object (tag values)
  "An exception-object of TAG (a tag-extern) with VALUES converted against the
tag's params by TO-WASM-VALUE. Signals wasm-value-error for a wrong number of
values or a value that does not fit."
  (unless (typep tag 'tag-extern)
    (error 'wasm-value-error :message "type mismatch: not a tag" :value tag))
  (let ((params (mapcar #'cdr (func-type-params (extern-type tag)))))
    (unless (and (listp values) (= (length values) (length params)))
      (error 'wasm-value-error
             :value values
             :message (format nil "arity mismatch: ~D value~:P, expected ~D"
                              (if (listp values) (length values) 0) (length params))))
    (make-instance 'exception-object :tag tag
                                     :values (mapcar #'to-wasm-value values params))))

(defun throw-exception (tag &rest values)
  "Signal, with ERROR, a wasm-exception of a new exception-object of TAG and
VALUES (from Lisp: a host function, say). Values that do not fit TAG's params
signal wasm-value-error first."
  (error 'wasm-exception :object (make-exception-object tag values)
                         :call *current-call*))
