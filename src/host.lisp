(in-package #:wasm-protocol)

;;; Slice 4: host functions. Contract stub: to implement.

(defclass host-function (function-extern)
  ((type :initarg :type :reader host-function-type)
   (function :initarg :function :reader host-function-function)
   (name :initarg :name :initform nil :reader host-function-name))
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

(defun convert-host-results (results types)
  (unless (and (listp results) (= (length results) (length types)))
    (error 'wasm-value-error
           :value results
           :message (format nil "arity mismatch: ~D result~:P, expected ~D"
                            (if (listp results) (length results) 0) (length types))))
  (mapcar #'to-wasm-value results types))

(defmethod call-function ((function host-function) args &key fuel max-depth)
  "Call the host function. A Lisp error that is not a trap, host error or
not-supported is signalled again as wasm-host-error from a handler of the
original (its restarts stay live), with :CALL *CURRENT-CALL* and the restarts
USE-VALUE (a list of results) and RETRY-INSTRUCTION (call the host function
again). Results are converted against the result types outside the handler."
  (declare (ignore fuel max-depth))
  (convert-host-results
   (block call
     (loop
       (block attempt
         (handler-bind
             ((error (lambda (c)
                       (unless (typep c '(or wasm-trap wasm-host-error wasm-not-supported))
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
