(in-package #:wasm-protocol/debug-tests)

;;; Slice 5: redefine-fields, the protocol's part (reading, refusals,
;;; validation, the merged module); the engine records what it receives.

(defparameter *live*
  "(module
  (type $t (func (result i32)))
  (func $f (result i32) (i32.const 1))
  (func $g (result i32) (call $f))
  (global $c (mut i32) (i32.const 0))
  (global $k i64 (i64.const 0))
  (table $tb 1 funcref)
  (memory $mem 1))")

(defun live-instance (&optional (text *live*) (capabilities *all-capabilities*))
  (make-instance 'stub-instance
                 :engine (make-instance 'stub-engine :capabilities capabilities)
                 :module (module-of text)))

(deftest debug-redefine-string
  (let* ((instance (live-instance))
         (old (instance-module instance))
         (old-fields (copy-list (module-fields old)))
         (old-f (first (module-funcs old)))
         (fields (redefine-fields instance "(func $f (result i32) (i32.const 2))
                                              (func $h (result i32) (call $f))"))
         (merged (instance-module instance))
         (entries (logged (instance-engine instance) :redefine)))
    (ok (= 2 (length fields)) "the fields read")
    (ok (equal '("f" "h") (mapcar #'func-name fields)))
    (ok (= 1 (length entries)) "the engine is called once")
    (destructuring-bind (&optional e-instance e-fields e-replaces e-module) (first entries)
      (ok (eq instance e-instance))
      (ok (equal fields e-fields) "the engine receives the fields read")
      (ok (and (= 1 (length e-replaces))
               (eq (first fields) (car (first e-replaces)))
               (eq old-f (cdr (first e-replaces))))
          "and the replaces ((new . old))")
      (ok (eq merged e-module) "the merged module is the instance's module now"))
    (ok (not (eq old merged)) "a fresh module")
    (ok (equal (append (substitute (first fields) old-f old-fields) (list (second fields)))
               (module-fields merged))
        "OLD replaced by NEW in place, the other fields appended")
    (ok (equal old-fields (module-fields old)) "the old module is not modified")
    (ok (eq old-f (first (module-funcs old))))
    (ok (eql 0 (idx-value (first (instruction-args (first (func-body (second fields)))))))
        "$f resolves to the old index")))

(deftest debug-redefine-list
  (let* ((instance (live-instance))
         (old (instance-module instance))
         (old-fields (copy-list (module-fields old))))
    (multiple-value-bind (fields kind replaces)
        (read-wat-input (w "(global $c (mut i32) (i32.const 5))
                            (func $e (export `e`) (result i32) (global.get $c))")
                        :module old :redefine t)
      (ok (eq :fields kind))
      (ok (equal fields (redefine-fields instance fields :replaces replaces))
          "returns the fields given")
      (destructuring-bind (&optional e-instance e-fields e-replaces e-module)
          (first (logged (instance-engine instance) :redefine))
        (declare (ignore e-instance))
        (ok (equal fields e-fields))
        (ok (equal replaces e-replaces))
        (ok (eq e-module (instance-module instance))))
      (ok (equal (append (substitute (first fields) (cdr (first replaces)) old-fields)
                         (rest fields))
                 (module-fields (instance-module instance)))
          "global in place; the func and its inline export appended")
      (ok (equal old-fields (module-fields old))))))

(deftest debug-redefine-same-type-accepted
  (dolist (source '("(func $f (type $t) (i32.const 5))"
                    "(func $f (param) (result i32) (i32.const 5))"
                    "(global $c (mut i32) (i32.const 3))"
                    "(table $tb 2 funcref)"
                    "(memory $mem 2)"
                    "(type $t (func (result i32)))"))
    (let ((instance (live-instance)))
      (ok (and (null (caught (redefine-fields instance source)))
               (= 1 (length (logged (instance-engine instance) :redefine))))
          (format nil "accepted: ~A" source)))))

(defun refused-p (source prefix &optional (text *live*))
  "SOURCE is refused with a wasm-access-error starting with PREFIX; the engine is
not called and the instance's module stays."
  (let* ((instance (live-instance text))
         (old (instance-module instance))
         (c (caught (redefine-fields instance (w source)))))
    (and (access-error-p c prefix)
         (null (stub-log (instance-engine instance)))
         (eq old (instance-module instance)))))

(deftest debug-redefine-refusals
  (ok (refused-p "(i32.const 1)" "not module fields"))
  (ok (refused-p "(module (func))" "not module fields"))
  (ok (refused-p "(import `m` `f` (func))" "cannot add an import to a live instance"))
  (ok (refused-p "(start $f)" "cannot add a start to a live instance"))
  (ok (refused-p "(func $f (result i64) (i64.const 1))" "type of a live field cannot change")
      "function results")
  (ok (refused-p "(func $f (param i32) (result i32) (i32.const 1))"
                 "type of a live field cannot change")
      "function params")
  (ok (refused-p "(global $k i32 (i32.const 0))" "type of a live field cannot change")
      "global value type")
  (ok (refused-p "(global $c i32 (i32.const 0))" "type of a live field cannot change")
      "global mutability")
  (ok (refused-p "(table $tb 1 externref)" "type of a live field cannot change")
      "table ref type"))

(deftest debug-redefine-refuses-type-changes
  (let ((text "(module (type $s (struct (field i32))) (rec (type $a (struct)) (type $b (struct (field (ref $a))))))"))
    (ok (refused-p "(type $s (struct (field i64)))" "type of a live field cannot change" text)
        "a type definition")
    (let* ((instance (live-instance text))
           (old (find-if (lambda (f) (typep f 'rec-group)) (module-fields (instance-module instance)))))
      (flet ((redefine (group-text)
               (let ((new (first (module-fields (read-wat group-text)))))
                 (caught (redefine-fields instance (list new) :replaces (list (cons new old)))))))
        (ok (access-error-p (redefine "(module (rec (type $a (array i8)) (type $b (struct (field (ref $a))))))")
                            "type of a live field cannot change")
            "a rec group")))))

(deftest debug-redefine-validation-errors
  (dolist (source '("(func $f (result i32) (i64.const 1))"
                    "(func $z (call 99))"
                    "(global $n i32 (i64.const 0))"))
    (let* ((instance (live-instance))
           (old (instance-module instance)))
      (ok (typep (caught (redefine-fields instance source)) 'wasm-validation-error)
          (format nil "refused: ~A" source))
      (ok (null (stub-log (instance-engine instance))) "the engine is not called")
      (ok (eq old (instance-module instance))))))

;;; #22: an engine that installs the fields, then fails as a segment would.

(defclass failing-instance (stub-instance)
  ((failure :initarg :failure :reader failing-failure)))

(defmethod engine-redefine-fields ((instance failing-instance) fields replaces module)
  (call-next-method)
  (error (failing-failure instance)))

(defun failing-redefinition (failure)
  "Redefine $f on an instance whose engine then signals FAILURE. Returns the old
module, the module seen when FAILURE is signalled, the module after it unwound."
  (let* ((instance (make-instance 'failing-instance
                                  :engine (make-instance 'stub-engine)
                                  :module (module-of *live*)
                                  :failure failure))
         (old (instance-module instance))
         (seen nil))
    (handler-case
        (handler-bind ((error (lambda (c)
                                (declare (ignore c))
                                (setf seen (instance-module instance)))))
          (redefine-fields instance "(func $f (result i32) (i32.const 2))"))
      (error () nil))
    (values old seen (instance-module instance))))

(deftest debug-redefine-segment-trap
  (multiple-value-bind (old seen after)
      (failing-redefinition (make-condition 'wasm-memory-out-of-bounds))
    (ok (not (eq old seen)) "the merged module is current when the trap is signalled")
    (ok (eq seen after) "and stays after the trap unwinds")
    (ok (= 2 (first (instruction-args (first (func-body (first (module-funcs after))))))) "it holds the new $f")))

(deftest debug-redefine-other-error-keeps-module
  (multiple-value-bind (old seen after)
      (failing-redefinition (make-condition 'wasm-access-error :message "maximum below current size"))
    (ok (eq old seen))
    (ok (eq old after) "an error that is not a trap leaves the old module")))
