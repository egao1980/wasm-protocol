(in-package #:wasm-protocol)

;;; Slice 4: engines, instances, externs, instantiate, invoke, state access.
;;; Contract stub: to implement.

(defclass wasm-engine ()
  ((max-depth :initarg :max-depth :initform 10000 :accessor engine-max-depth)
   (fuel :initarg :fuel :initform nil :accessor engine-fuel))
  (:documentation "Abstract engine. MAX-DEPTH and FUEL (NIL: no bound) are the
defaults of every call. Engines subclass it."))

(defclass wasm-instance ()
  ((engine :initarg :engine :reader instance-engine)
   (module :initarg :module :reader instance-module)
   (export-contexts :initform '() :accessor %instance-export-contexts))
  (:documentation "An instantiated module. Engines subclass it; the protocol fixes
no index-space sizes. INSTANTIATE records, per export name, the type context its
extern's type indices refer to (the module that defined it)."))

;;; What an engine implements

(defgeneric engine-instantiate (engine module externs)
  (:documentation "Engine: instantiate MODULE with EXTERNS, one checked extern per
import in import order. Returns a wasm-instance."))

(defgeneric call-function (function args &key fuel max-depth on-start)
  (:documentation "Call FUNCTION with ARGS (wasm values). Returns a list of values.
Engine for its functions; the protocol for host functions. ON-START, a function
or NIL: the engine calls it in the calling thread with the wasm-call the function
runs in (a new one, or the running one it joins), before the first instruction. A
host function has no wasm-call of its own, and an engine without wasm-calls none
at all: they ignore ON-START."))

(defgeneric instance-exports (instance)
  (:documentation "Engine: a list of (name . extern), in export order."))

(defgeneric instance-extern (instance kind index)
  (:documentation "Engine: the extern at INDEX of index space KIND (:func :table
:memory :global :tag), imports first; NIL when out of range."))

(defgeneric extern-type (extern)
  (:documentation "Engine: EXTERN's type as a fresh model node: a func-type, table,
memory (current size as minimum) or global."))

(defgeneric global-value (global)
  (:documentation "Engine: the value of GLOBAL."))

(defgeneric (setf global-value) (value global)
  (:documentation "Engine; the protocol converts VALUE and refuses immutable
globals. Engine methods must not specialise VALUE."))

(defgeneric memory-size (memory)
  (:documentation "Engine: the size of MEMORY in pages."))

(defgeneric memory-grow (memory delta)
  (:documentation "Engine: grow MEMORY by DELTA pages; the old size, or NIL."))

(defgeneric memory-read (memory address length)
  (:documentation "Engine: a fresh octet vector of LENGTH octets at ADDRESS. The
protocol checks the bounds first."))

(defgeneric memory-write (memory address octets)
  (:documentation "Engine: write OCTETS at ADDRESS; returns OCTETS. The protocol
checks the bounds first."))

(defgeneric table-size (table)
  (:documentation "Engine: the number of elements of TABLE."))

(defgeneric table-grow (table delta &optional init)
  (:documentation "Engine: grow TABLE by DELTA elements set to INIT (converted by
the protocol, default :null); the old size, or NIL."))

(defgeneric table-ref (table index)
  (:documentation "Engine: the reference at INDEX. The protocol checks INDEX."))

(defgeneric (setf table-ref) (value table index)
  (:documentation "Engine; the protocol checks INDEX and converts VALUE. Engine
methods must not specialise VALUE."))

;;; Protocol defaults

(defgeneric extern-kind (extern)
  (:documentation "The kind of EXTERN: :func :table :memory :global :tag (open to new
kinds).")
  (:method ((extern function-extern)) :func)
  (:method ((extern global-extern)) :global)
  (:method ((extern memory-extern)) :memory)
  (:method ((extern table-extern)) :table)
  (:method ((extern tag-extern)) :tag))

(defgeneric instance-export (instance name)
  (:documentation "The extern INSTANCE exports as NAME, or NIL.")
  (:method ((instance wasm-instance) name)
    (cdr (assoc name (instance-exports instance) :test #'string=))))

;;; Checks around state access, once for every engine

(defun access-error (object control &rest arguments)
  (error 'wasm-access-error :message (apply #'format nil control arguments)
                            :object object))

(defmethod (setf global-value) :around (value (global global-extern))
  (let ((type (extern-type global)))
    (unless (global-mutable type)
      (access-error global "global is immutable"))
    (call-next-method (to-wasm-value value (global-val-type type)) global)))

(defun check-memory-range (memory address length)
  (unless (and (typep address '(integer 0)) (typep length '(integer 0))
               (<= (+ address length) (* (memory-size memory) 65536)))
    (access-error memory "out of bounds memory access")))

(defmethod memory-read :before ((memory memory-extern) address length)
  (check-memory-range memory address length))

(defmethod memory-write :before ((memory memory-extern) address octets)
  (check-memory-range memory address (length octets)))

(defun check-table-index (table index)
  (unless (and (integerp index) (< -1 index (table-size table)))
    (access-error table "out of bounds table access")))

(defmethod table-ref :before ((table table-extern) index)
  (check-table-index table index))

(defmethod (setf table-ref) :around (value (table table-extern) index)
  (check-table-index table index)
  (call-next-method (to-wasm-value value (table-ref-type (extern-type table))) table index))

(defmethod table-grow :around ((table table-extern) delta &optional (init :null))
  (call-next-method table delta (to-wasm-value init (table-ref-type (extern-type table)))))

;;; Linking

(defun limits-match-p (provided wanted)
  "PROVIDED limits match WANTED: the same address type, min not smaller; when
WANTED has a max, PROVIDED has one and it is not larger."
  (and (eq (limits-address-type provided) (limits-address-type wanted))
       (>= (limits-min provided) (limits-min wanted))
       (or (null (limits-max wanted))
           (and (limits-max provided) (<= (limits-max provided) (limits-max wanted))))))

(defun import-func-signature (import module)
  (let* ((use (import-desc import))
         (use (typecase use
                (func (func-type-use use))
                (tag (tag-type-use use))
                (t use)))
         (params (type-use-params use))
         (results (type-use-results use)))
    (if (or params results (null (type-use-index use)))
        (cons (mapcar #'cdr params) results)
        (let* ((index (idx-value (type-use-index use)))
               (def (nth index (module-types module)))
               (type (and def (type-def-type def))))
          (if (typep type 'func-type)
              (cons (mapcar #'cdr (func-type-params type)) (func-type-results type))
              (cons nil nil))))))

(defun import-type-identity (import module)
  "The canonical-type of IMPORT's function or tag type in MODULE's type space (an
inline type use included), or NIL. Cached per module under WITH-IDENTITY-CACHES."
  (let* ((desc (import-desc import))
         (use (typecase desc
                (func (func-type-use desc))
                (tag (tag-type-use desc))))
         (n (and use (module-type-use-index module use))))
    (when (integerp n)
      (let ((ids (context-identities module)))
        (and (< -1 n (length ids)) (svref ids n))))))

(defun func-type-matches-p (import module extern context relation)
  "The function or tag type of EXTERN (of CONTEXT) matches IMPORT's of MODULE.
When EXTERN has a type identity, by identities: RELATION :subtype (declared
subtyping) or :equivalent (the same type); else structurally."
  (let* ((theirs (extern-type-identity extern))
         (mine (and theirs (import-type-identity import module))))
    (if mine
        (ecase relation
          (:subtype (canonical-subtype-p theirs mine))
          (:equivalent (eq theirs mine)))
        (let ((have (extern-type extern)))
          (func-types-equivalent-across-p
           (import-func-signature import module) module
           (cons (mapcar #'cdr (func-type-params have)) (func-type-results have)) context)))))

(defun extern-matches-p (import extern module &optional context)
  "EXTERN matches IMPORT of MODULE. CONTEXT is the type context of EXTERN's type
(the module that defined it), for type indices in its reference types. Functions
and tables need the same type, an immutable global a subtype, a mutable one the
same type."
  (and (typep extern 'wasm-extern)
       (eq (extern-kind extern) (import-kind import))
       (let ((desc (import-desc import))
             (have (extern-type extern)))
         (ecase (import-kind import)
           (:func (func-type-matches-p import module extern context :subtype))
           (:table
            (and (same-types-across-p (list (table-ref-type desc)) module
                                      (list (table-ref-type have)) context)
                 (limits-match-p (table-limits have) (table-limits desc))))
           (:memory
            (limits-match-p (memory-limits have) (memory-limits desc)))
           (:tag (func-type-matches-p import module extern context :equivalent))
           (:global
            (and (eq (not (global-mutable desc)) (not (global-mutable have)))
                 (if (global-mutable desc)
                     (same-types-across-p (list (global-val-type desc)) module
                                          (list (global-val-type have)) context)
                     (val-type-matches-across-p (global-val-type have) context
                                                (global-val-type desc) module))))))))

(defun provided-extern (imports import)
  "Values: the extern IMPORTS provide for IMPORT (or NIL) and the type context of
its type: what INSTANTIATE recorded for that export, else the providing
instance's module; NIL for an alist provider."
  (let ((entry (assoc (import-module import) imports :test #'string=)))
    (when entry
      (let ((provider (cdr entry))
            (name (import-name import)))
        (if (typep provider 'wasm-instance)
            (values (instance-export provider name)
                    (let ((recorded (assoc name (%instance-export-contexts provider)
                                           :test #'string=)))
                      (if recorded (cdr recorded) (instance-module provider))))
            (values (cdr (assoc name provider :test #'string=)) nil))))))

(defun resolve-import (imports import module)
  "The checked extern for IMPORT, and the type context of its type. Signals
wasm-link-error with a USE-VALUE restart; the extern supplied is checked again
(with no type context)."
  (multiple-value-bind (extern context) (provided-extern imports import)
    (loop
      (let ((message (cond ((null extern) "unknown import")
                           ((not (extern-matches-p import extern module context))
                            "incompatible import type"))))
        (unless message (return (values extern context)))
        (restart-case (error 'wasm-link-error :message message :import import :extern extern)
          (use-value (new)
            :report "Supply an extern for this import."
            :interactive (lambda ()
                           (format *query-io* "Extern (evaluated): ")
                           (force-output *query-io*)
                           (list (eval (read *query-io*))))
            (setf extern new context nil)))))))

(defun export-contexts (module import-contexts)
  "(name . context) for each export of MODULE: the context of the matched extern
for a re-exported import (IMPORT-CONTEXTS in import order), else MODULE."
  (let ((imports (module-imports module)))
    (loop for export in (module-exports module)
          collect (let* ((kind (export-kind export))
                         (k (idx-value (export-index export)))
                         (n -1)
                         (imported (loop for import in imports
                                         for context in import-contexts
                                         when (and (eq (import-kind import) kind)
                                                   (eql (incf n) k))
                                           return (list context))))
                    (cons (export-name export) (if imported (first imported) module))))))

(defun instantiate (engine module &key imports (validate t))
  "Instantiate MODULE on ENGINE: a wasm-module, WAT text (a string) or forms (a
list, see READ-WAT-FORMS), read with READ-WAT. VALIDATE runs validate-module
first. IMPORTS: an alist (module-name . provider), a provider a wasm-instance
or an alist (name . extern); the first entry wins. Resolves every import
(wasm-link-error), then calls ENGINE-INSTANTIATE. Telemetry span
wasm.instantiate, the span of the validation inside it."
  (when (typep module '(or string cons))
    (setf module (read-wat module)))
  (stack-telemetry:with-span ("wasm.instantiate"
                              :kind :internal
                              :attributes (list "wasm.imports" (length (module-imports module))))
    (when validate (validate-module module))
    (with-identity-caches
      (let* ((resolved (mapcar (lambda (import)
                                 (multiple-value-list (resolve-import imports import module)))
                               (module-imports module)))
             (instance (engine-instantiate engine module (mapcar #'first resolved))))
        (when (typep instance 'wasm-instance)
          (setf (%instance-export-contexts instance)
                (export-contexts module (mapcar #'second resolved))))
        instance))))

;;; Calls

(defun invocable (instance function)
  (typecase function
    (string
     (let ((extern (instance-export instance function)))
       (cond ((null extern) (access-error instance "unknown export ~S" function))
             ((typep extern 'function-extern) extern)
             (t (access-error instance "not a function: ~S" function)))))
    (integer
     (or (instance-extern instance :func function)
         (access-error instance "unknown function ~D" function)))
    (function-extern function)
    (t (access-error instance "not a function: ~S" function))))

(defun invocable-context (instance function)
  "The type context of FUNCTION's type when it names an export of INSTANCE (what
INSTANTIATE recorded, else the instance's module), else NIL."
  (when (stringp function)
    (let ((recorded (assoc function (%instance-export-contexts instance) :test #'string=)))
      (if recorded (cdr recorded) (instance-module instance)))))

(declaim (ftype function step-call))

(defun invoke (instance function args &key fuel max-depth step on-start)
  "Call FUNCTION (an export name, a function index or a function-extern) of
INSTANCE with ARGS, Lisp values converted against its params. FUEL and MAX-DEPTH
bound this call (NIL: the engine's). STEP true: the call runs under STEP-CALL
(capability :step), stopping before its first instruction. ON-START: a function
called with the wasm-call before its first instruction, so another thread can
interrupt exactly this call (see CALL-FUNCTION). Returns a list of values."
  (let ((f (invocable instance function))
        (engine (instance-engine instance)))
    (when step
      (require-capability engine :step 'invoke))
    (when fuel
      (require-capability engine :fuel 'invoke))
    (let ((converted (to-wasm-values args (mapcar #'cdr (func-type-params (extern-type f)))
                                     :context (invocable-context instance function)
                                     :noun "argument")))
      (funcall (if step #'step-call #'call-function)
               f converted :fuel fuel :max-depth max-depth :on-start on-start))))
