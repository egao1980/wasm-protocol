(in-package #:wasm-protocol)

;;; Every model class records the slots WASM-EQUAL compares, through an APPEND
;;; method combination, so no MOP is needed.

(defgeneric node-slots (object)
  (:method-combination append :most-specific-last)
  (:documentation "Slot names of OBJECT that take part in WASM-EQUAL."))

(defclass model-object () ()
  (:documentation "Base of every wasm-protocol model class."))

(defmethod node-slots append ((object model-object)) '())

(defmacro define-node (name supers slots &optional documentation)
  "Define model class NAME. Each slot spec is (SLOT READER &optional INITFORM);
the initarg is the keyword named like SLOT."
  `(progn
     (defclass ,name ,supers
       ,(loop for (slot reader initform) in slots
              collect `(,slot :initarg ,(intern (symbol-name slot) :keyword)
                              :reader ,reader :initform ,initform))
       ,@(when documentation `((:documentation ,documentation))))
     (defmethod node-slots append ((object ,name)) ',(mapcar #'first slots))
     ',name))

(defstruct (source-mark (:constructor make-source-mark (line column operands)) (:copier nil))
  "Where and how a node was written. OPERANDS: how many instructions the
parentheses of an instruction held before it, nested ones included; :PLAIN
without parentheses; NIL for a field."
  line column operands)

(defclass wasm-node (model-object)
  ((comments :initarg :comments :reader node-comments :initform nil)
   (trailing-comments :initarg :trailing-comments :reader node-trailing-comments :initform nil)
   (source :initform nil :accessor node-source))
  (:documentation "A field, an instruction or a module: carries leading and trailing comments."))

(defmethod node-slots append ((object wasm-node))
  ;; not SOURCE: where a node was written is no part of what it is
  '(comments trailing-comments))

(defun node-position (node)
  "Line and column (from 1) where the module, field or instruction NODE starts in
the WAT text it was read from, as two values; NIL and NIL for a node built from
forms, a binary or by hand. No part of WASM-EQUAL. A field that an abbreviation
expands to (an inline export) has the position of the field written."
  (check-type node wasm-node)
  (let ((mark (node-source node)))
    (if mark
        (values (source-mark-line mark) (source-mark-column mark))
        (values nil nil))))

(define-node comment (model-object)
  ((kind comment-kind :line)
   (text comment-text ""))
  "A source comment: KIND :line or :block, TEXT verbatim between the delimiters.")

(defun make-comment (kind text)
  "A comment of KIND (:line or :block) with TEXT."
  (check-type kind (member :line :block))
  (check-type text string)
  (make-instance 'comment :kind kind :text text))

(define-node idx (model-object)
  ((value idx-value)
   (name idx-name))
  "A reference: the resolved index and the name it was written with (or NIL).")

(defun make-idx (value &key name)
  "An index reference to VALUE, written as $NAME when NAME is given."
  (make-instance 'idx :value value :name name))

(define-node val-type (model-object) ()
  "Abstract value type.")

(define-node num-type (val-type)
  ((kind num-type-kind))
  "A number type: KIND is :i32, :i64, :f32, :f64 or :v128.")

(define-node ref-type (val-type)
  ((nullable ref-type-nullable t)
   (heap-type ref-type-heap-type))
  "A reference type: NULLABLE flag and HEAP-TYPE: one of the abstract heap types
:func :extern :exn :any :eq :i31 :struct :array :none :nofunc :noextern :noexn,
or an idx (a type index as written, name kept).")

(defun make-val-type (designator)
  "The value type named by DESIGNATOR: :i32 :i64 :f32 :f64 :v128 :funcref
:externref :exnref."
  (ecase designator
    ((:i32 :i64 :f32 :f64 :v128) (make-instance 'num-type :kind designator))
    (:funcref (make-instance 'ref-type :nullable t :heap-type :func))
    (:externref (make-instance 'ref-type :nullable t :heap-type :extern))
    (:exnref (make-instance 'ref-type :nullable t :heap-type :exn))))

(define-node limits (model-object)
  ((minimum limits-min 0)
   (maximum limits-max)
   (address-type limits-address-type :i32))
  "Table or memory limits.")

(define-node func-type (model-object)
  ((params func-type-params)
   (results func-type-results))
  "A function type: PARAMS a list of (name . val-type), RESULTS a list of val-types.")

(define-node type-use (model-object)
  ((index type-use-index)
   (params type-use-params)
   (results type-use-results))
  "A type use: an optional (type x) INDEX plus params and results.")

(define-node memarg (model-object)
  ((offset memarg-offset 0)
   (align memarg-align)
   (memory memarg-memory))
  "Memory immediate: OFFSET, ALIGN in bytes, MEMORY an idx.")

;;; Module and fields

(define-node wasm-module (wasm-node)
  ((name module-name)
   (fields module-fields))
  "A module: optional NAME and its FIELDS in source order.")

(defclass type-def (wasm-node)
  ((name :initarg :name :reader type-def-name :initform nil)
   (sig :initarg :sig :reader type-def-type :initform nil)
   (final :initarg :final :reader type-def-final :initform t)
   (supertypes :initarg :supertypes :reader type-def-supertypes :initform nil)
   ;; Not a node slot (no equality, no copy): the rec-group holding this type.
   (group :initform nil :accessor type-def-group))
  (:documentation "A type definition. TYPE (initarg :sig) is a func-type, struct-type or
array-type; FINAL is T for a plain (type ...) and (sub final ...), NIL for
(sub ...); SUPERTYPES a list of idx (at most one in a valid module)."))

(defmethod node-slots append ((object type-def)) '(name sig final supertypes))

(define-node field-type (model-object)
  ((name field-type-name)
   (storage field-type-storage)
   (mutable field-type-mutable))
  "A field of a struct or the element of an array: NAME a string or NIL,
STORAGE a val-type or :i8 / :i16 (packed), MUTABLE T or NIL.")

(define-node struct-type (model-object)
  ((fields struct-type-fields))
  "A struct composite type: FIELDS a list of field-type.")

(define-node array-type (model-object)
  ((field array-type-field))
  "An array composite type: FIELD one field-type.")

(define-node rec-group (wasm-node)
  ((types rec-group-types))
  "A written (rec ...): TYPES its type-def nodes, in index order.")

(defmethod initialize-instance :after ((group rec-group) &key)
  (dolist (def (rec-group-types group))
    (when (typep def 'type-def)
      (setf (type-def-group def) group))))

(define-node func (wasm-node)
  ((name func-name)
   (type-use func-type-use)
   (locals func-locals)
   (body func-body))
  "A function (or an imported function's description, with no body).")

(define-node table (wasm-node)
  ((name table-name)
   (limits table-limits)
   (ref-type table-ref-type)
   (init table-init))
  "A table. INIT is its init expression (a list of instructions), NIL for null.")

(define-node memory (wasm-node)
  ((name memory-name)
   (limits memory-limits))
  "A memory.")

(define-node global (wasm-node)
  ((name global-name)
   (val-type global-val-type)
   (mutable global-mutable)
   (init global-init))
  "A global; INIT is a list of instructions (NIL for an import).")

(define-node tag (wasm-node)
  ((name tag-name)
   (type-use tag-type-use))
  "A tag (or an imported tag's description): TYPE-USE, params only.")

(define-node wasm-import (wasm-node)
  ((module import-module)
   (name import-name)
   (desc import-desc)
   (kind import-kind))
  "An import of DESC (func, table, memory or global) named MODULE NAME.")

(define-node wasm-export (wasm-node)
  ((name export-name)
   (kind export-kind)
   (index export-index))
  "An export.")

(define-node start (wasm-node)
  ((func start-func))
  "The start function.")

(define-node element-segment (wasm-node)
  ((name elem-name)
   (mode elem-mode :passive)
   (table elem-table)
   (offset elem-offset)
   (ref-type elem-ref-type)
   (items elem-items))
  "An element segment; ITEMS is a list of instruction lists.")

(define-node data-segment (wasm-node)
  ((name data-name)
   (mode data-mode :passive)
   (memory data-memory)
   (offset data-offset)
   (bytes data-bytes))
  "A data segment; BYTES is an octet vector.")

(define-node custom-section (wasm-node)
  ((name custom-name)
   (bytes custom-bytes)
   (placement custom-placement))
  "A custom section from (@custom ...).")

(define-node instruction (wasm-node)
  ((op instruction-op)
   (args instruction-args)
   (label instruction-label)
   (block-type instruction-block-type)
   (body instruction-body)
   (else instruction-else)
   (else-trailing-comments instruction-else-trailing-comments))
  "An instruction. Block, loop and if carry LABEL, BLOCK-TYPE, BODY and ELSE.")

;;; .wast scripts

(define-node wast-command (model-object)
  ((kind wast-command-kind)
   (line wast-command-line)
   (module wast-command-module)
   (module-form wast-command-module-form)
   (module-source wast-command-module-source)
   (module-name wast-command-module-name)
   (name wast-command-name)
   (action wast-command-action)
   (expected wast-command-expected)
   (message wast-command-message))
  "One command of a .wast script.")

(define-node wast-action (model-object)
  ((kind wast-action-kind)
   (module wast-action-module)
   (name wast-action-name)
   (args wast-action-args))
  "An invoke or get action of a .wast script.")

;;; Filtered module readers, in field order

(defun fields-of-type (module type)
  (remove-if-not (lambda (field) (typep field type)) (module-fields module)))

(defun type-defs-of (fields)
  "Every type-def of FIELDS in index order, rec groups flattened."
  (loop for f in fields
        if (typep f 'type-def) collect f
        else if (typep f 'rec-group) append (rec-group-types f)))

(defun module-types (module)
  "Every type-def of MODULE in index order, rec groups flattened."
  (type-defs-of (module-fields module)))
(defun module-imports (module) (fields-of-type module 'wasm-import))
(defun module-funcs (module) (fields-of-type module 'func))
(defun module-tables (module) (fields-of-type module 'table))
(defun module-memories (module) (fields-of-type module 'memory))
(defun module-globals (module) (fields-of-type module 'global))

(defun module-tags (module) (fields-of-type module 'tag))
(defun module-exports (module) (fields-of-type module 'wasm-export))
(defun module-elems (module) (fields-of-type module 'element-segment))
(defun module-datas (module) (fields-of-type module 'data-segment))
(defun module-customs (module) (fields-of-type module 'custom-section))

(defun module-start (module)
  "The module's first START field, or NIL."
  (find-if (lambda (field) (typep field 'start)) (module-fields module)))

(defparameter *space-classes*
  '((:type . type-def) (:func . func) (:table . table) (:memory . memory)
    (:global . global) (:tag . tag) (:elem . element-segment) (:data . data-segment))
  "Index space keyword -> the class of its defining fields.")

(defun index-space (fields kind)
  "Values: a fresh simple-vector of the declarations of KIND (a key of
*SPACE-CLASSES*) in FIELDS in index order, imports' descriptions before defined
fields, and the number of imports. The one definition of that order (#73)."
  (let* ((class (or (cdr (assoc kind *space-classes*))
                    (error 'type-error :datum kind
                                       :expected-type `(member ,@(mapcar #'car *space-classes*)))))
         (imports (loop for f in fields
                        when (and (typep f 'wasm-import) (eq (import-kind f) kind))
                          collect (import-desc f)))
         (defined (if (eq kind :type)
                      (type-defs-of fields)
                      (remove-if-not (lambda (f) (typep f class)) fields))))
    (values (coerce (append imports defined) 'simple-vector)
            (length imports))))

(defun module-index-space (module kind)
  "A fresh simple-vector of the declarations of KIND in MODULE in index order: the
descriptions of imports first, then the defined fields. KIND: :func, :table,
:memory, :global, :tag, :elem, :data or :type (the type definitions, rec groups
flattened; MODULE-TYPE-SPACE adds the implicit types). So (position node
(module-index-space module kind)) is the index of NODE. Second value: the number
of imports."
  (index-space (module-fields module) kind))

(defun merge-fields (old-fields fields replaces)
  "A fresh list: OLD-FIELDS with each OLD of REPLACES ((NEW . OLD) ...) replaced
by its NEW, then the other FIELDS appended."
  (append (mapcar (lambda (old)
                    (let ((entry (rassoc old replaces :test #'eq)))
                      (if entry (car entry) old)))
                  old-fields)
          (remove-if (lambda (new) (assoc new replaces :test #'eq)) fields)))

;;; Equality

(defgeneric wasm-equal (a b)
  (:documentation "True when A and B are the same model: classes and all slots,
recursively, names and comments included."))

(defmethod wasm-equal (a b)
  (model-equal a b))

(defun model-equal (a b)
  (cond ((eq a b) t)
        ((typep a 'model-object)
         (and (typep b 'model-object)
              (eq (class-of a) (class-of b))
              (every (lambda (slot)
                       (if (and (eq slot 'body) (typep a 'func))
                           (model-equal (func-body a) (func-body b))
                           (model-equal (slot-value a slot) (slot-value b slot))))
                     (node-slots a))))
        ((consp a)
         (and (consp b)
              (loop
                (unless (model-equal (car a) (car b)) (return nil))
                (setf a (cdr a) b (cdr b))
                (unless (and (consp a) (consp b))
                  (return (model-equal a b))))))
        ((stringp a) (and (stringp b) (string= a b)))
        ((vectorp a) (and (vectorp b) (equalp a b)))
        (t (eql a b))))

(defmethod print-object ((object model-object) stream)
  (print-unreadable-object (object stream :type t :identity t)))

(defmethod print-object ((object idx) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~A~@[ $~A~]" (idx-value object) (idx-name object))))

(defmethod print-object ((object comment) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~S ~S" (comment-kind object) (comment-text object))))

(defmethod print-object ((object func) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~:[~;$~:*~A~]" (func-name object))))

(defmethod print-object ((object instruction) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~(~A~)" (instruction-op object))))
