(in-package #:wasm-protocol)

;;; Validation, part 2: field checks in the reference interpreter's order, and
;;; the entry points validate-module, validate-fields and type-instructions.

;;; Report

(defun types-text (types)
  (format nil "[~{~A~^ ~}]"
          (mapcar (lambda (type)
                    (if (keywordp type) (string-downcase (symbol-name type)) (vt-text type)))
                  types)))

(defun field-word (field)
  (typecase field
    (type-def "type") (func "func") (table "table") (memory "memory") (global "global")
    (tag "tag")
    (element-segment "elem") (data-segment "data")
    (t (string-downcase (symbol-name (type-of field))))))

(defun validation-where (field index path)
  (typecase field
    (null (if (eq (first path) :instructions) "instructions" "module"))
    (wasm-export (format nil "export ~S" (export-name field)))
    (start "start")
    (wasm-import (format nil "import ~S ~S" (import-module field) (import-name field)))
    (t (format nil "~A~@[ ~D~]~@[ $~A~]" (field-word field)
               (and index (idx-value index)) (and index (idx-name index))))))

(defun report-validation-error (condition stream)
  (let ((insn (wasm-validation-error-instruction condition))
        (path (wasm-validation-error-path condition))
        (expected (wasm-validation-error-expected condition))
        (actual (wasm-validation-error-actual condition)))
    (write-string (validation-where (wasm-validation-error-field condition)
                                    (wasm-validation-error-index condition) path)
                  stream)
    (when insn (format stream ": ~A" (op-name (instruction-op insn))))
    (when path (format stream " (~{~(~A~)~^ ~})" path))
    (format stream ": ~A" (wasm-validation-error-message condition))
    (when (or expected actual)
      (format stream ": expected ~A, got ~A" (types-text expected) (types-text actual)))))

;;; Field checks. Each takes the context, the field and the mode (:module or
;;; :fields); the field-set rules differ by mode.

(defun check-limits (ctx limits range message)
  (let ((min (limits-min limits))
        (max (limits-max limits)))
    (unless (<= min range) (invalid ctx message nil))
    (when max
      (unless (<= max range) (invalid ctx message nil))
      (unless (<= min max)
        (invalid ctx "size minimum must not be greater than maximum" nil)))))

(defun check-table-type (ctx table)
  (let ((limits (table-limits table)))
    (if (eq (limits-address-type limits) :i64)
        (check-limits ctx limits #xFFFFFFFFFFFFFFFF "table size must be at most 2^64-1")
        (check-limits ctx limits #xFFFFFFFF "table size must be at most 2^32-1"))))

(defun check-memory-type (ctx memory)
  (let ((limits (memory-limits memory)))
    (if (eq (limits-address-type limits) :i64)
        (check-limits ctx limits (expt 2 48)
                      "memory size must be at most 2^48 pages (256TiB)")
        (check-limits ctx limits 65536
                      "memory size must be at most 65536 pages (4GiB)"))))

(defparameter *import-kind-classes*
  '((:func . func) (:table . table) (:memory . memory) (:global . global) (:tag . tag)))

(defun check-tag-type (ctx tag)
  "A tag type: a function type with no results."
  (when (cdr (type-use-sig ctx (tag-type-use tag) nil))
    (invalid ctx "non-empty tag result type" nil)))

(defun check-import (ctx import mode)
  (let ((kind (import-kind import))
        (desc (import-desc import)))
    (when (eq mode :fields)
      ;; An import after a definition of its kind would renumber that definition.
      (let ((class (cdr (assoc kind *import-kind-classes*))))
        (when (loop for f in (vctx-fields ctx)
                    until (eq f import)
                    thereis (typep f class))
          (invalid ctx (format nil "import after ~(~A~)" (if (eq kind :func) "function" kind))
                   nil))))
    (ecase kind
      (:func (func-sig ctx desc nil))
      (:table (check-table-type ctx desc))
      (:memory (check-memory-type ctx desc))
      (:global nil)
      (:tag (check-tag-type ctx desc)))))

(defun check-func-type (ctx func mode)
  (declare (ignore mode))
  (func-sig ctx func nil))

(defun check-global (ctx global mode)
  (declare (ignore mode))
  ;; 3.0: the init sees the imported globals and the globals defined before it
  (check-const-expression ctx (global-init global) '(:init) (global-val-type global)
                          (or (position global (ctx-space ctx :global))
                              (gethash :global (vctx-imported ctx) 0))))

(defun check-table (ctx table mode)
  (declare (ignore mode))
  (check-table-type ctx table)
  (let ((type (table-ref-type table))
        (init (table-init table)))
    (cond (init (check-const-expression ctx init '(:init) type))
          ((not (ref-type-nullable type))
           ;; No init expression is ref.null of the heap type: not a value of a
           ;; non-null type.
           (invalid ctx "type mismatch" nil :expected (list type)
                                            :actual (list (heap-ref-type (ref-type-heap-type type))))))))

(defun check-memory (ctx memory mode)
  (declare (ignore mode))
  (check-memory-type ctx memory))

(defun check-tag (ctx tag mode)
  (declare (ignore mode))
  (check-tag-type ctx tag))

(defun check-elem (ctx elem mode)
  (declare (ignore mode))
  (let ((ref (elem-ref-type elem)))
    (loop for item in (elem-items elem)
          for k from 0
          do (check-const-expression ctx item (list :item k) ref nil))
    (when (eq (elem-mode elem) :active)
      (let ((table (ctx-ref ctx :table (elem-table elem) nil)))
        (unless (val-type-matches-p ref (table-ref-type table) (ctx-types ctx))
          (invalid ctx "type mismatch" nil :expected (list (table-ref-type table))
                                           :actual (list ref)))
        (check-const-expression ctx (elem-offset elem) '(:offset)
                                (address-type (table-limits table)) nil)))))

(defun check-data (ctx data mode)
  (declare (ignore mode))
  (when (eq (data-mode data) :active)
    (let ((memory (ctx-ref ctx :memory (data-memory data) nil)))
      (check-const-expression ctx (data-offset data) '(:offset)
                              (address-type (memory-limits memory)) nil))))

(defun check-func-body (ctx func mode)
  (declare (ignore mode))
  (let ((sig (func-sig ctx func nil)))
    (check-expression ctx (func-body func) '(:body) (cdr sig)
                      :locals (coerce (append (car sig) (mapcar #'cdr (func-locals func)))
                                      'simple-vector)
                      :param-count (length (car sig)))))

(defun check-start (ctx start mode)
  (let ((sig (func-sig ctx (ctx-ref ctx :func (start-func start) nil) nil)))
    (unless (and (null (car sig)) (null (cdr sig)))
      (invalid ctx "start function must not have parameters or results" nil)))
  (let ((starts (remove-if-not (lambda (f) (typep f 'start)) (vctx-fields ctx))))
    (when (and (rest starts) (or (eq mode :fields) (not (eq start (first starts)))))
      (invalid ctx "multiple start sections" nil))))

(defun check-export (ctx export mode)
  (ctx-ref ctx (export-kind export) (export-index export) nil)
  (let ((name (export-name export)))
    (when (if (eq mode :module)
              (loop for other across (vctx-exports ctx)
                    until (eq other export)
                    thereis (string= name (export-name other)))
              (loop for other across (vctx-exports ctx)
                    thereis (and (not (eq other export)) (string= name (export-name other)))))
      (invalid ctx "duplicate export name" nil))))

(defun check-heap-type (ctx type insn &optional (bound (length (ctx-types ctx))))
  "A type index in value TYPE (or a bare heap type) below BOUND, else \"unknown
type\"."
  (let ((heap (if (typep type 'ref-type) (ref-type-heap-type type) type)))
    (when (typep heap 'idx)
      (let ((n (idx-value heap)))
        (unless (and (integerp n) (< -1 n bound))
          (invalid ctx "unknown type" insn))))))

(defun comp-matches-p (sub super types)
  "Composite type SUB is below SUPER (both in TYPES): the same kind; functions
contravariant in params and covariant in results; structs by width and depth;
arrays by their element."
  (typecase sub
    (func-type
     (and (typep super 'func-type)
          (val-types-match-p (mapcar #'cdr (func-type-params super))
                             (mapcar #'cdr (func-type-params sub)) types)
          (val-types-match-p (func-type-results sub) (func-type-results super) types)))
    (struct-type
     (and (typep super 'struct-type)
          (<= (length (struct-type-fields super)) (length (struct-type-fields sub)))
          (every (lambda (a b) (field-matches-p a b types))
                 (struct-type-fields sub) (struct-type-fields super))))
    (array-type
     (and (typep super 'array-type)
          (field-matches-p (array-type-field sub) (array-type-field super) types)))))

(defun check-type-def (ctx def)
  "Type definition DEF: its type indices below the end of its rec group, at
most one supertype, defined before it, not final, and matched by DEF."
  (let* ((types (ctx-types ctx))
         (n (position def types)))
    (multiple-value-bind (start size) (if n (type-group-bounds types n) (values 0 (length types)))
      (let ((bound (+ start size))
            (comp (type-def-type def)))
        (flet ((vt (type) (check-heap-type ctx type nil bound))
               (field (f)
                 (let ((storage (field-type-storage f)))
                   (unless (keywordp storage) (check-heap-type ctx storage nil bound)))))
          (typecase comp
            (func-type (dolist (p (func-type-params comp)) (vt (cdr p)))
                       (dolist (r (func-type-results comp)) (vt r)))
            (struct-type (mapc #'field (struct-type-fields comp)))
            (array-type (field (array-type-field comp)))))
        (let ((supers (type-def-supertypes def)))
          (when (rest supers)
            (invalid ctx "multiple supertypes" nil))
          (when (and n supers)
            (let ((m (idx-value (first supers))))
              (unless (and (integerp m) (< -1 m n))
                (invalid ctx "unknown type" nil))
              (let ((super (aref types m)))
                (when (type-def-final super)
                  (invalid ctx (format nil "sub type ~D has final super type ~D" n m) nil))
                (unless (comp-matches-p comp (type-def-type super) types)
                  (invalid ctx (format nil "sub type ~D does not match super type ~D" n m)
                           nil))))))))))

(defun check-field-types (ctx field mode)
  "Every value type FIELD writes names a known type (3.0: type indices in heap
types). Checked before anything else, as the reference interpreter checks types
when it reads them. A type definition sees the types before it and itself."
  (declare (ignore mode))
  (labels ((vt (type &optional insn) (check-heap-type ctx type insn))
           (use (use &optional insn)
             (when use
               (dolist (p (type-use-params use)) (vt (cdr p) insn))
               (dolist (r (type-use-results use)) (vt r insn))))
           (walk (instrs)
             (dolist (insn instrs)
               (let ((args (instruction-args insn)))
                 (case (instruction-op insn)
                   ((:block :loop :if :try_table) (use (instruction-block-type insn) insn))
                   (:select (dolist (type (first args)) (vt type insn)))
                   (:ref.null (when args (vt (first args) insn)))
                   ((:call_ref :return_call_ref) (vt (make-instance 'ref-type :heap-type (first args)) insn))
                   ((:ref.test :ref.cast) (vt (first args) insn))
                   ((:br_on_cast :br_on_cast_fail) (vt (second args) insn) (vt (third args) insn))
                   ((:struct.new :struct.new_default :struct.get :struct.get_s :struct.get_u :struct.set
                     :array.new :array.new_default :array.new_fixed :array.new_data :array.new_elem
                     :array.get :array.get_s :array.get_u :array.set :array.fill :array.init_data
                     :array.init_elem)
                    (vt (first args) insn))
                   (:array.copy (vt (first args) insn) (vt (second args) insn))
                   ((:call_indirect :return_call_indirect) (use (second args) insn))))
               (walk (instruction-body insn))
               (walk (instruction-else insn)))))
    (typecase field
      (type-def (check-type-def ctx field))
      (rec-group (dolist (def (rec-group-types field)) (check-type-def ctx def)))
      (wasm-import
       (let ((desc (import-desc field)))
         (etypecase desc
           (func (use (func-type-use desc)))
           (table (vt (table-ref-type desc)))
           (memory nil)
           (global (vt (global-val-type desc)))
           (tag (use (tag-type-use desc))))))
      (func (use (func-type-use field))
            (dolist (l (func-locals field)) (vt (cdr l)))
            (walk (func-body field)))
      (global (vt (global-val-type field)) (walk (global-init field)))
      (tag (use (tag-type-use field)))
      (table (vt (table-ref-type field)) (walk (table-init field)))
      (element-segment (vt (elem-ref-type field))
                       (walk (elem-offset field))
                       (dolist (item (elem-items field)) (walk item)))
      (data-segment (walk (data-offset field))))))

(defparameter *phases*
  '((t . check-field-types)
    (wasm-import . check-import)
    (func . check-func-type)
    (global . check-global)
    (table . check-table)
    (memory . check-memory)
    (tag . check-tag)
    (element-segment . check-elem)
    (data-segment . check-data)
    (func . check-func-body)
    (start . check-start)
    (wasm-export . check-export))
  "Field class -> check, in the order of the reference interpreter (valid.ml).")

(defun call-guarded (ctx field skipped function)
  "Call FUNCTION on CTX, FIELD and the mode under the SKIP-FIELD restart."
  (setf (vctx-field ctx) field
        (vctx-frames ctx) '())
  (restart-case (funcall function)
    (skip-field ()
      :report "Stop checking this field and go on with the next one."
      (setf (gethash field skipped) t)))
  (setf (vctx-field ctx) nil
        (vctx-frames ctx) '()))

(defun check-fields (ctx fields mode)
  (let ((skipped (make-hash-table :test 'eq)))
    (loop for (class . check) in *phases*
          do (dolist (field fields)
               (when (and (typep field class) (not (gethash field skipped)))
                 (call-guarded ctx field skipped
                               (lambda () (funcall check ctx field mode))))))))

;;; Entry points

(defun validate-module (module)
  "Validate MODULE (WebAssembly 3.0). Returns MODULE, or signals
WASM-VALIDATION-ERROR for the first error, in the reference interpreter's order.
A handler that invokes SKIP-FIELD goes on with the next field."
  (check-type module wasm-module)
  (let ((fields (module-fields module))
        (*identity-cache* (make-hash-table :test 'eq)))
    (check-fields (make-context fields module) fields :module)
    module))

(defun type-instructions (instructions &key module (results nil results-p) locals)
  "Type the instruction list INSTRUCTIONS as the body of a function with no
params and the locals LOCALS (a list of val-types, index order; default none),
against MODULE (NIL: an empty module).
Values: the results (RESULTS when given), the params the sequence takes from an
empty stack (deepest first), and whether its end is unreachable. Without
RESULTS, a branch to the outermost label or a return is an error."
  (declare (type list locals))
  (let ((ctx (make-context (and module (module-fields module)) module))
        (end (if results-p results :unknown))
        (*identity-cache* (make-hash-table :test 'eq)))
    (setf (vctx-inferring ctx) t
          (vctx-locals ctx) (coerce locals 'simple-vector)
          (vctx-param-count ctx) (length locals)
          (vctx-return ctx) end)
    (push-frame ctx :func '() end '(:instructions))
    (check-sequence ctx instructions)
    (let ((outer (top-frame ctx)))
      (when results-p (check-frame-end ctx))
      (values (if results-p
                  results
                  (let ((values (frame-values ctx outer)))
                    (subseq values (1+ (or (position '%bottom values :from-end t) -1)))))
              (vctx-params ctx)
              (frame-unreachable outer)))))

;;; validate-fields

(defun field-kind-and-node (field)
  (if (typep field 'wasm-import)
      (values (import-kind field) (import-desc field))
      (values (field-space field) field)))

(defun field-target (ctx field)
  "(space . index) of FIELD in CTX, or NIL."
  (multiple-value-bind (kind node) (field-kind-and-node field)
    (let ((n (and kind (position node (ctx-space ctx kind)))))
      (and n (cons kind n)))))

(defun func-sig-or-nil (ctx func)
  "FUNC's function type, or NIL when its type index names nothing."
  (let* ((use (func-type-use func))
         (index (and use (type-use-index use))))
    (if index
        (let ((types (ctx-space ctx :type))
              (n (idx-value index)))
          (and (< -1 n (length types))
               (typep (type-def-type (svref types n)) 'func-type)
               (def-sig (type-def-type (svref types n)))))
        (type-use-sig ctx use nil))))

(defun limits-equal-p (a b)
  (and (eql (limits-min a) (limits-min b))
       (eql (limits-max a) (limits-max b))
       (eq (limits-address-type a) (limits-address-type b))))

(defun type-changed-p (new old new-ctx old-ctx)
  "True when redefinition NEW of OLD changes what OLD's users rely on. Each side's
types are read in its own context."
  (let ((mine (ctx-types new-ctx))
        (theirs (and old-ctx (ctx-types old-ctx))))
    (flet ((same (a b) (same-types-across-p (list a) mine (list b) theirs)))
      (typecase new
        (wasm-import (or (not (eq (import-kind new) (import-kind old)))
                         (type-changed-p (import-desc new) (import-desc old) new-ctx old-ctx)))
        (func (let ((a (func-sig-or-nil new-ctx new))
                    (b (func-sig-or-nil old-ctx old)))
                (not (and a b (func-types-equivalent-across-p a mine b theirs)))))
        (global (not (and (eq (and (global-mutable new) t) (and (global-mutable old) t))
                          (same (global-val-type new) (global-val-type old)))))
        (table (not (and (same (table-ref-type new) (table-ref-type old))
                         (limits-equal-p (table-limits new) (table-limits old)))))
        (memory (not (limits-equal-p (memory-limits new) (memory-limits old))))
        (tag (let ((a (type-use-sig new-ctx (tag-type-use new) nil))
                   (b (type-use-sig old-ctx (tag-type-use old) nil)))
               (not (func-types-equivalent-across-p a mine b theirs))))
        (type-def (let ((n (position new mine))
                        (m (and theirs (position old theirs))))
                    (not (and n m
                              (let ((a (svref (context-identities mine) n)))
                                (and a (eq a (svref (context-identities theirs) m))))))))
        (t nil)))))

(defun field-references (field)
  "The (space . index) pairs FIELD refers to, read off the immediate kinds of
its instructions, its type uses and its own references."
  (let ((refs '()))
    (labels ((add (kind idx)
               (when idx (push (cons kind (idx-number idx)) refs)))
             (use (use)
               (when (and use (type-use-index use)) (add :type (type-use-index use))))
             (walk (instrs)
               (dolist (insn instrs)
                 (let* ((args (instruction-args insn))
                        (info (op-info-of (instruction-op insn))))
                   (case (and info (op-info-imm info))
                     ((:block :loop :if :try-table)
                      (use (instruction-block-type insn))
                      (when (eq (op-info-imm info) :try-table)
                        (dolist (clause (first args))
                          (when (member (first clause) '(:catch :catch_ref))
                            (add :tag (second clause)))))
                      (walk (instruction-body insn))
                      (walk (instruction-else insn)))
                     (:func (add :func (first args)))
                     (:type (add :type (first args)))
                     (:tag (add :tag (first args)))
                     (:global (add :global (first args)))
                     (:table (add :table (first args)))
                     (:elem (add :elem (first args)))
                     (:data (add :data (first args)))
                     ((:memarg :memarg-lane) (add :memory (memarg-memory (first args))))
                     (:memory (add :memory (first args)))
                     (:memory-copy (add :memory (first args)) (add :memory (second args)))
                     (:memory-init (add :memory (first args)) (add :data (second args)))
                     (:call-indirect (add :table (first args)) (use (second args)))
                     (:table-copy (add :table (first args)) (add :table (second args)))
                     (:table-init (add :table (first args)) (add :elem (second args)))
                     ((:type-field :type-n) (add :type (first args)))
                     (:type-data (add :type (first args)) (add :data (second args)))
                     (:type-elem (add :type (first args)) (add :elem (second args)))
                     (:type-type (add :type (first args)) (add :type (second args))))))))
      (typecase field
        (func (use (func-type-use field)) (walk (func-body field)))
        (wasm-import (case (import-kind field)
                       (:func (use (func-type-use (import-desc field))))
                       (:tag (use (tag-type-use (import-desc field))))))
        (global (walk (global-init field)))
        (tag (use (tag-type-use field)))
        (table (walk (table-init field)))
        (element-segment (add :table (elem-table field))
                         (walk (elem-offset field))
                         (dolist (item (elem-items field)) (walk item)))
        (data-segment (add :memory (data-memory field)) (walk (data-offset field)))
        (wasm-export (add (export-kind field) (export-index field)))
        (start (add :func (start-func field)))))
    refs))

(defun changed-dependents (replaces module ctx fields)
  "MODULE's fields, other than FIELDS and the replaced ones, that refer to a
replaced field whose type changed."
  (let* ((old-ctx (and replaces (make-context (module-fields module) module)))
         (targets (loop for (new . old) in replaces
                        when (type-changed-p new old ctx old-ctx)
                          collect (field-target ctx new))))
    (when (setf targets (remove nil targets))
      (loop for field in (module-fields module)
            when (and (not (rassoc field replaces :test #'eq))
                      (not (member field fields :test #'eq))
                      (intersection targets (field-references field) :test #'equal))
              collect field))))

(defun validate-fields (fields module &key replaces)
  "Validate FIELDS (one field or a list) against MODULE without checking the rest
of MODULE again. REPLACES is an alist ((NEW . OLD) ...): NEW, a member of FIELDS,
redefines OLD, a field of MODULE of the same class, and takes its place and
index; the other fields are appended. When a redefinition changes OLD's type,
MODULE's fields that refer to OLD are checked again. Returns FIELDS, or signals
WASM-VALIDATION-ERROR; SKIP-FIELD goes on with the next field."
  (check-type module wasm-module)
  (let ((list (if (listp fields) fields (list fields)))
        (old-fields (module-fields module)))
    (loop for (new . old) in replaces
          do (unless (member new list :test #'eq)
               (error "Replacement ~A is not one of the fields validated." new))
             (unless (member old old-fields :test #'eq)
               (error "Replaced field ~A is not a field of the module." old))
             (unless (eq (class-of new) (class-of old))
               (error "Cannot redefine ~A as ~A: different classes." old new)))
    (let* ((merged (merge-fields old-fields list replaces))
           (*identity-cache* (make-hash-table :test 'eq))
           (ctx (make-context merged module)))
      (check-fields ctx (append list (changed-dependents replaces module ctx list)) :fields)
      fields)))
