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
  (check-limits ctx (table-limits table) #xFFFFFFFF "table size must be at most 2^32-1"))

(defun check-memory-type (ctx memory)
  (check-limits ctx (memory-limits memory) 65536
                "memory size must be at most 65536 pages (4GiB)"))

(defparameter *import-kind-classes*
  '((:func . func) (:table . table) (:memory . memory) (:global . global)))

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
      (:global nil))))

(defun check-func-type (ctx func mode)
  (declare (ignore mode))
  (func-sig ctx func nil))

(defun check-global (ctx global mode)
  (declare (ignore mode))
  (check-const-expression ctx (global-init global) '(:init) (global-val-type global)))

(defun check-table (ctx table mode)
  (declare (ignore mode))
  (check-table-type ctx table))

(defun check-memory (ctx memory mode)
  (declare (ignore mode))
  (check-memory-type ctx memory))

(defun check-elem (ctx elem mode)
  (declare (ignore mode))
  (let ((ref (elem-ref-type elem)))
    (loop for item in (elem-items elem)
          for k from 0
          do (check-const-expression ctx item (list :item k) ref))
    (when (eq (elem-mode elem) :active)
      (let ((table (ctx-ref ctx :table (elem-table elem) nil)))
        (unless (val-type-matches-p ref (table-ref-type table) (vctx-module ctx))
          (invalid ctx "type mismatch" nil :expected (list (table-ref-type table))
                                           :actual (list ref)))
        (check-const-expression ctx (elem-offset elem) '(:offset)
                                (address-type (table-limits table)))))))

(defun check-data (ctx data mode)
  (declare (ignore mode))
  (when (eq (data-mode data) :active)
    (let ((memory (ctx-ref ctx :memory (data-memory data) nil)))
      (check-const-expression ctx (data-offset data) '(:offset)
                              (address-type (memory-limits memory))))))

(defun check-func-body (ctx func mode)
  (declare (ignore mode))
  (let ((sig (func-sig ctx func nil)))
    (check-expression ctx (func-body func) '(:body) (cdr sig)
                      :locals (coerce (append (car sig) (mapcar #'cdr (func-locals func)))
                                      'simple-vector))))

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

(defparameter *phases*
  '((wasm-import . check-import)
    (func . check-func-type)
    (global . check-global)
    (table . check-table)
    (memory . check-memory)
    (element-segment . check-elem)
    (data-segment . check-data)
    (func . check-func-body)
    (start . check-start)
    (wasm-export . check-export))
  "Field class -> check, in the order of the reference interpreter (valid.ml).")

(defun memory-holder-p (field)
  (or (typep field 'memory)
      (and (typep field 'wasm-import) (eq (import-kind field) :memory))))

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

(defun check-memory-count (ctx fields mode skipped)
  "2.0: at most one memory. The error names the second memory (module) or the
new memory (fields)."
  (let ((holders (remove-if-not #'memory-holder-p (vctx-fields ctx))))
    (when (rest holders)
      (dolist (field (if (eq mode :module)
                         (list (second holders))
                         (remove-if-not #'memory-holder-p fields)))
        (when (member field fields :test #'eq)
          (call-guarded ctx field skipped
                        (lambda () (invalid ctx "multiple memories" nil))))))))

(defun check-fields (ctx fields mode)
  (let ((skipped (make-hash-table :test 'eq)))
    (loop for (class . check) in *phases*
          do (dolist (field fields)
               (when (and (typep field class) (not (gethash field skipped)))
                 (call-guarded ctx field skipped
                               (lambda () (funcall check ctx field mode))))))
    (check-memory-count ctx fields mode skipped)))

;;; Entry points

(defun validate-module (module)
  "Validate MODULE (WebAssembly 2.0 without SIMD). Returns MODULE, or signals
WASM-VALIDATION-ERROR for the first error, in the reference interpreter's order.
A handler that invokes SKIP-FIELD goes on with the next field."
  (check-type module wasm-module)
  (let ((fields (module-fields module)))
    (check-fields (make-context fields module) fields :module)
    module))

(defun type-instructions (instructions &key module (results nil results-p) locals)
  "Type the instruction list INSTRUCTIONS as the body of a function with no
params and no locals, against MODULE (NIL: an empty module).
Values: the results (RESULTS when given), the params the sequence takes from an
empty stack (deepest first), and whether its end is unreachable. Without
RESULTS, a branch to the outermost label or a return is an error."
  (declare (ignore locals))               ; Contract stub: to implement (#19).
  (let ((ctx (make-context (and module (module-fields module)) module))
        (end (if results-p results :unknown)))
    (setf (vctx-inferring ctx) t
          (vctx-locals ctx) #()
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
          (and (< -1 n (length types)) (def-sig (type-def-type (svref types n)))))
        (type-use-sig ctx use nil))))

(defun limits-equal-p (a b)
  (and (eql (limits-min a) (limits-min b))
       (eql (limits-max a) (limits-max b))
       (eq (limits-address-type a) (limits-address-type b))))

(defun type-changed-p (new old new-ctx old-ctx)
  "True when redefinition NEW of OLD changes what OLD's users rely on."
  (let ((module (vctx-module new-ctx)))
    (typecase new
      (wasm-import (or (not (eq (import-kind new) (import-kind old)))
                       (type-changed-p (import-desc new) (import-desc old) new-ctx old-ctx)))
      (func (let ((a (func-sig-or-nil new-ctx new))
                  (b (func-sig-or-nil old-ctx old)))
              (not (and a b (func-types-equivalent-p a b module)))))
      (global (not (and (eq (and (global-mutable new) t) (and (global-mutable old) t))
                        (same-types-p (list (global-val-type new)) (list (global-val-type old))
                                      module))))
      (table (not (and (same-types-p (list (table-ref-type new)) (list (table-ref-type old))
                                     module)
                       (limits-equal-p (table-limits new) (table-limits old)))))
      (memory (not (limits-equal-p (memory-limits new) (memory-limits old))))
      (type-def (not (func-types-equivalent-p (def-sig (type-def-type new))
                                              (def-sig (type-def-type old)) module)))
      (t nil))))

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
                     ((:block :loop :if)
                      (use (instruction-block-type insn))
                      (walk (instruction-body insn))
                      (walk (instruction-else insn)))
                     (:func (add :func (first args)))
                     (:global (add :global (first args)))
                     (:table (add :table (first args)))
                     (:elem (add :elem (first args)))
                     (:data (add :data (first args)))
                     (:memarg (add :memory (memarg-memory (first args))))
                     (:memory (add :memory (first args)))
                     (:memory-copy (add :memory (first args)) (add :memory (second args)))
                     (:memory-init (add :memory (first args)) (add :data (second args)))
                     (:call-indirect (add :table (first args)) (use (second args)))
                     (:table-copy (add :table (first args)) (add :table (second args)))
                     (:table-init (add :table (first args)) (add :elem (second args))))))))
      (typecase field
        (func (use (func-type-use field)) (walk (func-body field)))
        (wasm-import (when (eq (import-kind field) :func)
                       (use (func-type-use (import-desc field)))))
        (global (walk (global-init field)))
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
    (let* ((merged (append (mapcar (lambda (field)
                                     (let ((entry (rassoc field replaces :test #'eq)))
                                       (if entry (car entry) field)))
                                   old-fields)
                           (remove-if (lambda (field) (assoc field replaces :test #'eq)) list)))
           (ctx (make-context merged module)))
      (check-fields ctx (append list (changed-dependents replaces module ctx list)) :fields)
      fields)))
