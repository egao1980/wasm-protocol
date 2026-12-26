(in-package #:wasm-protocol)

;;; Printer. Every node starts on its own line; leading comments go on the
;;; lines before it, trailing comments before its ) or end / else.

(defvar *out* *standard-output*)
(defvar *indent* 0)
(defvar *style* :folded)
(defvar *funcs* nil "Function index space of the module being printed, or NIL.")

(defvar *types* nil "Type definitions of the module being printed (index order), or NIL.")

(defun emit-line (control &rest args)
  (loop repeat *indent* do (write-string "  " *out*))
  (apply #'format *out* control args)
  (terpri *out*))

(defmacro indented (&body body)
  `(let ((*indent* (1+ *indent*))) ,@body))

(defun emit-comments (comments)
  (dolist (comment comments)
    (if (eq (comment-kind comment) :line)
        (emit-line ";;~A" (comment-text comment))
        (emit-line "(;~A;)" (comment-text comment)))))

(defun emit-node (node header &optional body)
  "Print NODE as (HEADER ...): BODY, a function, prints its inner lines."
  (emit-comments (node-comments node))
  (if (and (null body) (null (node-trailing-comments node)))
      (emit-line "(~A)" header)
      (progn
        (emit-line "(~A" header)
        (indented
          (when body (funcall body))
          (emit-comments (node-trailing-comments node)))
        (emit-line ")"))))

;;; Text of small parts

(defun id-text (name)
  "The identifier for NAME: $name when every character is an idchar, else the
quoted form $\"...\" (WebAssembly 3.0 text)."
  (if (and (plusp (length name)) (every #'idchar-p name))
      (format nil "$~A" name)
      (format nil "$~A" (name-text name))))

(defun idx-text (idx)
  (if (idx-name idx)
      (id-text (idx-name idx))
      (format nil "~D" (idx-value idx))))

(defun bytes-text (octets)
  (with-output-to-string (s)
    (write-char #\" s)
    (loop for b across octets
          do (if (and (<= #x20 b #x7E) (/= b 34) (/= b 92))
                 (write-char (code-char b) s)
                 (format s "\\~(~2,'0X~)" b)))
    (write-char #\" s)))

(defun name-text (string)
  (bytes-text (utf-8-octets string)))

(defun heap-type-text (heap)
  "Text of heap type HEAP: func, extern, a type index as written, bot for the
validator's bottom."
  (if (typep heap 'idx)
      (idx-text heap)
      (string-downcase (symbol-name heap))))

(defun vt-text (type)
  (etypecase type
    (num-type (string-downcase (symbol-name (num-type-kind type))))
    (ref-type (let* ((heap (ref-type-heap-type type))
                     (short (and (ref-type-nullable type) (keywordp heap)
                                 (car (rassoc heap *ref-shorthands*)))))
                (or short
                    (format nil "(ref~:[~; null~] ~A)" (ref-type-nullable type)
                            (heap-type-text heap)))))))

(defun storage-text (storage)
  (if (keywordp storage) (string-downcase (symbol-name storage)) (vt-text storage)))

(defun field-type-text (field)
  (if (field-type-mutable field)
      (format nil "(mut ~A)" (storage-text (field-type-storage field)))
      (storage-text (field-type-storage field))))

(defun params-text (params)
  (format nil "~{~A~}"
          (mapcar (lambda (p)
                    (format nil " (param~@[ ~A~] ~A)" (and (car p) (id-text (car p))) (vt-text (cdr p))))
                  params)))

(defun results-text (results)
  "Text of RESULTS with a leading space: one (result ...) group, or the empty
string."
  (if results
      (format nil " (result~{ ~A~})" (mapcar #'vt-text results))
      ""))

(defun type-use-text (use)
  "Text of USE with a leading space, or the empty string."
  (concatenate 'string
               (if (type-use-index use)
                   (format nil " (type ~A)" (idx-text (type-use-index use)))
                   "")
               (params-text (type-use-params use))
               (results-text (type-use-results use))))

(defun limits-text (limits)
  (format nil "~:[~;i64 ~]~D~@[ ~D~]" (eq (limits-address-type limits) :i64)
          (limits-min limits) (limits-max limits)))

(defun global-type-text (global)
  (if (global-mutable global)
      (format nil "(mut ~A)" (vt-text (global-val-type global)))
      (vt-text (global-val-type global))))

(defun name-part (name)
  (if name (format nil " ~A" (id-text name)) ""))

;;; Instructions

(defun memory-idx-text (idx)
  "Text of a memory IDX, or NIL for memory 0 written without a name (omitted)."
  (and idx (or (idx-name idx) (not (eql 0 (idx-value idx))))
       (idx-text idx)))

(defun memarg-text (memarg info)
  (format nil "~@[ ~A~]~:[ offset=~D~;~*~]~:[ align=~D~;~*~]"
          (memory-idx-text (memarg-memory memarg))
          (zerop (memarg-offset memarg)) (memarg-offset memarg)
          (eql (memarg-align memarg) (and info (op-info-align info))) (memarg-align memarg)))

(defun float-arg-text (arg bits)
  (case arg
    (:nan-canonical "nan:canonical")
    (:nan-arithmetic "nan:arithmetic")
    (t (float-bits-text arg bits))))

(defun v128-const-text (args)
  "The immediates of v128.const ARGS: i32x4 and four unsigned hex lanes, lane 0
first; a .wast result with NaN-pattern lanes in its own shape."
  (destructuring-bind (bits &optional shape lanes) args
    (if shape
        (let ((width (if (eq shape :f32x4) 32 64)))
          (format nil " ~(~A~)~{ ~A~}" shape
                  (mapcar (lambda (lane) (float-arg-text lane width)) lanes)))
        (format nil " i32x4~{ 0x~(~X~)~}"
                (loop for i below 4 collect (ldb (byte 32 (* 32 i)) bits))))))

(defun plain-text (insn)
  (let* ((op (instruction-op insn))
         (info (op-info-of op))
         (args (instruction-args insn)))
    (with-output-to-string (s)
      (write-string (op-name op) s)
      (case (and info (op-info-imm info))
        ((:i32 :i64 :ref-extern) (when args (format s " ~D" (first args))))
        (:type-n (format s " ~A ~D" (idx-text (first args)) (second args)))
        (:ref-type (format s " ~A" (vt-text (first args))))
        (:br-cast (format s " ~A ~A ~A" (idx-text (first args)) (vt-text (second args))
                          (vt-text (third args))))
        (:f32 (format s " ~A" (float-arg-text (first args) 32)))
        (:f64 (format s " ~A" (float-arg-text (first args) 64)))
        (:memarg (write-string (memarg-text (first args) info) s))
        (:memarg-lane (format s "~A ~D" (memarg-text (first args) info) (second args)))
        (:v128 (write-string (v128-const-text args) s))
        (:lane (format s " ~D" (first args)))
        (:shuffle (format s "~{ ~D~}" (first args)))
        (:call-indirect (format s " ~A~A" (idx-text (first args)) (type-use-text (second args))))
        (:select (when args
                   (format s " (result~{ ~A~})" (mapcar #'vt-text (first args)))))
        (:heap-type (when args (format s " ~A" (heap-type-text (first args)))))
        (:memory (format s "~@[ ~A~]" (memory-idx-text (first args))))
        (:memory-copy (when (or (memory-idx-text (first args)) (memory-idx-text (second args)))
                        (format s " ~A ~A" (idx-text (first args)) (idx-text (second args)))))
        (:memory-init (format s "~@[ ~A~] ~A" (memory-idx-text (first args))
                              (idx-text (second args))))
        (t (dolist (arg args)
             (when (typep arg 'idx) (format s " ~A" (idx-text arg)))))))))

(defun catch-text (clause)
  "Text of try_table catch CLAUSE, e.g. (catch $e $l)."
  (format nil "(~(~A~)~{ ~A~})" (first clause) (mapcar #'idx-text (rest clause))))

(defun block-header (insn)
  (format nil "~A~A~A~{ ~A~}" (op-name (instruction-op insn))
          (name-part (instruction-label insn))
          (let ((bt (instruction-block-type insn)))
            (if bt (type-use-text bt) ""))
          (when (eq (instruction-op insn) :try_table)
            (mapcar #'catch-text (first (instruction-args insn))))))

(defun print-flat (insn)
  (emit-comments (node-comments insn))
  (case (instruction-op insn)
    ((:block :loop :try_table)
     (emit-line "~A" (block-header insn))
     (indented
       (print-instrs (instruction-body insn))
       (emit-comments (node-trailing-comments insn)))
     (emit-line "end"))
    (:if
     (emit-line "~A" (block-header insn))
     (indented
       (print-instrs (instruction-body insn))
       (emit-comments (node-trailing-comments insn)))
     (when (or (instruction-else insn) (instruction-else-trailing-comments insn))
       (emit-line "else")
       (indented
         (print-instrs (instruction-else insn))
         (emit-comments (instruction-else-trailing-comments insn))))
     (emit-line "end"))
    (t (emit-line "~A" (plain-text insn)))))

(defstruct (tree (:constructor make-tree (insn operands pushes &optional plain)) (:copier nil))
  "INSN with the trees of its OPERANDS. PLAIN: written without parentheses, so it
is no operand."
  insn operands pushes plain)

(defun type-use-shape (use)
  (values (length (type-use-params use)) (length (type-use-results use))))

(defun stack-shape (insn)
  "Values: how many operands INSN takes and how many results it leaves, or NIL."
  (let* ((op (instruction-op insn))
         (info (op-info-of op)))
    (case op
      ((:block :loop :try_table)
       (let ((bt (instruction-block-type insn)))
         (values nil (if bt (length (type-use-results bt)) 0))))
      (:if (values 1 (length (type-use-results (instruction-block-type insn)))))
      ((:call :return_call)
       (let* ((index (idx-value (first (instruction-args insn))))
              (callee (and *funcs* (integerp index) (< index (length *funcs*))
                           (aref *funcs* index))))
         (if callee (type-use-shape (func-type-use callee)) (values nil nil))))
      ((:call_indirect :return_call_indirect)
       (multiple-value-bind (params results) (type-use-shape (second (instruction-args insn)))
         (values (1+ params) results)))
      (:struct.new
       (let* ((index (idx-value (first (instruction-args insn))))
              (def (and *types* (integerp index) (< -1 index (length *types*))
                        (aref *types* index))))
         (if (and def (typep (type-def-type def) 'struct-type))
             (values (length (struct-type-fields (type-def-type def))) 1)
             (values nil nil))))
      (:array.new_fixed (values (second (instruction-args insn)) 1))
      (t (if info
             (values (op-info-pops info) (op-info-pushes info))
             (values nil nil))))))

(defun tree-size (tree)
  "How many instructions TREE holds."
  (1+ (reduce #'+ (tree-operands tree) :key #'tree-size)))

(defun written-operands (insn)
  "The SOURCE-MARK-OPERANDS of INSN, or NIL when it was not read from text."
  (let ((mark (node-source insn)))
    (and mark (source-mark-operands mark))))

(defun canonical-tree-count (pops stack)
  "POPS when that many trees of STACK leave one value each, else 0."
  (if (and pops
           (loop repeat pops
                 for rest = stack then (rest rest)
                 always (and rest
                             (eql 1 (tree-pushes (first rest)))
                             (not (tree-plain (first rest))))))
      pops
      0))

(defun written-tree-count (written stack)
  "How many trees of STACK hold the last WRITTEN instructions, or 0 when none do
exactly (WRITTEN is :PLAIN, or the instructions around it have changed)."
  (if (eq written :plain)
      0
      (loop with size = 0
            for count from 0
            for rest = stack then (rest rest)
            for tree = (first rest)
            when (= size written) return count
            when (or (null tree) (tree-plain tree) (> size written)) return 0
            do (incf size (tree-size tree)))))

(defun fold-seq (instrs)
  "Trees over INSTRS: each instruction takes contiguous preceding trees as
operands, so unfolding the trees gives INSTRS back in order. In style :SOURCE an
instruction read from text takes those it was written with."
  (let ((stack '()))
    (dolist (insn instrs (nreverse stack))
      (let ((written (and (eq *style* :source) (written-operands insn))))
        (multiple-value-bind (pops pushes) (stack-shape insn)
          (let ((count (if written
                           (written-tree-count written stack)
                           (canonical-tree-count pops stack))))
            (setf stack (cons (make-tree insn (reverse (subseq stack 0 count)) pushes (eq written :plain))
                              (nthcdr count stack)))))))))

(defun print-folded-seq (instrs)
  (mapc #'print-tree (fold-seq instrs)))

(defun print-tree (tree)
  (let ((insn (tree-insn tree)))
    (when (tree-plain tree)
      (return-from print-tree (print-flat insn)))
    (emit-comments (node-comments insn))
    (case (instruction-op insn)
      ((:block :loop :try_table)
       (emit-line "(~A" (block-header insn))
       (indented
         (print-folded-seq (instruction-body insn))
         (emit-comments (node-trailing-comments insn)))
       (emit-line ")"))
      (:if
       (emit-line "(~A" (block-header insn))
       (indented
         (mapc #'print-tree (tree-operands tree))
         (emit-line "(then")
         (indented
           (print-folded-seq (instruction-body insn))
           (emit-comments (node-trailing-comments insn)))
         (emit-line ")")
         (when (or (instruction-else insn) (instruction-else-trailing-comments insn))
           (emit-line "(else")
           (indented
             (print-folded-seq (instruction-else insn))
             (emit-comments (instruction-else-trailing-comments insn)))
           (emit-line ")")))
       (emit-line ")"))
      (t
       (if (tree-operands tree)
           (progn
             (emit-line "(~A" (plain-text insn))
             (indented (mapc #'print-tree (tree-operands tree)))
             (emit-line ")"))
           (emit-line "(~A)" (plain-text insn)))))))

(defun print-instrs (instrs)
  (if (eq *style* :flat)
      (mapc #'print-flat instrs)
      (print-folded-seq instrs)))

;;; Fields

(defgeneric print-field (node)
  (:documentation "Print module field NODE to *OUT*."))

(defun import-desc-text (desc)
  (etypecase desc
    (func (format nil "(func~A~A)" (name-part (func-name desc))
                  (type-use-text (func-type-use desc))))
    (table (format nil "(table~A ~A ~A)" (name-part (table-name desc))
                   (limits-text (table-limits desc)) (vt-text (table-ref-type desc))))
    (memory (format nil "(memory~A ~A)" (name-part (memory-name desc))
                    (limits-text (memory-limits desc))))
    (global (format nil "(global~A ~A)" (name-part (global-name desc))
                    (global-type-text desc)))
    (tag (format nil "(tag~A~A)" (name-part (tag-name desc))
                 (type-use-text (tag-type-use desc))))))

(defun comp-type-text (comp)
  "Text of composite type COMP: (func ...), (struct (field ...)*) or (array ft)."
  (etypecase comp
    (func-type (format nil "(func~A~A)" (params-text (func-type-params comp))
                       (results-text (func-type-results comp))))
    (struct-type (format nil "(struct~{ ~A~})"
                         (mapcar (lambda (f)
                                   (format nil "(field~@[ ~A~] ~A)" (and (field-type-name f) (id-text (field-type-name f)))
                                           (field-type-text f)))
                                 (struct-type-fields comp))))
    (array-type (format nil "(array ~A)" (field-type-text (array-type-field comp))))))

(defun type-def-text (node)
  "type $name and its definition: the composite type alone when final with no
supertypes, else (sub final? idx* comptype)."
  (let ((comp (comp-type-text (type-def-type node)))
        (supers (type-def-supertypes node)))
    (format nil "type~A ~A" (name-part (type-def-name node))
            (if (and (type-def-final node) (null supers))
                comp
                (format nil "(sub~:[~; final~]~{ ~A~} ~A)" (type-def-final node)
                        (mapcar #'idx-text supers) comp)))))

(defmethod print-field ((node type-def))
  (emit-node node (type-def-text node)))

(defmethod print-field ((node rec-group))
  (let ((types (rec-group-types node)))
    (if (or (node-trailing-comments node)
            (some (lambda (td) (or (node-comments td) (node-trailing-comments td))) types))
        (emit-node node "rec" (lambda () (mapc #'print-field types)))
        (emit-node node (format nil "rec~{ (~A)~}" (mapcar #'type-def-text types))))))

(defmethod print-field ((node func))
  (emit-node node
             (format nil "func~A~A~{~A~}" (name-part (func-name node))
                     (type-use-text (func-type-use node))
                     (mapcar (lambda (l)
                               (format nil " (local~@[ ~A~] ~A)" (and (car l) (id-text (car l))) (vt-text (cdr l))))
                             (func-locals node)))
             (when (func-body node)
               (lambda () (print-instrs (func-body node))))))

(defmethod print-field ((node table))
  (emit-node node (format nil "table~A ~A ~A" (name-part (table-name node))
                          (limits-text (table-limits node)) (vt-text (table-ref-type node)))
             (when (table-init node)
               (lambda () (print-instrs (table-init node))))))

(defmethod print-field ((node memory))
  (emit-node node (format nil "memory~A ~A" (name-part (memory-name node))
                          (limits-text (memory-limits node)))))

(defmethod print-field ((node global))
  (emit-node node (format nil "global~A ~A" (name-part (global-name node))
                          (global-type-text node))
             (when (global-init node)
               (lambda () (print-instrs (global-init node))))))

(defmethod print-field ((node tag))
  (emit-node node (format nil "tag~A~A" (name-part (tag-name node))
                          (type-use-text (tag-type-use node)))))

(defmethod print-field ((node wasm-import))
  (emit-node node (format nil "import ~A ~A ~A" (name-text (import-module node))
                          (name-text (import-name node)) (import-desc-text (import-desc node)))))

(defmethod print-field ((node wasm-export))
  (emit-node node (format nil "export ~A (~(~A~) ~A)" (name-text (export-name node))
                          (export-kind node) (idx-text (export-index node)))))

(defmethod print-field ((node start))
  (emit-node node (format nil "start ~A" (idx-text (start-func node)))))

(defun print-offset (instrs)
  (emit-line "(offset")
  (indented (print-instrs instrs))
  (emit-line ")"))

(defmethod print-field ((node element-segment))
  (emit-node node
             (format nil "elem~A~A" (name-part (elem-name node))
                     (case (elem-mode node)
                       (:declarative " declare")
                       (:active (format nil " (table ~A)" (idx-text (or (elem-table node)
                                                                          (make-idx 0)))))
                       (t "")))
             (lambda ()
               (when (eq (elem-mode node) :active)
                 (print-offset (elem-offset node)))
               (emit-line "~A" (vt-text (elem-ref-type node)))
               (dolist (item (elem-items node))
                 (emit-line "(item")
                 (indented (print-instrs item))
                 (emit-line ")")))))

(defmethod print-field ((node data-segment))
  (emit-node node
             (format nil "data~A~A" (name-part (data-name node))
                     (if (eq (data-mode node) :active)
                         (format nil " (memory ~A)" (idx-text (or (data-memory node) (make-idx 0))))
                         ""))
             (lambda ()
               (when (eq (data-mode node) :active)
                 (print-offset (data-offset node)))
               (emit-line "~A" (bytes-text (data-bytes node))))))

(defmethod print-field ((node custom-section))
  (emit-node node
             (format nil "@custom ~A~@[ ~A~] ~A" (name-text (custom-name node))
                     (let ((placement (custom-placement node)))
                       (when placement
                         (format nil "(~(~A~) ~A)" (first placement)
                                 (keyword-text (second placement) *section-names*))))
                     (bytes-text (custom-bytes node)))))

(defmethod print-field ((node instruction))
  (print-instrs (list node)))

(defun print-module (module)
  (let ((*funcs* (module-index-space module :func))
        (*types* (coerce (module-types module) 'simple-vector)))
    (emit-node module (format nil "module~A" (name-part (module-name module)))
               (when (module-fields module)
                 (lambda () (mapc #'print-field (module-fields module)))))))

(defun write-wat (object &key stream (style :folded) module)
  "Print OBJECT as WAT in STYLE :folded, :flat or :source: a wasm-module, a field,
an instruction, a list of fields or instructions, or a type on one line (a val-type
such as i32 or (ref null $t); a func-type, struct-type or array-type as
(func ...), (struct ...), (array ...); a type-use as its (type ...), (param ...)
and (result ...) parts). :FOLDED folds every instruction whose operands allow it,
:FLAT none; :SOURCE folds an instruction read from text as it was written there
and any other as :FOLDED does. MODULE, a wasm-module, gives instructions printed
outside it its functions and types, so call and struct.new fold. Returns a string
when STREAM is NIL, else OBJECT. Anything else signals a TYPE-ERROR."
  (check-type style (member :folded :flat :source))
  (flet ((emit (out)
           (let ((*out* out) (*indent* 0) (*style* style)
                 (*funcs* (if module (module-index-space module :func) *funcs*))
                 (*types* (if module (coerce (module-types module) 'simple-vector) *types*)))
             (etypecase object
               (wasm-module (print-module object))
               (instruction (print-instrs (list object)))
               ((or num-type ref-type) (emit-line "~A" (vt-text object)))
               ((or func-type struct-type array-type) (emit-line "~A" (comp-type-text object)))
               (type-use (emit-line "~A" (string-left-trim " " (type-use-text object))))
               (list (if (every (lambda (x) (typep x 'instruction)) object)
                         (print-instrs object)
                         (mapc #'print-field object)))
               (wasm-node (print-field object))))))
    (if stream
        (progn (emit stream) object)
        (with-output-to-string (out) (emit out)))))
