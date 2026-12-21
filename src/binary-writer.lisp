(in-package #:wasm-protocol)

;;; WRITE-WASM: the canonical WebAssembly 3.0 binary of a module model, with the
;;; name section and the cl-stack.comments section.

(defun encode-error (node control &rest args)
  (error 'wasm-encode-error :node node :message (apply #'format nil control args)))

(defvar *type-index* nil
  "Type use -> type index of the module being written (EQ hash table).")

;;; Plain values

(defun out-heap-type (sink heap node)
  "Heap type HEAP as an s33: an abstract heap type's byte, else its type index."
  (cond ((typep heap 'idx)
         (let ((n (idx-value heap)))
           (unless (and (integerp n) (<= 0 n #xFFFFFFFF))
             (encode-error node "heap type index ~S has no encoding" n))
           (out-s sink n)))
        ((rassoc heap *heap-type-bytes*)
         (out-byte sink (car (rassoc heap *heap-type-bytes*))))
        (t (encode-error node "heap type ~S has no encoding" heap))))

(defun out-vt (sink type node)
  "Value TYPE: a number type's byte; a nullable reference to an abstract heap
type as that heap type's byte alone, other reference types 0x63 (nullable) or
0x64 (non-null) and the heap type."
  (typecase type
    (num-type (out-byte sink (car (rassoc (num-type-kind type) *val-type-bytes*))))
    (ref-type
     (let ((heap (ref-type-heap-type type)))
       (if (and (ref-type-nullable type) (keywordp heap) (rassoc heap *heap-type-bytes*))
           (out-byte sink (car (rassoc heap *heap-type-bytes*)))
           (progn (out-byte sink (if (ref-type-nullable type) #x63 #x64))
             (out-heap-type sink heap node)))))
    (t (encode-error node "value type ~A has no encoding" type))))

(defun out-ref-type (sink type node)
  (unless (typep type 'ref-type)
    (encode-error node "~A is not a reference type" type))
  (out-vt sink type node))

(defun scalar-string-p (string)
  "True when STRING holds Unicode scalar values only. Where CHAR-CODE-LIMIT is
#x10000 (ABCL) a high surrogate followed by a low one is one scalar value."
  (loop with pairs-p = (<= char-code-limit #x10000)
        with i = 0
        while (< i (length string))
        do (let ((code (char-code (char string i))))
             (cond ((not (<= #xD800 code #xDFFF)) (incf i))
                   ((and pairs-p
                         (<= #xD800 code #xDBFF)
                         (< (1+ i) (length string))
                         (<= #xDC00 (char-code (char string (1+ i))) #xDFFF))
                    (incf i 2))
                   (t (return nil))))
        finally (return t)))

(defun out-name (sink string node)
  (unless (and (stringp string) (scalar-string-p string))
    (encode-error node "string ~S is not Unicode scalar values" string))
  (out-sized sink (utf-8-octets string)))

(defun out-limits (sink limits)
  (let* ((max (limits-max limits))
         (flag (first (find (list (limits-address-type limits) (and max t))
                            *limits-flags* :key #'rest :test #'equal))))
    (out-byte sink flag)
    (out-u sink (limits-min limits))
    (when max (out-u sink max))))

(defun out-idx (sink idx)
  (out-u sink (if idx (idx-value idx) 0)))

(defun out-vec (sink list function)
  (out-u sink (length list))
  (dolist (item list) (funcall function item)))

;;; Types: explicit ones, then implicit ones in the text rule's visit order.

(defun short-block-type-p (use)
  (or (null use)
      (and (null (type-use-index use))
           (null (type-use-params use))
           (<= (length (type-use-results use)) 1))))

(defun implicit-candidates (fields)
  "The explicit type-defs of FIELDS an inline type use may resolve to: the bare
function types, (sub ...) ones included. A type inside a written (rec ...) is
not one. This is how the wat crate numbers them (wasmtime 51, the reference)."
  (loop for f in fields
        when (and (typep f 'type-def) (typep (type-def-type f) 'func-type))
          collect f))

(defun assign-types (fields)
  "Values: the entries of the type index space of FIELDS, a list: its type-defs
(rec groups flattened), then a (params . results) val-type list pair per
implicit type; and the type-use -> index table."
  (let* ((defs (type-defs-of fields))
         (candidates (implicit-candidates fields))
         (types (make-array (max 8 (length defs)) :adjustable t :fill-pointer 0))
         (table (make-hash-table :test 'eq)))
    (dolist (def defs) (vector-push-extend def types))
    (labels ((entry-matches-p (entry params results)
               (if (consp entry)
                   (and (same-val-types-p (car entry) params)
                        (same-val-types-p (cdr entry) results))
                   (and (member entry candidates :test #'eq)
                        (let ((sig (type-def-type entry)))
                          (and (same-val-types-p (mapcar #'cdr (func-type-params sig)) params)
                               (same-val-types-p (func-type-results sig) results))))))
             (index-of (params results)
               (or (position-if (lambda (entry) (entry-matches-p entry params results)) types)
                   (progn (vector-push-extend (cons params results) types)
                     (1- (fill-pointer types)))))
             (visit-use (use)
               (when use
                 (setf (gethash use table)
                       (if (type-use-index use)
                           (idx-value (type-use-index use))
                           (index-of (mapcar #'cdr (type-use-params use))
                                     (type-use-results use))))))
             (visit-body (instrs)
               ;; Only the signature matters. In particular, leave scalar
               ;; compact operands unboxed throughout this preorder walk.
               (walk-immediates #'visit-insn instrs :recursive t))
             (visit-insn (op first second insn)
               (declare (ignore first))
               (case op
                 ((:block :loop :if :try_table)
                  (let ((bt (instruction-block-type insn)))
                    (unless (short-block-type-p bt) (visit-use bt))))
                 ((:call_indirect :return_call_indirect) (visit-use second)))))
      (dolist (field fields)
        (typecase field
          (wasm-import (case (import-kind field)
                         (:func (visit-use (func-type-use (import-desc field))))
                         (:tag (visit-use (tag-type-use (import-desc field))))))
          (func (visit-use (func-type-use field))
                (visit-body (func-code field)))
          (tag (visit-use (tag-type-use field))))))
    (values (coerce types 'list) table)))

(defun type-index-of (use node)
  (or (and use (gethash use *type-index*))
      (encode-error node "type use without a type index")))

(defun out-field-type (sink field node)
  (case (field-type-storage field)
    (:i8 (out-byte sink #x78))
    (:i16 (out-byte sink #x77))
    (t (out-vt sink (field-type-storage field) node)))
  (out-byte sink (if (field-type-mutable field) 1 0)))

(defun out-comp-type (sink comp node)
  (etypecase comp
    (func-type
     (out-byte sink #x60)
     (out-vec sink (mapcar #'cdr (func-type-params comp)) (lambda (vt) (out-vt sink vt node)))
     (out-vec sink (func-type-results comp) (lambda (vt) (out-vt sink vt node))))
    (struct-type
     (out-byte sink #x5F)
     (out-vec sink (struct-type-fields comp) (lambda (f) (out-field-type sink f node))))
    (array-type
     (out-byte sink #x5E)
     (out-field-type sink (array-type-field comp) node))))

(defun out-sub-type (sink def)
  "DEF as a subtype: bare when final with no supertypes, else 0x4F (final) or
0x50 and the supertype indices."
  (let ((supers (type-def-supertypes def)))
    (unless (and (type-def-final def) (null supers))
      (out-byte sink (if (type-def-final def) #x4F #x50))
      (out-vec sink supers (lambda (idx) (out-idx sink idx))))
    (out-comp-type sink (type-def-type def) def)))

(defun out-type-entry (sink entry node)
  "One entry of the type section: a type-def, a rec-group (0x4E, whatever its
size) or an implicit (params . results)."
  (etypecase entry
    (type-def (out-sub-type sink entry))
    (rec-group
     (out-byte sink #x4E)
     (out-vec sink (rec-group-types entry) (lambda (def) (out-sub-type sink def))))
    (cons
     (out-byte sink #x60)
     (out-vec sink (car entry) (lambda (vt) (out-vt sink vt node)))
     (out-vec sink (cdr entry) (lambda (vt) (out-vt sink vt node))))))

;;; Instructions

(defun out-opcode (sink insn)
  (let ((code (gethash (instruction-op insn) *opcode-by-op*)))
    (unless code
      (encode-error insn "~(~A~) has no binary encoding" (instruction-op insn)))
    (out-byte sink (car code))
    (when (cdr code) (out-u sink (cdr code)))))

(defun int-arg (insn bits)
  (let ((value (first (instruction-args insn))))
    (unless (integerp value)
      (encode-error insn "~(~A~) argument ~S has no encoding" (instruction-op insn) value))
    (let ((value (ldb (byte bits 0) value)))
      (if (logbitp (1- bits) value) (- value (ash 1 bits)) value))))

(defun bits-arg (insn bits)
  (let ((value (first (instruction-args insn))))
    (unless (and (integerp value) (<= 0 value) (< value (ash 1 bits)))
      (encode-error insn "~(~A~) argument ~S has no encoding" (instruction-op insn) value))
    value))

(defun out-block-type (sink use insn)
  (cond ((and use (type-use-index use))
         (out-s sink (idx-value (type-use-index use))))
        ((short-block-type-p use)
         (if (and use (type-use-results use))
             (out-vt sink (first (type-use-results use)) insn)
             (out-byte sink #x40)))
        (t (out-s sink (type-index-of use insn)))))

(defun out-memarg (sink memarg insn)
  "Log2 alignment, with bit 6 and the memory index only for a memory other than 0."
  (let ((align (memarg-align memarg))
        (memory (let ((idx (memarg-memory memarg))) (if idx (idx-value idx) 0))))
    (unless (and (integerp align) (plusp align) (= 1 (logcount align)))
      (encode-error insn "alignment ~A is not a power of two" align))
    (if (eql memory 0)
        (out-u sink (1- (integer-length align)))
        (progn (out-u sink (logior #x40 (1- (integer-length align))))
          (out-u sink memory)))
    (out-u sink (memarg-offset memarg))))

(defun v128-bits-arg (insn)
  (let ((args (instruction-args insn)))
    (unless (and (null (rest args)) (integerp (first args)) (<= 0 (first args))
                 (< (first args) (ash 1 128)))
      (encode-error insn "v128.const argument ~S has no encoding" args))
    (first args)))

(defun out-instr (sink insn)
  (let* ((op (instruction-op insn))
         (info (op-info-of op))
         (args (instruction-args insn)))
    (unless info (encode-error insn "unknown instruction ~S" op))
    (case (op-info-imm info)
      (:select
       (if args
           (progn (out-byte sink #x1C)
                  (out-vec sink (first args) (lambda (type) (out-vt sink type insn))))
           (out-byte sink #x1B)))
      ((:ref-extern :wast-pattern)
       (encode-error insn "~(~A~) has no binary encoding" op))
      (:ref-type
       (let ((type (first args)))
         (unless (typep type 'ref-type)
           (encode-error insn "~(~A~) argument ~S is not a reference type" op type))
         (out-byte sink #xFB)
         (out-u sink (+ (cdr (gethash op *opcode-by-op*)) (if (ref-type-nullable type) 1 0)))
         (out-heap-type sink (ref-type-heap-type type) insn)))
      (t
       (out-opcode sink insn)
       (ecase (op-info-imm info)
         (:none)
         ((:block :loop :if)
          (out-block-type sink (instruction-block-type insn) insn)
          (out-instrs sink (instruction-body insn))
          (when (and (eq op :if) (instruction-else insn))
            (out-byte sink #x05)
            (out-instrs sink (instruction-else insn)))
          (out-byte sink #x0B))
         (:try-table
          (out-block-type sink (instruction-block-type insn) insn)
          (out-vec sink (first args)
                   (lambda (clause)
                     (out-byte sink (ecase (first clause)
                                      (:catch 0) (:catch_ref 1) (:catch_all 2) (:catch_all_ref 3)))
                     (dolist (idx (rest clause)) (out-idx sink idx))))
          (out-instrs sink (instruction-body insn))
          (out-byte sink #x0B))
         ((:label :func :local :global :elem :data :table :type :tag)
          (out-idx sink (first args)))
         ((:type-field :type-data :type-elem :type-type)
          (out-idx sink (first args))
          (out-idx sink (second args)))
         (:type-n
          (out-idx sink (first args))
          (out-u sink (second args)))
         (:br-cast
          (destructuring-bind (label rt1 rt2) args
            (out-byte sink (logior (if (ref-type-nullable rt1) 1 0) (if (ref-type-nullable rt2) 2 0)))
            (out-idx sink label)
            (out-heap-type sink (ref-type-heap-type rt1) insn)
            (out-heap-type sink (ref-type-heap-type rt2) insn)))
         (:br-table
          (let ((labels (butlast args)))
            (out-vec sink labels (lambda (idx) (out-idx sink idx)))
            (out-idx sink (car (last args)))))
         (:call-indirect
          (out-u sink (type-index-of (second args) insn))
          (out-idx sink (first args)))
         (:memarg (out-memarg sink (first args) insn))
         (:memarg-lane (out-memarg sink (first args) insn) (out-byte sink (second args)))
         (:v128 (out-fixed sink (v128-bits-arg insn) 16))
         (:lane (out-byte sink (first args)))
         (:shuffle (dolist (lane (first args)) (out-byte sink lane)))
         (:heap-type (out-heap-type sink (first args) insn))
         (:table-copy (out-idx sink (first args)) (out-idx sink (second args)))
         (:table-init (out-idx sink (second args)) (out-idx sink (first args)))
         (:memory (out-idx sink (first args)))
         (:memory-copy (out-idx sink (first args)) (out-idx sink (second args)))
         (:memory-init (out-idx sink (second args)) (out-idx sink (first args)))
         (:i32 (out-s sink (int-arg insn 32)))
         (:i64 (out-s sink (int-arg insn 64)))
         (:f32 (out-fixed sink (bits-arg insn 32) 4))
         (:f64 (out-fixed sink (bits-arg insn 64) 8)))))))

(defun out-instrs (sink instrs)
  (dolist (insn instrs) (out-instr sink insn)))

(defun out-expr (sink instrs)
  (out-instrs sink instrs)
  (out-byte sink #x0B))

(defun uses-data-count-p (instrs)
  (dolist (insn instrs nil)
    (when (or (member (instruction-op insn)
                      '(:memory.init :data.drop :array.new_data :array.init_data))
              (uses-data-count-p (instruction-body insn))
              (uses-data-count-p (instruction-else insn)))
      (return t))))

;;; Sections

(defun out-section (sink id function)
  "Section ID with the content FUNCTION writes into a fresh sink."
  (let ((content (make-sink)))
    (funcall function content)
    (out-byte sink id)
    (out-sized sink content)))

(defun out-import (sink import)
  (out-name sink (import-module import) import)
  (out-name sink (import-name import) import)
  (let ((desc (import-desc import)))
    (ecase (import-kind import)
      (:func (out-byte sink 0) (out-u sink (type-index-of (func-type-use desc) import)))
      (:table (out-byte sink 1) (out-ref-type sink (table-ref-type desc) import)
       (out-limits sink (table-limits desc)))
      (:memory (out-byte sink 2) (out-limits sink (memory-limits desc)))
      (:global (out-byte sink 3) (out-vt sink (global-val-type desc) import)
       (out-byte sink (if (global-mutable desc) 1 0)))
      (:tag (out-byte sink 4) (out-byte sink 0)
            (out-u sink (type-index-of (tag-type-use desc) import))))))

(defun ref-func-items-p (elem)
  "ELEM has type (ref func) and only ref.func items: the function-index form
(flags 0-3), which reads back as (ref func)."
  (let ((type (elem-ref-type elem)))
    (and (typep type 'ref-type)
         (not (ref-type-nullable type))
         (eq :func (ref-type-heap-type type))
         (every (lambda (item)
                  (and (consp item) (null (cdr item))
                       (eq :ref.func (instruction-op (first item)))))
                (elem-items elem)))))

(defun out-elem (sink elem)
  (let* ((funcs (ref-func-items-p elem))
         (mode (elem-mode elem))
         (table (if (elem-table elem) (idx-value (elem-table elem)) 0))
         (flags (ecase mode
                  (:active (cond ((and funcs (eql table 0)) 0)
                                 (funcs 2)
                                 ((and (eql table 0)
                                       (eq :funcref (val-type-designator (elem-ref-type elem))))
                                  4)
                                 (t 6)))
                  (:passive (if funcs 1 5))
                  (:declarative (if funcs 3 7)))))
    (out-u sink flags)
    (when (member flags '(2 6)) (out-u sink table))
    (when (eq mode :active) (out-expr sink (elem-offset elem)))
    (cond (funcs
           (unless (eql flags 0) (out-byte sink 0))
           (out-vec sink (elem-items elem)
                    (lambda (item) (out-idx sink (first (instruction-args (first item)))))))
          (t
           (unless (eql flags 4) (out-ref-type sink (elem-ref-type elem) elem))
           (out-vec sink (elem-items elem) (lambda (item) (out-expr sink item)))))))

(defun out-data (sink data)
  (let ((memory (if (data-memory data) (idx-value (data-memory data)) 0)))
    (ecase (data-mode data)
      (:passive (out-u sink 1))
      (:active (if (eql memory 0)
                   (out-u sink 0)
                   (progn (out-u sink 2) (out-u sink memory)))
       (out-expr sink (data-offset data))))
    (out-sized sink (data-bytes data))))

(defun local-runs (locals)
  "((count . val-type) ...) of consecutive equal local types."
  (let ((runs '()))
    (dolist (local locals (nreverse runs))
      (if (and runs (model-equal (cdr (first runs)) (cdr local)))
          (incf (car (first runs)))
          (push (cons 1 (cdr local)) runs)))))

(defun out-code (sink func)
  (let ((entry (make-sink)))
    (out-vec entry (local-runs (func-locals func))
             (lambda (run) (out-u entry (car run)) (out-vt entry (cdr run) func)))
    (out-expr entry (func-body func))
    (out-sized sink entry)))

;;; The name section

(defun binary-func-space (fields)
  "Imported function descriptions, then defined functions."
  (append (loop for f in fields
                when (and (typep f 'wasm-import) (eq (import-kind f) :func))
                  collect (import-desc f))
          (remove-if-not (lambda (f) (typep f 'func)) fields)))

(defun kind-space (fields kind class)
  (append (loop for f in fields
                when (and (typep f 'wasm-import) (eq (import-kind f) kind))
                  collect (import-desc f))
          (remove-if-not (lambda (f) (typep f class)) fields)))

(defun labelled-instructions (instrs)
  "Block, loop and if instructions of INSTRS in preorder."
  (let ((out '()))
    (labels ((walk (list)
               (dolist (insn list)
                 (when (member (instruction-op insn) '(:block :loop :if :try_table))
                   (push insn out))
                 (walk (instruction-body insn))
                 (walk (instruction-else insn)))))
      (walk instrs))
    (nreverse out)))

(defun name-map (nodes name-of)
  "((index . name) ...) of NODES with a non-NIL name."
  (loop for node in nodes
        for i from 0
        for name = (funcall name-of node)
        when name collect (cons i name)))

(defun indirect-map (nodes inner)
  (loop for node in nodes
        for i from 0
        for map = (funcall inner node)
        when map collect (cons i map)))

(defun out-name-map (sink map node)
  (out-vec sink map (lambda (entry)
                      (out-u sink (car entry))
                      (out-name sink (cdr entry) node))))

(defun local-names (func)
  (name-map (append (type-use-params (func-type-use func))
                    (if (typep func 'func) (func-locals func) '()))
            #'car))

(defun name-section-content (module)
  "The name section content of MODULE, or NIL when nothing has a name."
  (let* ((fields (module-fields module))
         (funcs (binary-func-space fields))
         (defined (remove-if-not (lambda (f) (typep f 'func)) fields))
         (types (type-defs-of fields))
         (sink (make-sink))
         (any nil))
    (flet ((sub (id function)
             (let ((content (make-sink)))
               (when (funcall function content)
                 (setf any t)
                 (out-byte sink id)
                 (out-sized sink content))))
           (direct (nodes name-of)
             (lambda (content)
               (let ((map (name-map nodes name-of)))
                 (when map (out-name-map content map module) t))))
           (indirect (map)
             (lambda (content)
               (when map
                 (out-vec content map (lambda (entry)
                                        (out-u content (car entry))
                                        (out-name-map content (cdr entry) module)))
                 t))))
      (sub 0 (lambda (content)
               (when (module-name module)
                 (out-name content (module-name module) module)
                 t)))
      (sub 1 (direct funcs #'func-name))
      (sub 2 (indirect (indirect-map funcs #'local-names)))
      (sub 3 (indirect (loop for f in funcs
                             for i from 0
                             for map = (and (typep f 'func) (member f defined)
                                            (name-map (labelled-instructions (func-body f))
                                                      #'instruction-label))
                             when map collect (cons i map))))
      (sub 4 (direct types #'type-def-name))
      (sub 5 (direct (kind-space fields :table 'table) #'table-name))
      (sub 6 (direct (kind-space fields :memory 'memory) #'memory-name))
      (sub 7 (direct (kind-space fields :global 'global) #'global-name))
      (sub 8 (direct (remove-if-not (lambda (f) (typep f 'element-segment)) fields)
                     #'elem-name))
      (sub 9 (direct (remove-if-not (lambda (f) (typep f 'data-segment)) fields)
                     #'data-name))
      (sub 10 (indirect (indirect-map types (lambda (td)
                                              (let ((comp (type-def-type td)))
                                                (and (typep comp 'struct-type)
                                                     (name-map (struct-type-fields comp)
                                                               #'field-type-name)))))))
      (sub 11 (direct (kind-space fields :tag 'tag) #'tag-name))
      (sub 12 (indirect (indirect-map types (lambda (td)
                                              (let ((sig (type-def-type td)))
                                                (and (typep sig 'func-type)
                                                     (name-map (func-type-params sig) #'car))))))))
    (and any (sink-octets sink))))

;;; The comments section

(defun key< (a b)
  (loop for x in a
        for y in b
        do (cond ((< x y) (return t))
                 ((> x y) (return nil)))
        finally (return (< (length a) (length b)))))

(defun comment-entries (module customs)
  "((key target-octets slot comments) ...) of MODULE sorted by key. CUSTOMS are
the custom-section fields in written order."
  (let ((entries '())
        (fields (module-fields module)))
    (labels ((note (key target node)
               (loop for (slot comments) in (list (list 0 (node-comments node))
                                                  (list 1 (node-trailing-comments node))
                                                  (list 2 (and (typep node 'instruction)
                                                               (instruction-else-trailing-comments node))))
                     when comments
                       do (push (list (append key (list slot)) target slot comments node)
                                entries)))
             (target (tag &rest parts)
               (let ((sink (make-sink)))
                 (out-byte sink tag)
                 (loop for (kind value) on parts by #'cddr
                       do (ecase kind
                            (:byte (out-byte sink value))
                            (:u32 (out-u sink value))))
                 (sink-octets sink)))
             (exprs (section index expr k instrs)
               (let ((n -1))
                 (labels ((walk (list)
                            (dolist (insn list)
                              (incf n)
                              (note (list 2 section index expr (or k -1) n)
                                    (if k
                                        (target 2 :byte section :u32 index :byte expr
                                                  :u32 k :u32 n)
                                        (target 2 :byte section :u32 index :byte expr
                                                  :u32 n))
                                    insn)
                              (walk (instruction-body insn))
                              (walk (instruction-else insn)))))
                   (walk instrs))))
             (section-of (field)
               (typecase field
                 (type-def :type) (wasm-import :import) (func :func) (table :table)
                 (memory :memory) (global :global) (tag :tag) (wasm-export :export) (start :start)
                 (element-segment :elem) (data-segment :data) (custom-section :custom))))
      (note (list 0) (target 0) module)
      (let ((counters (make-hash-table :test 'eq)))
        (dolist (field (loop for f in fields
                             if (typep f 'rec-group) append (rec-group-types f)
                               else collect f))
          (let* ((section (section-of field))
                 (byte (cdr (assoc section *comment-section-bytes*)))
                 (index (if (eq section :custom)
                            (position field customs)
                            (prog1 (gethash section counters 0)
                              (incf (gethash section counters 0))))))
            (when (and byte index)
              (note (list 1 byte index) (target 1 :byte byte :u32 index) field)
              (typecase field
                (func (exprs byte index 0 nil (func-body field)))
                (global (exprs byte index 1 nil (global-init field)))
                (table (exprs byte index 5 nil (table-init field)))
                (element-segment
                 (exprs byte index 2 nil (elem-offset field))
                 (loop for item in (elem-items field)
                       for k from 0
                       do (exprs byte index 3 k item)))
                (data-segment (exprs byte index 4 nil (data-offset field)))))))))
    (sort entries #'key< :key #'first)))

(defun comments-section-content (module customs)
  "The cl-stack.comments content of MODULE, or NIL when it has no comment."
  (let ((entries (comment-entries module customs)))
    (when entries
      (let ((sink (make-sink)))
        (out-u sink 1)
        (out-vec sink entries
                 (lambda (entry)
                   (destructuring-bind (key target slot comments node) entry
                     (declare (ignore key node))
                     (out-bytes sink target)
                     (out-byte sink slot)
                     (out-vec sink comments
                              (lambda (c)
                                (out-byte sink (ecase (comment-kind c) (:line 0) (:block 1)))
                                (out-name sink (comment-text c) c))))))
        (sink-octets sink)))))

;;; The module

(defun customs-in-written-order (customs)
  (let ((out '()))
    (flet ((take (placement)
             (dolist (c customs)
               (when (equal (custom-placement c) placement) (push c out)))))
      (take '(:before :type))
      (dolist (slot *section-slots*)
        (unless (eq slot :type) (take (list :before slot)))
        (take (list :after slot)))
      (take nil)
      ;; Placements outside the known slots go last, in field order.
      (dolist (c customs)
        (unless (member c out) (push c out))))
    (nreverse out)))

(defun out-custom (sink name bytes node)
  (out-section sink 0 (lambda (content)
                        (out-name content name node)
                        (out-bytes content bytes))))

(defun encode-module (module names comments)
  (let* ((fields (module-fields module))
         (sink (make-sink)))
    (flet ((of (class) (remove-if-not (lambda (f) (typep f class)) fields)))
      (multiple-value-bind (types *type-index*) (assign-types fields)
        (let* ((imports (of 'wasm-import))
               (funcs (of 'func))
               (tables (of 'table))
               (memories (of 'memory))
               (globals (of 'global))
               (tags (of 'tag))
               (exports (of 'wasm-export))
               (starts (of 'start))
               (elems (of 'element-segment))
               (datas (of 'data-segment))
               (customs (of 'custom-section))
               (written-customs (customs-in-written-order customs))
               (data-count (some (lambda (f) (uses-data-count-p (func-body f))) funcs)))
          (when (cdr starts)
            (encode-error (second starts) "a second start function"))
          (labels ((customs-at (placement)
                     (dolist (c written-customs)
                       (when (equal (custom-placement c) placement)
                         (out-custom sink (custom-name c) (custom-bytes c) c))))
                   (section (slot)
                     (ecase slot
                       (:type
                        (let ((entries (append (remove-if-not (lambda (f) (typep f '(or type-def rec-group))) fields)
                                               (nthcdr (length (type-defs-of fields)) types))))
                          (when entries
                            (out-section sink 1 (lambda (s)
                                                  (out-vec s entries (lambda (entry) (out-type-entry s entry module))))))))
                       (:import
                        (when imports
                          (out-section sink 2 (lambda (s) (out-vec s imports (lambda (i) (out-import s i)))))))
                       (:func
                        (when funcs
                          (out-section sink 3 (lambda (s)
                                                (out-vec s funcs (lambda (f)
                                                                   (out-u s (type-index-of (func-type-use f) f))))))))
                       (:table
                        (when tables
                          (out-section sink 4 (lambda (s)
                                                (out-vec s tables (lambda (tb)
                                                                    (when (table-init tb)
                                                                      (out-byte s #x40)
                                                                      (out-byte s 0))
                                                                    (out-ref-type s (table-ref-type tb) tb)
                                                                    (out-limits s (table-limits tb))
                                                                    (when (table-init tb)
                                                                      (out-expr s (table-init tb)))))))))
                       (:memory
                        (when memories
                          (out-section sink 5 (lambda (s)
                                                (out-vec s memories (lambda (mem) (out-limits s (memory-limits mem))))))))
                       (:tag
                        (when tags
                          (out-section sink 13 (lambda (s)
                                                 (out-vec s tags (lambda (tg)
                                                                   (out-byte s 0)
                                                                   (out-u s (type-index-of (tag-type-use tg) tg))))))))
                       (:global
                        (when globals
                          (out-section sink 6 (lambda (s)
                                                (out-vec s globals (lambda (g)
                                                                     (out-vt s (global-val-type g) g)
                                                                     (out-byte s (if (global-mutable g) 1 0))
                                                                     (out-expr s (global-init g))))))))
                       (:export
                        (when exports
                          (out-section sink 7 (lambda (s)
                                                (out-vec s exports (lambda (e)
                                                                     (out-name s (export-name e) e)
                                                                     (out-byte s (car (rassoc (export-kind e) *kind-bytes*)))
                                                                     (out-idx s (export-index e))))))))
                       (:start
                        (when starts
                          (out-section sink 8 (lambda (s) (out-idx s (start-func (first starts)))))))
                       (:elem
                        (when elems
                          (out-section sink 9 (lambda (s) (out-vec s elems (lambda (e) (out-elem s e)))))))
                       (:datacount
                        (when data-count
                          (out-section sink 12 (lambda (s) (out-u s (length datas))))))
                       (:code
                        (when funcs
                          (out-section sink 10 (lambda (s) (out-vec s funcs (lambda (f) (out-code s f)))))))
                       (:data
                        (when datas
                          (out-section sink 11 (lambda (s) (out-vec s datas (lambda (d) (out-data s d))))))))))
            (out-bytes sink #(0 97 115 109 1 0 0 0))
            (customs-at '(:before :type))
            (dolist (slot *section-slots*)
              (unless (eq slot :type) (customs-at (list :before slot)))
              (section slot)
              (customs-at (list :after slot)))
            (dolist (c written-customs)
              (unless (and (consp (custom-placement c))
                           (member (second (custom-placement c)) *section-slots*))
                (out-custom sink (custom-name c) (custom-bytes c) c)))
            (when (and names (not (find "name" customs :key #'custom-name :test #'equal)))
              (let ((content (name-section-content module)))
                (when content (out-custom sink "name" content module))))
            (when (and comments
                       (not (find "cl-stack.comments" customs :key #'custom-name :test #'equal)))
              (let ((content (comments-section-content module written-customs)))
                (when content (out-custom sink "cl-stack.comments" content module))))))))
    (sink-octets sink)))

(defun write-wasm (module &key stream (names t) (comments t))
  "Write MODULE as a WebAssembly (3.0) binary. STREAM NIL returns a fresh octet
vector; a binary output stream or a pathname (created or superseded) gets the
octets and MODULE is returned. NAMES writes the name section, COMMENTS the
cl-stack.comments section."
  (check-type module wasm-module)
  (let ((octets (encode-module module names comments)))
    (etypecase stream
      (null octets)
      (stream (write-sequence octets stream) module)
      ((or pathname string)
       (with-open-file (out stream :direction :output :element-type '(unsigned-byte 8)
                                   :if-exists :supersede :if-does-not-exist :create)
         (write-sequence octets out))
       module))))
