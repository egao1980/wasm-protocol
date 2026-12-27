(in-package #:wasm-protocol)

;;; READ-WASM: a strict WebAssembly 3.0 binary reader. Names from the name
;;; section and comments from the cl-stack.comments section are applied; other
;;; custom sections stay custom-section fields with their placement.

(defstruct (rstate (:conc-name rs-))
  cur
  (types (make-array 8 :adjustable t :fill-pointer 0))
  (imports '())
  (funcs '())
  (tables '())
  (memories '())
  (globals '())
  (tags '())
  (exports '())
  (start nil)
  (elems '())
  (datas '())
  (items '())
  (data-count nil)
  (data-count-use nil)
  (fixups '())
  (labelled (make-hash-table :test 'eq))
  (module-name nil)
  compact
  (index-pools (make-hash-table :test 'eq)))

(defvar *rs* nil "The reader state.")
(defvar *labelled* nil "Block instructions of the expression being read, newest first.")

(defun fixup (idx space &optional aux)
  (push (list idx space aux) (rs-fixups *rs*))
  idx)

(defun new-idx (value space &optional aux)
  (fixup (make-idx value) space aux))

(defun code-idx (arm value space &optional aux)
  "Share a compact operand and its name fixup within its scope. AUX is
the owning function for a local or the enclosing targets, innermost first, for a
label."
  (if arm
      (let* ((pools (rs-index-pools *rs*))
             (scope (or aux space))
             (pool (or (gethash scope pools)
                       (setf (gethash scope pools) (make-hash-table)))))
        (or (gethash value pool)
            (setf (gethash value pool) (new-idx value space aux))))
      (new-idx value space aux)))

;;; Sources

(defun source-octets (source)
  "SOURCE as a fresh simple octet vector."
  (etypecase source
    ((vector (unsigned-byte 8))
     (let ((out (make-array (length source) :element-type '(unsigned-byte 8))))
       (replace out source)
       out))
    (stream
     (let ((out (make-sink))
           (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
       (loop for n = (read-sequence buffer source)
             do (loop for i below n do (vector-push-extend (aref buffer i) out))
             while (= n (length buffer)))
       (sink-octets out)))
    (pathname (coerce (read-octets source) '(simple-array (unsigned-byte 8) (*))))))

;;; Types and plain values

(defun in-val-type (cur)
  "A value type: a number type byte, an abstract heap type byte (the nullable
reference), or 0x63 / 0x64 and a heap type."
  (let* ((start (bin-cur-pos cur))
         (byte (peek-u8 cur)))
    (cond ((member byte '(#x63 #x64)) (in-ref-type cur))
          ((assoc byte *heap-type-bytes*) (in-ref-type cur))
          (t (let ((designator (cdr (assoc (in-u8 cur) *val-type-bytes*))))
               (unless designator (binary-error cur start "malformed value type"))
               (make-val-type designator))))))

(defun in-heap-type (cur)
  "A heap type, an s33: an abstract heap type (its byte as a negative number), or
a type index."
  (let* ((start (bin-cur-pos cur))
         (n (in-leb cur 33 t))
         (entry (and (minusp n) (find n *heap-type-bytes* :key (lambda (e) (- (car e) 128))))))
    (cond (entry (cdr entry))
          ((and (>= n 0) (<= n #xFFFFFFFF)) (new-idx n :type))
          (t (binary-error cur start "malformed heap type")))))

(defun in-ref-type (cur)
  "A reference type: an abstract heap type byte (nullable), or 0x63 (nullable) /
0x64 (non-null) and a heap type. 0x63 0x70 reads as funcref."
  (let* ((start (bin-cur-pos cur))
         (byte (in-u8 cur))
         (short (cdr (assoc byte *heap-type-bytes*))))
    (cond (short (make-instance 'ref-type :nullable t :heap-type short))
          ((member byte '(#x63 #x64))
           (make-instance 'ref-type :nullable (= byte #x63) :heap-type (in-heap-type cur)))
          (t (binary-error cur start "malformed reference type")))))

(defun in-limits (cur)
  "Limits: a flag of *LIMITS-FLAGS*, then u64 bounds for either address type
(WebAssembly 3.0); the validator checks the range (\"memory size\", \"table size\")."
  (let* ((start (bin-cur-pos cur))
         (row (rest (assoc (in-u8 cur) *limits-flags*))))
    (unless row (binary-error cur start "malformed limits flags"))
    (destructuring-bind (address-type has-max) row
      (let* ((minimum (in-u64 cur))
             (maximum (and has-max (in-u64 cur))))
        (make-instance 'limits :minimum minimum :maximum maximum
                               :address-type address-type)))))

(defun in-mutability (cur)
  (let* ((start (bin-cur-pos cur))
         (byte (in-u8 cur)))
    (case byte
      (0 nil)
      (1 t)
      (t (binary-error cur start "malformed mutability")))))

(defun in-vec (cur function)
  (loop repeat (in-u32 cur) collect (funcall function)))

(defun type-use-for (index)
  "A type use of type INDEX with the params and results of that type (none when
it is not a function type)."
  (let* ((types (rs-types *rs*))
         (def (and (< index (length types)) (aref types index)))
         (sig (and def (typep (type-def-type def) 'func-type) (type-def-type def))))
    (make-instance 'type-use
                   :index (new-idx index :type)
                   :params (and sig (mapcar (lambda (p) (cons nil (cdr p)))
                                            (func-type-params sig)))
                   :results (and sig (copy-list (func-type-results sig))))))

;;; Instructions

(defun in-block-type (cur)
  (let ((byte (peek-u8 cur))
        (start (bin-cur-pos cur)))
    (cond ((eql byte #x40)
           (in-u8 cur)
           (make-instance 'type-use))
          ((and byte (or (assoc byte *val-type-bytes*) (assoc byte *heap-type-bytes*)
                         (member byte '(#x63 #x64))))
           (make-instance 'type-use :results (list (in-val-type cur))))
          (t
           (let ((index (in-leb cur 33 t)))
             (when (minusp index) (binary-error cur start "malformed block type"))
             (type-use-for index))))))

(defun in-memory-size-idx (cur &optional arm)
  "The memory index of memory.size / memory.grow / memory.fill; the validator
checks it."
  (code-idx arm (in-u32 cur) :memory))

(defun in-memarg (cur &optional arm)
  "Flags (bit 6: a memory index follows; low bits: log2 alignment), the memory
index, then a u64 offset."
  (let* ((start (bin-cur-pos cur))
         (flags (in-u32 cur))
         (align (ldb (byte 6 0) flags)))
    (when (>= flags #x80)
      (binary-error cur start "malformed memop flags"))
    (let* ((memory (if (logbitp 6 flags) (in-u32 cur) 0))
           (offset (in-u64 cur)))
      (flet ((fresh ()
               (make-instance 'memarg :offset offset :align (ash 1 align)
                                      :memory (code-idx arm memory :memory))))
        ;; Compact operands are immutable. Share small offsets in memory 0
        ;; within this reader only. Bound the pool independently of file size.
        (if (and arm (zerop memory) (< offset 4096) (<= align 4))
            (let* ((pools (rs-index-pools *rs*))
                   (pool (or (gethash 'memarg pools)
                             (setf (gethash 'memarg pools) (make-hash-table))))
                   (key (logior (ash offset 3) align)))
              (or (gethash key pool)
                  (setf (gethash key pool) (fresh))))
            (fresh))))))

(defun label-idx (cur stack &optional arm)
  (let ((depth (in-u32 cur)))
    (code-idx arm depth :label stack)))

(defun note-data-count-use (start)
  (unless (rs-data-count-use *rs*)
    (setf (rs-data-count-use *rs*) start)))

(defun in-immediates (cur info stack func start &optional sub arm)
  (flet ((scalar (value) (if arm value (list value))))
    (ecase (op-info-imm info)
      (:none '())
      (:label (scalar (label-idx cur stack arm)))
      (:br-table (let ((labels (in-vec cur (lambda () (label-idx cur stack)))))
                   (append labels (list (label-idx cur stack)))))
      ((:func :type :tag :local :global :table :elem :data)
       (let ((space (op-info-imm info)))
         (when (eq space :data) (note-data-count-use start))
         (scalar (code-idx arm (in-u32 cur) space (and (eq space :local) func)))))
      (:call-indirect (let* ((use (type-use-for (in-u32 cur)))
                             (table (new-idx (in-u32 cur) :table)))
                        (list table use)))
      (:memarg (scalar (in-memarg cur arm)))
      (:memarg-lane (let ((memarg (in-memarg cur))) (list memarg (in-u8 cur))))
      (:v128 (scalar (in-fixed cur 16)))
      (:lane (scalar (in-u8 cur)))
      (:shuffle (list (loop repeat 16 collect (in-u8 cur))))
      (:heap-type (scalar (in-heap-type cur)))
      (:table-copy (let ((dst (new-idx (in-u32 cur) :table)))
                     (list dst (new-idx (in-u32 cur) :table))))
      (:table-init (let ((elem (new-idx (in-u32 cur) :elem)))
                     (list (new-idx (in-u32 cur) :table) elem)))
      (:memory (scalar (in-memory-size-idx cur arm)))
      (:memory-copy (let ((dst (new-idx (in-u32 cur) :memory)))
                      (list dst (new-idx (in-u32 cur) :memory))))
      (:memory-init (note-data-count-use start)
                    (let ((data (new-idx (in-u32 cur) :data)))
                      (list (new-idx (in-u32 cur) :memory) data)))
      (:type-field (let ((type (new-idx (in-u32 cur) :type)))
                     (list type (new-idx (in-u32 cur) :field type))))
      (:type-n (let ((type (new-idx (in-u32 cur) :type)))
                 (list type (in-u32 cur))))
      (:type-data (when func (note-data-count-use start)) ; a constant expression: no data count needed
                  (let ((type (new-idx (in-u32 cur) :type)))
                    (list type (new-idx (in-u32 cur) :data))))
      (:type-elem (let ((type (new-idx (in-u32 cur) :type)))
                    (list type (new-idx (in-u32 cur) :elem))))
      (:type-type (let ((dst (new-idx (in-u32 cur) :type)))
                    (list dst (new-idx (in-u32 cur) :type))))
      (:ref-type (list (make-instance 'ref-type :nullable (oddp sub) :heap-type (in-heap-type cur))))
      (:br-cast (let* ((at (bin-cur-pos cur))
                       (flags (in-u8 cur)))
                  (when (> flags 3) (binary-error cur at "malformed cast flags"))
                  (let* ((label (label-idx cur stack))
                         (h1 (in-heap-type cur))
                         (h2 (in-heap-type cur)))
                    (list label
                          (make-instance 'ref-type :nullable (logbitp 0 flags) :heap-type h1)
                          (make-instance 'ref-type :nullable (logbitp 1 flags) :heap-type h2)))))
      (:i32 (scalar (in-leb cur 32 t)))
      (:i64 (scalar (in-leb cur 64 t)))
      (:f32 (scalar (in-fixed cur 4)))
      (:f64 (scalar (in-fixed cur 8))))))

(defun in-instrs (cur stack func)
  "Instructions up to END or ELSE. Return the code, terminator and its offset."
  (let ((compact (and func (rs-compact *rs*)))
        (arm nil)
        (out '()))
    (loop for start = (bin-cur-pos cur)
          for byte = (in-u8 cur)
          do (case byte
               ((#x0B #x05)
                (return (values (or arm (nreverse out))
                                (if (= byte #x0B) :end :else) start)))
               (t (when (and compact (null arm)) (setf arm (make-code-arm)))
                  (let ((insn (in-instr cur byte start stack func arm)))
                    (unless arm (push insn out))))))))

(defun in-catch (cur stack)
  "A try_table catch clause; its label is a depth in STACK, the label context
outside the try_table."
  (let* ((at (bin-cur-pos cur))
         (byte (in-u8 cur)))
    (case byte
      ((0 1) (let ((tag (new-idx (in-u32 cur) :tag)))
               (list (if (= byte 0) :catch :catch_ref) tag (label-idx cur stack))))
      ((2 3) (list (if (= byte 2) :catch_all :catch_all_ref) (label-idx cur stack)))
      (t (binary-error cur at "malformed catch clause")))))

(defun in-instr (cur byte start stack func &optional arm)
  (let* ((sub nil)
         (info (cond ((= byte #xFC) (gethash (in-u32 cur) *op-by-fc*))
                     ((= byte #xFD) (gethash (in-u32 cur) *op-by-fd*))
                     ((= byte #xFB) (gethash (setf sub (in-u32 cur)) *op-by-fb*))
                     ((= byte #x1C) (find-op "select"))
                     (t (aref *op-by-byte* byte)))))
    (unless info (binary-error cur start "illegal opcode ~2,'0X" byte))
    (let ((op (op-info-keyword info))
          (kind (op-info-imm info)))
      (case kind
        ((:block :loop :if :try-table)
         (let* ((use (in-block-type cur))
                (try (eq kind :try-table))
                (bt (and (or (not try) (type-use-index use) (type-use-results use)) use))
                ;; Catches are relative to the enclosing stack.
                (args (when try (list (in-vec cur (lambda () (in-catch cur stack))))))
                (insn (if arm
                          (make-instance 'code-control :block-type bt :args args)
                          (make-instance 'instruction :op op :block-type bt :args args)))
                (inner (cons insn stack)))
           (push insn *labelled*)
           (when arm (arm-push arm op insn))
           (multiple-value-bind (body end at) (in-instrs cur inner func)
             (setf (slot-value insn 'body) body)
             (when (eq end :else)
               (unless (eq op :if) (binary-error cur at "else outside if"))
               (multiple-value-bind (else end2 at2) (in-instrs cur inner func)
                 (when (eq end2 :else) (binary-error cur at2 "else outside if"))
                 (setf (slot-value insn 'else) else))))
           insn))
        (t
         (let ((args (if (eq kind :select)
                         (when (= byte #x1C) (list (in-vec cur (lambda () (in-val-type cur)))))
                         (in-immediates cur info stack func start sub arm))))
           (if arm
               (arm-push arm op args)
               (make-instance 'instruction :op op :args args))))))))

(defun in-expr (cur &optional func)
  "An expression ending in END at its top level."
  (multiple-value-bind (instrs end at) (in-instrs cur (list :body) func)
    (when (eq end :else) (binary-error cur at "else outside if"))
    instrs))

;;; Sections

(defmacro with-bound ((cur end) &body body)
  "Run BODY with CUR bounded to END, then require it consumed exactly."
  (let ((old (gensym)) (e (gensym)))
    `(let ((,old (bin-cur-end ,cur))
           (,e ,end))
       (setf (bin-cur-end ,cur) ,e)
       (multiple-value-prog1 (progn ,@body)
         (unless (= (bin-cur-pos ,cur) ,e)
           (binary-error ,cur (bin-cur-pos ,cur) "section size mismatch"))
         (setf (bin-cur-end ,cur) ,old)))))

(defun read-field-type (cur)
  "A field type: storage (0x78 i8, 0x77 i16 or a value type), then mutability."
  (let ((storage (case (peek-u8 cur)
                   (#x78 (in-u8 cur) :i8)
                   (#x77 (in-u8 cur) :i16)
                   (t (in-val-type cur)))))
    (make-instance 'field-type :storage storage :mutable (in-mutability cur))))

(defun read-comp-type (cur)
  "A composite type: 0x60 func, 0x5F struct, 0x5E array."
  (let* ((start (bin-cur-pos cur))
         (byte (in-u8 cur)))
    (case byte
      (#x60 (let* ((params (in-vec cur (lambda () (cons nil (in-val-type cur)))))
                   (results (in-vec cur (lambda () (in-val-type cur)))))
              (make-instance 'func-type :params params :results results)))
      (#x5F (make-instance 'struct-type :fields (in-vec cur (lambda () (read-field-type cur)))))
      (#x5E (make-instance 'array-type :field (read-field-type cur)))
      (t (binary-error cur start "malformed function type")))))

(defun read-sub-type (cur)
  "A subtype: 0x50 (open) or 0x4F (final) and supertype indices, then a
composite type; a bare composite type is final with no supertypes."
  (let ((byte (peek-u8 cur))
        (final t)
        (supertypes '()))
    (when (member byte '(#x50 #x4F))
      (in-u8 cur)
      (setf final (= byte #x4F)
            supertypes (in-vec cur (lambda () (new-idx (in-u32 cur) :type)))))
    (let ((def (make-instance 'type-def :sig (read-comp-type cur)
                                        :final final :supertypes supertypes)))
      (vector-push-extend def (rs-types *rs*))
      def)))

(defun read-type-section (cur)
  "The type section's entries: a rec-group for each 0x4E group, else a type-def.
Every type-def is added to the flat type space."
  (in-vec cur (lambda ()
                (if (eql (peek-u8 cur) #x4E)
                    (progn (in-u8 cur)
                      (make-instance 'rec-group
                                     :types (in-vec cur (lambda () (read-sub-type cur)))))
                    (read-sub-type cur)))))

(defun read-tag-type (cur)
  "A tag type: attribute 0x00, then a type index."
  (let ((at (bin-cur-pos cur)))
    (unless (zerop (in-u8 cur)) (binary-error cur at "malformed tag attribute"))
    (make-instance 'tag :type-use (type-use-for (in-u32 cur)))))

(defun read-import (cur)
  (let* ((module (in-name cur))
         (name (in-name cur))
         (start (bin-cur-pos cur))
         (kind (cdr (assoc (in-u8 cur) *kind-bytes*))))
    (unless kind (binary-error cur start "malformed import kind"))
    (let ((desc (ecase kind
                  (:func (make-instance 'func :type-use (type-use-for (in-u32 cur))))
                  (:table (let ((ref-type (in-ref-type cur)))
                            (make-instance 'table :ref-type ref-type :limits (in-limits cur))))
                  (:memory (make-instance 'memory :limits (in-limits cur)))
                  (:global (let ((type (in-val-type cur)))
                             (make-instance 'global :val-type type
                                                    :mutable (in-mutability cur))))
                  (:tag (read-tag-type cur)))))
      (make-instance 'wasm-import :module module :name name :desc desc :kind kind))))

(defun ref-func-item (cur)
  (list (make-instance 'instruction :op :ref.func :args (list (new-idx (in-u32 cur) :func)))))

(defun in-elem-kind (cur)
  (let ((start (bin-cur-pos cur)))
    (unless (zerop (in-u8 cur)) (binary-error cur start "malformed element kind"))))

(defun read-elem (cur)
  (let* ((start (bin-cur-pos cur))
         (flags (in-u32 cur))
         (mode :active) table offset ref-type items)
    (when (> flags 7) (binary-error cur start "malformed elements segment kind"))
    (case flags
      ((0 4) (setf table (new-idx 0 :table) offset (in-expr cur)))
      ((2 6) (setf table (new-idx (in-u32 cur) :table) offset (in-expr cur)))
      ((1 5) (setf mode :passive))
      ((3 7) (setf mode :declarative)))
    (if (< flags 4)
        (progn (unless (= flags 0) (in-elem-kind cur))
               (setf ref-type (ref-func-type)        ; elemkind 0x00 is (ref func) in 3.0
                     items (in-vec cur (lambda () (ref-func-item cur)))))
        (setf ref-type (if (= flags 4) (make-val-type :funcref) (in-ref-type cur))
              items (in-vec cur (lambda () (in-expr cur)))))
    (make-instance 'element-segment :mode mode :table table :offset offset
                                    :ref-type ref-type :items items)))

(defun read-data (cur)
  (let* ((start (bin-cur-pos cur))
         (flags (in-u32 cur)))
    (multiple-value-bind (mode memory offset)
        (case flags
          (0 (values :active (new-idx 0 :memory) (in-expr cur)))
          (1 (values :passive nil nil))
          (2 (let ((memory (new-idx (in-u32 cur) :memory)))
               (values :active memory (in-expr cur))))
          (t (binary-error cur start "malformed data segment kind")))
      (make-instance 'data-segment :mode mode :memory memory :offset offset
                                   :bytes (in-octets cur (in-u32 cur))))))

(defun read-locals (cur)
  (let* ((total 0)
         (runs (in-vec cur (lambda ()
                             (let* ((at (bin-cur-pos cur))
                                    (n (in-u32 cur)))
                               (incf total n)
                               (when (> total #xFFFFFFFF)
                                 (binary-error cur at "too many locals"))
                               (cons n (in-val-type cur)))))))
    (loop for (n . type) in runs
          nconc (loop repeat n collect (cons nil type)))))

(defun read-code (cur funcs)
  "Fill the bodies of the defined FUNCS from the code section."
  (let ((count (in-u32 cur)))
    (unless (= count (length funcs))
      (binary-error cur (bin-cur-pos cur) "function and code section have inconsistent lengths"))
    (dolist (func funcs)
      (let* ((size (in-u32 cur))
             (end (+ (bin-cur-pos cur) size)))
        (when (> end (bin-cur-end cur))
          (binary-error cur (bin-cur-pos cur) "section size mismatch"))
        (with-bound (cur end)
          (let ((*labelled* '()))
            (setf (slot-value func 'locals) (read-locals cur)
                  (slot-value func 'body) (in-expr cur func))
            (setf (gethash func (rs-labelled *rs*)) (nreverse *labelled*))))))))

(defun read-table (cur)
  "A table of the table section: reftype limits, or 0x40 0x00 reftype limits
expr (a table with an init expression)."
  (let ((init-p (eql (peek-u8 cur) #x40)))
    (when init-p
      (in-u8 cur)
      (let ((at (bin-cur-pos cur)))
        (unless (zerop (in-u8 cur)) (binary-error cur at "malformed table"))))
    (let* ((ref-type (in-ref-type cur))
           (limits (in-limits cur)))
      (make-instance 'table :ref-type ref-type :limits limits
                            :init (and init-p (in-expr cur))))))

(defun read-section-fields (cur keyword)
  "Decode standard section KEYWORD; the fields it adds in field order."
  (ecase keyword
    (:type (read-type-section cur))
    (:import (setf (rs-imports *rs*) (in-vec cur (lambda () (read-import cur)))))
    (:func (setf (rs-funcs *rs*)
                 (in-vec cur (lambda ()
                               (make-instance 'func :type-use (type-use-for (in-u32 cur)))))))
    (:table (setf (rs-tables *rs*) (in-vec cur (lambda () (read-table cur)))))
    (:memory (setf (rs-memories *rs*)
                   (in-vec cur (lambda () (make-instance 'memory :limits (in-limits cur))))))
    (:tag (setf (rs-tags *rs*) (in-vec cur (lambda () (read-tag-type cur)))))
    (:global (setf (rs-globals *rs*)
                   (in-vec cur (lambda ()
                                 (let* ((type (in-val-type cur))
                                        (mutable (in-mutability cur)))
                                   (make-instance 'global :val-type type :mutable mutable
                                                          :init (in-expr cur)))))))
    (:export (setf (rs-exports *rs*)
                   (in-vec cur (lambda ()
                                 (let* ((name (in-name cur))
                                        (at (bin-cur-pos cur))
                                        (kind (cdr (assoc (in-u8 cur) *kind-bytes*))))
                                   (unless kind (binary-error cur at "malformed export kind"))
                                   (make-instance 'wasm-export :name name :kind kind
                                                               :index (new-idx (in-u32 cur) kind)))))))
    (:start (setf (rs-start *rs*) (make-instance 'start :func (new-idx (in-u32 cur) :func)))
     (list (rs-start *rs*)))
    (:elem (setf (rs-elems *rs*) (in-vec cur (lambda () (read-elem cur)))))
    (:datacount (setf (rs-data-count *rs*) (in-u32 cur))
     '())
    (:code (read-code cur (rs-funcs *rs*))
     '())
    (:data (setf (rs-datas *rs*) (in-vec cur (lambda () (read-data cur)))))))

(defun read-custom-section (cur end)
  (with-bound (cur end)
    (let* ((name (in-name cur))
           (content-start (bin-cur-pos cur))
           (bytes (in-octets cur (- end content-start))))
      (push (list :custom (make-instance 'custom-section :name name :bytes bytes)
                  content-start end)
            (rs-items *rs*)))))

(defun read-sections (cur)
  (let ((last-rank -1)
        (code-seen nil)
        (input-end (length (bin-cur-octets cur))))
    (loop until (at-end-p cur)
          do (let* ((start (bin-cur-pos cur))
                    (id (in-u8 cur))
                    (keyword (and (< id (length *section-ids*)) (aref *section-ids* id))))
               (unless keyword (binary-error cur start "malformed section id"))
               (let* ((size (in-u32 cur))
                      (end (+ (bin-cur-pos cur) size)))
                 (when (> end input-end)
                   (binary-error cur start "section size mismatch: unexpected end"))
                 (if (eq keyword :custom)
                     (read-custom-section cur end)
                     (let ((rank (position keyword *section-slots*)))
                       (unless (> rank last-rank)
                         (binary-error cur start "unexpected content after last section"))
                       (setf last-rank rank)
                       (when (eq keyword :code) (setf code-seen t))
                       (let ((fields (with-bound (cur end) (read-section-fields cur keyword))))
                         (push (list :section keyword fields) (rs-items *rs*))))))))
    (when (and (rs-funcs *rs*) (not code-seen))
      (binary-error cur input-end "function and code section have inconsistent lengths"))
    (let ((count (rs-data-count *rs*)))
      (when (and count (/= count (length (rs-datas *rs*))))
        (binary-error cur input-end "data count and data section have inconsistent lengths"))
      (when (and (null count) (rs-data-count-use *rs*))
        (binary-error cur (rs-data-count-use *rs*) "data count section required")))))

;;; Custom placement

(defun present-section-p (keyword fields)
  "True when the writer would write section KEYWORD of the module read."
  (case keyword
    (:start t)
    (:datacount (and (rs-data-count-use *rs*) t))
    (:code (and (rs-funcs *rs*) t))
    (t (and fields t))))

(defun assign-placements (items)
  "Set the placement of every custom of ITEMS (input order)."
  (let ((previous nil))
    (loop for (item . rest) on items
          do (ecase (first item)
               (:section (when (present-section-p (second item) (third item))
                           (setf previous (second item))))
               (:custom
                (let ((follows (some (lambda (later)
                                       (and (eq (first later) :section)
                                            (present-section-p (second later) (third later))))
                                     rest)))
                  (setf (slot-value (second item) 'placement)
                        (cond ((not follows) nil)
                              (previous (list :after previous))
                              (t (list :before :type))))))))))

;;; Index spaces of the module read

(defun space-vector (kind defined)
  (coerce (append (loop for i in (rs-imports *rs*)
                        when (eq (import-kind i) kind) collect (import-desc i))
                  defined)
          'vector))

(defun nth-or-nil (index vector)
  (and (< index (length vector)) (aref vector index)))

;;; The name section

(defun in-name-map (cur)
  (let ((last -1))
    (in-vec cur (lambda ()
                  (let* ((at (bin-cur-pos cur))
                         (index (in-u32 cur)))
                    (unless (> index last) (binary-error cur at "name map indices not increasing"))
                    (setf last index)
                    (cons index (in-name cur)))))))

(defun in-indirect-map (cur)
  (let ((last -1))
    (in-vec cur (lambda ()
                  (let* ((at (bin-cur-pos cur))
                         (index (in-u32 cur)))
                    (unless (> index last) (binary-error cur at "name map indices not increasing"))
                    (setf last index)
                    (cons index (in-name-map cur)))))))

(defun decode-name-section (cur end)
  "Subsection id -> decoded content, for the known subsections."
  (let ((table (make-hash-table))
        (last -1))
    (with-bound (cur end)
      (loop until (at-end-p cur)
            do (let* ((at (bin-cur-pos cur))
                      (id (in-u8 cur))
                      (size (in-u32 cur))
                      (sub-end (+ (bin-cur-pos cur) size)))
                 (when (> sub-end end)
                   (binary-error cur at "name subsection runs past the section"))
                 (cond ((member id '(0 1 2 3 4 5 6 7 8 9 10 11 12))
                        (unless (> id last)
                          (binary-error cur at "name subsection ~D out of order or repeated" id))
                        (setf last id)
                        (with-bound (cur sub-end)
                          (setf (gethash id table)
                                (case id
                                  (0 (in-name cur))
                                  ((2 3 10 12) (in-indirect-map cur))
                                  (t (in-name-map cur))))))
                       (t (setf (bin-cur-pos cur) sub-end))))))
    table))

(defun set-cell-names (cells map)
  (loop for (i . name) in (unique-names map)
        for cell = (nth i cells)
        when cell do (setf (car cell) name)))

(defun unique-names (map)
  "The name MAP ((index . name) ...) of one index space with every name different,
so printed text reads back: a name seen before becomes NAME.1, NAME.2, ..."
  (let ((names (make-hash-table :test 'equal))
        (next (make-hash-table :test 'equal)))
    (loop for (nil . name) in map
          do (incf (gethash name names 0)))
    (if (= (hash-table-count names) (length map))
        map
        (loop with seen = (make-hash-table :test 'equal)
              for (index . name) in map
              collect (cons index
                            (if (gethash name seen)
                                (loop for new = (format nil "~A.~D" name (incf (gethash name next 0)))
                                      unless (gethash new names)
                                        return (progn (setf (gethash new names) 1) new))
                                (progn (setf (gethash name seen) t) name)))))))

(defun apply-names (table)
  (let ((funcs (space-vector :func (rs-funcs *rs*)))
        (types (rs-types *rs*))
        (spaces (list (cons 5 (space-vector :table (rs-tables *rs*)))
                      (cons 6 (space-vector :memory (rs-memories *rs*)))
                      (cons 7 (space-vector :global (rs-globals *rs*)))
                      (cons 8 (coerce (rs-elems *rs*) 'vector))
                      (cons 9 (coerce (rs-datas *rs*) 'vector))
                      (cons 11 (space-vector :tag (rs-tags *rs*))))))
    (flet ((set-names (id vector)
             (loop for (index . name) in (unique-names (gethash id table))
                   for node = (nth-or-nil index vector)
                   when node do (setf (slot-value node 'name) name))))
      (setf (rs-module-name *rs*) (gethash 0 table))
      (set-names 1 funcs)
      (set-names 4 types)
      (loop for (id . vector) in spaces do (set-names id vector))
      (loop for (fi . map) in (gethash 2 table)
            for func = (nth-or-nil fi funcs)
            when func
              do (set-cell-names (append (type-use-params (func-type-use func))
                                         (func-locals func))
                                 map))
      (loop for (fi . map) in (gethash 3 table)
            for func = (nth-or-nil fi funcs)
            for blocks = (and func (coerce (gethash func (rs-labelled *rs*)) 'vector))
            when blocks
              do (loop for (li . name) in map
                       for insn = (nth-or-nil li blocks)
                       when insn do (setf (slot-value insn 'label) name)))
      (loop for (ti . map) in (gethash 12 table)
            for def = (nth-or-nil ti types)
            when (and def (typep (type-def-type def) 'func-type))
              do (set-cell-names (func-type-params (type-def-type def)) map))
      (loop for (ti . map) in (gethash 10 table)
            for def = (nth-or-nil ti types)
            when (and def (typep (type-def-type def) 'struct-type))
              do (loop with fields = (struct-type-fields (type-def-type def))
                       for (fi . name) in (unique-names map)
                       for field = (nth fi fields)
                       when field do (setf (slot-value field 'name) name))))))

(defun visible-label (targets depth)
  "The label of the DEPTH-th of TARGETS, or NIL when it has none or one nearer has
the same: a branch written with that name would go to the nearer one."
  (flet ((label (target)
           (typecase target
             (instruction (instruction-label target))
             (code-control (control-label target)))))
    (let ((name (label (nth depth targets))))
      (and name
           (loop repeat depth
                 for target in targets
                 never (equal name (label target)))
           name))))

(defun fill-idx-names ()
  (let ((funcs (space-vector :func (rs-funcs *rs*)))
        (spaces (list (cons :table (space-vector :table (rs-tables *rs*)))
                      (cons :memory (space-vector :memory (rs-memories *rs*)))
                      (cons :global (space-vector :global (rs-globals *rs*)))
                      (cons :elem (coerce (rs-elems *rs*) 'vector))
                      (cons :data (coerce (rs-datas *rs*) 'vector))
                      (cons :tag (space-vector :tag (rs-tags *rs*)))
                      (cons :type (rs-types *rs*)))))
    (loop for (idx space aux) in (rs-fixups *rs*)
          for value = (idx-value idx)
          do (setf (slot-value idx 'name)
                   (case space
                     (:func (let ((f (nth-or-nil value funcs))) (and f (func-name f))))
                     (:label (visible-label aux value))
                     (:field (let* ((types (rs-types *rs*))
                                    (n (idx-value aux))
                                    (def (and (integerp n) (nth-or-nil n types)))
                                    (comp (and def (type-def-type def)))
                                    (field (and (typep comp 'struct-type) (nth value (struct-type-fields comp)))))
                               (and field (field-type-name field))))
                     (:local (let ((cell (and aux (nth value (append (type-use-params (func-type-use aux))
                                                                     (func-locals aux))))))
                               (and cell (car cell))))
                     (t (let ((node (nth-or-nil value (cdr (assoc space spaces)))))
                          (and node (node-name node)))))))))

;;; The comments section

(defun preorder-targets (instrs)
  "A vector of the comment targets of code INSTRS in preorder: an instruction, or
(arm . position) in code arms, whose instructions are not materialized."
  (let ((targets (make-array 16 :adjustable t :fill-pointer 0)))
    (labels ((walk (code)
               (if (code-arm-p code)
                   (dotimes (p (code-length code))
                     (vector-push-extend (cons code p) targets)
                     (let ((payload (aref (code-arm-payloads code) p)))
                       (when (typep payload 'code-control)
                         (walk (control-body payload))
                         (walk (control-else payload)))))
                   (dolist (insn code)
                     (vector-push-extend insn targets)
                     (walk (instruction-body insn))
                     (walk (instruction-else insn))))))
      (walk instrs)
      targets)))

(defmacro memoized ((cache key) &body body)
  "The value of BODY, a vector, computed once per KEY of the EQ table CACHE."
  (let ((k (gensym "KEY")) (c (gensym "CACHE")))
    `(let ((,k ,key) (,c ,cache))
       (or (gethash ,k ,c)
           (setf (gethash ,k ,c) (progn ,@body))))))

(defun comment-section-nodes (section customs)
  "A vector of the nodes of SECTION in index order."
  (coerce (ecase section
            (:custom customs)
            (:type (rs-types *rs*))
            (:import (rs-imports *rs*))
            (:func (rs-funcs *rs*))
            (:table (rs-tables *rs*))
            (:memory (rs-memories *rs*))
            (:global (rs-globals *rs*))
            (:tag (rs-tags *rs*))
            (:export (rs-exports *rs*))
            (:start (and (rs-start *rs*) (list (rs-start *rs*))))
            (:elem (rs-elems *rs*))
            (:data (rs-datas *rs*)))
          'vector))

(defun comment-expr (cur section field cache)
  "The code the expr byte names for FIELD of SECTION, or :NONE."
  (let ((expr (in-u8 cur)))
    (case expr
      (0 (if (eq section :func) (func-code field) :none))
      (1 (if (eq section :global) (global-init field) :none))
      (2 (if (eq section :elem) (elem-offset field) :none))
      (3 (if (eq section :elem)
             (let ((k (in-u32 cur))
                   (items (memoized (cache field) (coerce (elem-items field) 'vector))))
               (if (< k (length items)) (aref items k) :none))
             :none))
      (4 (if (eq section :data) (data-offset field) :none))
      (5 (if (eq section :table) (table-init field) :none))
      (t :none))))

(defun comment-target (cur module customs cache)
  "The node a comment entry names; the same (EQ) one for each entry that names it.
CACHE holds the numbered nodes of the sections and expressions seen so far."
  (let ((at (bin-cur-pos cur))
        (tag (in-u8 cur)))
    (case tag
      (0 module)
      ((1 2)
       (let* ((section (car (rassoc (in-u8 cur) *comment-section-bytes*)))
              (index (progn (unless section (binary-error cur at "unknown section"))
                       (in-u32 cur)))
              (nodes (memoized (cache section) (comment-section-nodes section customs)))
              (field (nth-or-nil index nodes)))
         (unless field (binary-error cur at "comment target with no node"))
         (if (= tag 1)
             field
             (let ((instrs (comment-expr cur section field cache)))
               (when (eq instrs :none)
                 (binary-error cur at "expression does not belong to the section"))
               (or (nth-or-nil (in-u32 cur) (memoized (cache instrs) (preorder-targets instrs)))
                   (binary-error cur at "comment target with no node"))))))
      (t (binary-error cur at "unknown comment target")))))

(defun in-comment (cur)
  (let* ((at (bin-cur-pos cur))
         (kind (case (in-u8 cur) (0 :line) (1 :block))))
    (unless kind (binary-error cur at "unknown comment kind"))
    (make-comment kind (in-name cur))))

(defun decode-comments-section (cur end module customs)
  "((node slot comments) ...) of the comments section, every target resolved."
  (let ((cache (make-hash-table :test 'eq))
        (seen (make-hash-table :test 'eq)) ; node -> bit per slot
        (out '()))
    (with-bound (cur end)
      (let ((at (bin-cur-pos cur)))
        (unless (= 1 (in-u32 cur))
          (binary-error cur at "unknown comments section version")))
      (loop repeat (in-u32 cur)
            do (let* ((at (bin-cur-pos cur))
                      (node (comment-target cur module customs cache))
                      (slot (in-u8 cur))
                      (slots (gethash node seen 0)))
                 (unless (or (< slot 2)
                             (and (= slot 2)
                                  (eq :if (typecase node
                                            (instruction (instruction-op node))
                                            (cons (aref (code-arm-ops (car node)) (cdr node)))))))
                   (binary-error cur at "bad comment slot ~D" slot))
                 (when (logbitp slot slots)
                   (binary-error cur at "repeated comment target"))
                 (setf (gethash node seen) (logior slots (ash 1 slot)))
                 (push (list node slot (in-vec cur (lambda () (in-comment cur)))) out))))
    (nreverse out)))

(defun apply-comments (entries)
  (loop for (node slot comments) in entries
        do (if (consp node)
               (set-arm-comments (car node) (cdr node) slot comments)
               (setf (slot-value node (ecase slot
                                        (0 'comments)
                                        (1 'trailing-comments)
                                        (2 'else-trailing-comments)))
                     comments))))

;;; Entry points

(defun custom-item-named (name customs)
  (find name customs :key (lambda (item) (custom-name (second item))) :test #'string=))

(defun read-header (cur octets)
  (when (or (< (length octets) 4) (mismatch octets #(0 97 115 109) :end1 4))
    (binary-error cur 0 "magic header not detected"))
  (when (or (< (length octets) 8) (mismatch octets #(1 0 0 0) :start1 4 :end1 8))
    (binary-error cur 4 "unknown binary version"))
  (setf (bin-cur-pos cur) 8))

(defun decode-module (octets names comments compact)
  "READ-WASM of an octet vector."
  (let* ((cur (make-bin-cur octets 0 (length octets)))
         (*rs* (make-rstate :cur cur :compact compact))
         (*custom-section-name* nil))
    (read-header cur octets)
    (read-sections cur)
    (let* ((items (reverse (rs-items *rs*)))
           (customs (remove :section items :key #'first))
           (removed '()))
      (assign-placements items)
      (let ((item (and names (custom-item-named "name" customs))))
        (when item
          (restart-case
              (let ((table (let ((*custom-section-name* "name"))
                             (setf (bin-cur-pos cur) (third item))
                             (decode-name-section cur (fourth item)))))
                (apply-names table)
                (push (second item) removed))
            (skip-section ()
              :report "Keep the name section as a plain custom section."
              nil))))
      (fill-idx-names)
      (let ((item (and comments (custom-item-named "cl-stack.comments" customs)))
            (module (make-instance
                     'wasm-module
                     :name (rs-module-name *rs*)
                     :fields (loop for entry in items
                                   append (ecase (first entry)
                                            (:section (copy-list (third entry)))
                                            (:custom (unless (member (second entry) removed)
                                                       (list (second entry)))))))))
        (when item
          (restart-case
              (let ((entries (let ((*custom-section-name* "cl-stack.comments"))
                               (setf (bin-cur-pos cur) (third item))
                               (decode-comments-section
                                cur (fourth item) module
                                (loop for c in customs
                                      unless (eq c item) collect (second c))))))
                (apply-comments entries)
                (setf (slot-value module 'fields)
                      (remove (second item) (module-fields module))))
            (skip-section ()
              :report "Keep the comments section as a plain custom section."
              nil)))
        ;; Index names and sparse annotations are now final. Release
        ;; fixup roots before replacing the growing buffers one by one.
        (when compact
          (setf (rs-fixups *rs*) nil)
          (clrhash (rs-labelled *rs*))
          (clrhash (rs-index-pools *rs*))
          (dolist (func (rs-funcs *rs*))
            (setf (slot-value func 'body) (pack-code (slot-value func 'body)))))
        module))))

(defun read-wasm (source &key (names t) (comments t) compact)
  "Read SOURCE (an octet vector, a binary input stream read to its end, or a
pathname) as a WebAssembly (3.0) binary module. NAMES applies the name section,
COMMENTS the cl-stack.comments section; otherwise they stay custom-section fields.
A name that an index space has twice (Rust builds do) becomes NAME.1, NAME.2, ...
where it is repeated, so WRITE-WAT prints text that reads back. With COMPACT true,
decode function bodies directly into opaque code. Use FUNC-CODE to traverse them
or FUNC-BODY to request an instruction tree. Telemetry span wasm.read, without
the time to get the octets."
  (let ((octets (source-octets source)))
    (stack-telemetry:with-span ("wasm.read"
                                :kind :internal
                                :attributes (list "wasm.octets" (length octets)
                                                  "wasm.compact" (and compact t)))
      (decode-module octets names comments compact))))

(defun module-binary-form (module &key (names t) (comments t))
  "A fresh module: what MODULE reads back as after WRITE-WASM with the same NAMES
and COMMENTS. MODULE is not modified."
  (read-wasm (write-wasm module :names names :comments comments)
             :names names :comments comments))
