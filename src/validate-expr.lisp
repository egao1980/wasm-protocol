(in-package #:wasm-protocol)

;;; Validation, part 1: type matching, the context and the typer (operand and
;;; control stacks). The spec's validation algorithm (WebAssembly 2.0 and the 3.0
;;; slices so far, SIMD included), in the order of the reference interpreter
;;; (valid.ml).

;;; Type matching

;;; Closed type keys (3.0 slices 3 and 6). A heap-type index means type N of
;;; the module it sits in; its closed key is module-free and EQUAL-comparable,
;;; the same for iso-recursively equivalent types of any module:
;;;   key ::= :i32 | :i64 | :f32 | :f64 | :v128 | (:ref NULLABLE HEAP)
;;;   HEAP ::= abstract heap type keyword | TYPE | (:rec I) | :unknown
;;;   TYPE ::= (:type (SUB ...) I), the rec group's member keys and a position
;;;   SUB ::= (FINAL (HEAP ...) COMP), COMP (:func (KEY ...) (KEY ...)),
;;;           (:struct ((STORAGE MUT) ...)) or (:array (STORAGE MUT))
;;; A type refers to earlier types and its own group only, so a key is a finite
;;; tree; (:rec I) is a reference to member I of the group it sits in.
;;; Subtyping of defined types walks the declared supertypes by key.

(defvar *type-key-cache* nil
  "EQUAL hash table (types-vector . index) -> closed key while validating, or NIL.")

(declaim (ftype function type-space check-heap-type group-key sub-key comp-key))

(defun context-types (context)
  "The type space of type CONTEXT: a wasm-module, a vector of type-defs, or NIL."
  (etypecase context
    (null #())
    (vector context)
    (wasm-module (type-space (module-fields context)))))

(declaim (ftype function val-key))

(defun type-group-bounds (types n)
  "Values: the index of the first type of the rec group of type N of TYPES, and
the group's size. A type outside a written (rec ...) is a group of one."
  (let* ((def (aref types n))
         (group (and (typep def 'type-def) (type-def-group def)))
         (members (and group (rec-group-types group)))
         (pos (and members (position def members)))
         (start (and pos (- n pos))))
    (if (and start
             (>= start 0)
             (<= (+ start (length members)) (length types))
             (loop for m in members
                   for i from start
                   always (eq m (aref types i))))
        (values start (length members))
        (values n 1))))

(defun type-key (types n)
  "The closed key of type N of the vector TYPES, or :UNKNOWN: (:type GROUP-KEY
POSITION), equal for iso-recursively equivalent types of any module."
  (if (and (integerp n) (< -1 n (length types)))
      (let ((cache *type-key-cache*)
            (cell (cons types n)))
        (or (and cache (gethash cell cache))
            (let ((key (multiple-value-bind (start size) (type-group-bounds types n)
                         (list :type (group-key types start size) (- n start)))))
              (when cache (setf (gethash cell cache) key))
              key)))
      :unknown))

(defun group-key (types start size)
  "The closed key of the rec group of SIZE types from START in TYPES: a list of
its members' keys, a reference inside the group as (:rec I)."
  (let* ((cache *type-key-cache*)
         (cell (list* :group types start)))
    (or (and cache (gethash cell cache))
        (let ((key (loop for i from start below (+ start size)
                         collect (sub-key types (aref types i) start size))))
          (when cache (setf (gethash cell cache) key))
          key))))

(defun ref-key (idx types start size)
  "The key of type index IDX inside the group of SIZE types from START."
  (let ((m (idx-value idx)))
    (cond ((not (integerp m)) :unknown)
          ((and (<= start m) (< m (+ start size))) (list :rec (- m start)))
          ((< -1 m start) (type-key types m))
          (t :unknown))))

(defun sub-key (types def start size)
  (if (typep def 'type-def)
      (list (and (type-def-final def) t)
            (mapcar (lambda (s) (ref-key s types start size)) (type-def-supertypes def))
            (comp-key (type-def-type def) types start size))
      :unknown))

(defun comp-key (comp types start size)
  (flet ((vk (type) (val-key type types start size))
         (fk (field)
           (let ((storage (field-type-storage field)))
             (list (if (keywordp storage) storage (val-key storage types start size))
                   (and (field-type-mutable field) t)))))
    (typecase comp
      (func-type (list :func
                       (mapcar (lambda (p) (vk (cdr p))) (func-type-params comp))
                       (mapcar #'vk (func-type-results comp))))
      (struct-type (list :struct (mapcar #'fk (struct-type-fields comp))))
      (array-type (list :array (fk (array-type-field comp))))
      (t :unknown))))

(defun heap-key (heap types &optional start size)
  "The closed key of heap type HEAP in TYPES; START and SIZE bound the rec group
HEAP sits in, if any."
  (cond ((not (typep heap 'idx)) heap)
        (start (ref-key heap types start size))
        (t (type-key types (idx-value heap)))))

(defun val-key (type types &optional start size)
  "The closed key of value TYPE in TYPES."
  (etypecase type
    (num-type (num-type-kind type))
    (ref-type (list :ref (and (ref-type-nullable type) t)
                    (heap-key (ref-type-heap-type type) types start size)))))

(defparameter *abstract-supertypes*
  '((:none :i31 :struct :array :eq :any) (:i31 :eq :any) (:struct :eq :any)
    (:array :eq :any) (:eq :any) (:any)
    (:nofunc :func) (:func) (:noextern :extern) (:extern) (:noexn :exn) (:exn))
  "Abstract heap type -> the abstract heap types above it (the GC lattice).")

(defun abstract-subtype-p (a b)
  "Abstract heap type A is below or equal to B."
  (or (eq a b) (eq a :bot) (and (member b (cdr (assoc a *abstract-supertypes*))) t)))

(defun type-kind (types n)
  "The abstract heap type of type N of TYPES (:func, :struct or :array), or NIL."
  (when (and (integerp n) (< -1 n (length types)))
    (let ((def (aref types n)))
      (and (typep def 'type-def)
           (typecase (type-def-type def)
             (func-type :func)
             (struct-type :struct)
             (array-type :array))))))

(defun top-heap-type (heap types)
  "The top of the hierarchy of heap type HEAP (in TYPES): :any, :func, :extern
or :exn; NIL for an unknown type index."
  (let ((abstract (if (typep heap 'idx) (type-kind types (idx-value heap)) heap)))
    (case abstract
      ((:any :eq :i31 :struct :array :none) :any)
      ((:func :nofunc) :func)
      ((:extern :noextern) :extern)
      ((:exn :noexn) :exn)
      (t nil))))

(defun concrete-subtype-p (a a-types b b-types)
  "Type A of A-TYPES is a subtype of type B of B-TYPES: B is equivalent to A or
to one of A's declared supertypes, transitively."
  (let ((target (type-key b-types b)))
    (and (consp target)
         (loop with n = a
               while (and (integerp n) (< -1 n (length a-types)))
               do (when (equal (type-key a-types n) target) (return t))
                  (let* ((def (aref a-types n))
                         (super (and (typep def 'type-def)
                                     (first (type-def-supertypes def))))
                         (m (and super (idx-value super))))
                    (unless (and (integerp m) (< m n)) (return nil))
                    (setf n m))
               finally (return nil)))))

(defun heap-matches-p (actual actual-context expected expected-context)
  "Heap type ACTUAL (in ACTUAL-CONTEXT) is a subtype of EXPECTED (in
EXPECTED-CONTEXT)."
  (cond ((eq actual :bot) t)
        ((and (keywordp actual) (keywordp expected)) (abstract-subtype-p actual expected))
        ((keywordp actual)
         ;; below a type index: only the bottom of its hierarchy
         (let ((kind (type-kind (context-types expected-context) (idx-value expected))))
           (case kind
             (:func (eq actual :nofunc))
             ((:struct :array) (eq actual :none))
             (t nil))))
        ((keywordp expected)
         (let ((kind (type-kind (context-types actual-context) (idx-value actual))))
           (and kind (abstract-subtype-p kind expected))))
        ((and (eq actual-context expected-context)
              (eql (idx-value actual) (idx-value expected)))
         t)
        (t (let* ((actual-types (context-types actual-context))
                  (expected-types (if (eq actual-context expected-context)
                                      actual-types
                                      (context-types expected-context))))
             (concrete-subtype-p (idx-value actual) actual-types
                                 (idx-value expected) expected-types)))))

(defun ref-types-match-p (actual actual-context expected expected-context)
  (and (or (ref-type-nullable expected) (not (ref-type-nullable actual)))
       (heap-matches-p (ref-type-heap-type actual) actual-context
                       (ref-type-heap-type expected) expected-context)))

(defun val-type-matches-across-p (actual actual-context expected expected-context)
  "VAL-TYPE-MATCHES-P with a type context per side (two modules)."
  (typecase actual
    (num-type (and (typep expected 'num-type)
                   (eq (num-type-kind actual) (num-type-kind expected))))
    (ref-type (and (typep expected 'ref-type)
                   (ref-types-match-p actual actual-context expected expected-context)))))

(defun same-types-across-p (a a-context b b-context)
  "Lists A and B name the same types, each in its own type context."
  (and (= (length a) (length b))
       (every (lambda (x y)
                (and (val-type-matches-across-p x a-context y b-context)
                     (val-type-matches-across-p y b-context x a-context)))
              a b)))

(defun func-types-equivalent-across-p (a a-context b b-context)
  (and (same-types-across-p (car a) a-context (car b) b-context)
       (same-types-across-p (cdr a) a-context (cdr b) b-context)))

(defgeneric val-type-matches-p (actual expected &optional module)
  (:documentation "True when value type ACTUAL matches EXPECTED (a subtype check:
(ref $t) matches (ref func), non-null matches nullable, function types compared
structurally). EXPECTED may also be :any, :num or :ref (any value, number or
reference type). MODULE is the type context the heap-type indices of both refer
to: a wasm-module, a vector of its type definitions, or NIL. Types are fresh
objects: never compare them with EQ.")
  (:method (actual expected &optional module)
    (declare (ignore actual expected module))
    nil)
  (:method ((actual num-type) (expected num-type) &optional module)
    (declare (ignore module))
    (eq (num-type-kind actual) (num-type-kind expected)))
  (:method ((actual ref-type) (expected ref-type) &optional module)
    (ref-types-match-p actual module expected module))
  (:method ((actual val-type) (expected (eql :any)) &optional module)
    (declare (ignore module))
    t)
  (:method ((actual num-type) (expected (eql :num)) &optional module)
    (declare (ignore module))
    t)
  (:method ((actual ref-type) (expected (eql :ref)) &optional module)
    (declare (ignore module))
    t))

(defun val-types-match-p (actuals expecteds &optional module)
  "ACTUALS match EXPECTEDS pointwise."
  (and (= (length actuals) (length expecteds))
       (every (lambda (a e) (val-type-matches-p a e module)) actuals expecteds)))

(defun same-types-p (a b &optional module)
  "Lists A and B name the same types (matching both ways)."
  (and (val-types-match-p a b module) (val-types-match-p b a module)))

(defun func-types-equivalent-p (a b &optional module)
  "Function types A and B, each (PARAMS . RESULTS), are equivalent (2.0: the same
params and results)."
  (and (same-types-p (car a) (car b) module)
       (same-types-p (cdr a) (cdr b) module)))

(defvar *designator-types*
  (let ((table (make-hash-table :test 'eq)))
    (dolist (designator '(:i32 :i64 :f32 :f64 :v128 :funcref :externref :exnref) table)
      (setf (gethash designator table) (make-val-type designator))))
  "One shared, never modified val-type per designator, made at load time.")

(defun designator-type (designator)
  (or (gethash designator *designator-types*)
      (error "No value type designator ~S" designator)))

(defun heap-ref-type (heap-type)
  "The nullable reference type of HEAP-TYPE (an abstract heap type keyword or a
type index)."
  (case heap-type
    (:func (designator-type :funcref))
    (:extern (designator-type :externref))
    (:exn (designator-type :exnref))
    (t (make-instance 'ref-type :nullable t :heap-type heap-type))))

(defvar *bottom-ref* (make-instance 'ref-type :nullable nil :heap-type :bot)
  "The validator's (ref bot): a non-null reference of unknown heap type, below
every reference type (an operand of unreachable code). Never modified.")

(defun non-null-type (type)
  "The non-null reference type of reference TYPE; the bottom one for %BOTTOM."
  (if (typep type 'ref-type)
      (make-instance 'ref-type :nullable nil :heap-type (ref-type-heap-type type))
      *bottom-ref*))

(defun defaultable-p (type)
  "TYPE has a default value: a number type or a nullable reference type."
  (or (not (typep type 'ref-type)) (ref-type-nullable type)))

;;; Context: built per call from a field list, nothing kept on nodes

(defparameter *space-classes*
  '((:type . type-def) (:func . func) (:table . table) (:memory . memory)
    (:global . global) (:tag . tag) (:elem . element-segment) (:data . data-segment))
  "Index space keyword -> the class of its defining fields.")

(defparameter *space-words*
  '((:type . "type") (:func . "function") (:table . "table") (:memory . "memory")
    (:global . "global") (:tag . "tag") (:elem . "elem segment") (:data . "data segment")
    (:local . "local") (:label . "label")))

(defstruct (frame (:constructor make-frame (kind start end height prefix)))
  "A control frame: KIND (:func :block :loop :if :else), START and END types (END
:unknown for a bare sequence typed without results), HEIGHT of the operand stack
at entry, PREFIX the path to this frame's instruction list, POS the index of the
instruction being checked, UNREACHABLE after an unconditional branch, INITS the
set local indices at entry (restored when the frame ends)."
  kind start end height prefix (pos 0) (unreachable nil) (inits nil))

(defstruct (vctx (:constructor %make-vctx))
  "The validation context. SPACES: index space keyword -> vector of declaration
nodes, imports first. IMPORTED: index space keyword -> number of imports. USES:
type use -> its type index. REFS: declared function references. GLOBAL-LIMIT:
number of globals visible, NIL for all. CONST: checking a constant expression.
The rest is the state of the expression being checked; INITS: indices of the
non-defaultable locals set so far, PARAM-COUNT: the locals that are params
(always set)."
  module fields spaces imported uses refs exports global-limit const field
  locals return stack (depth 0) frames params inferring (inits '()) (param-count 0))

(defun ctx-space (ctx kind)
  (or (gethash kind (vctx-spaces ctx)) #()))

(defun ctx-types (ctx)
  "The type space of CTX: the type context of its heap-type indices."
  (ctx-space ctx :type))

(defun build-spaces (fields)
  "Values: index space keyword -> simple-vector of declarations (imports first),
and index space keyword -> number of imports."
  (let ((spaces (make-hash-table :test 'eq))
        (imported (make-hash-table :test 'eq)))
    (loop for (kind . class) in *space-classes*
          do (let ((imports (loop for f in fields
                                  when (and (typep f 'wasm-import) (eq (import-kind f) kind))
                                    collect (import-desc f)))
                   (defs (remove-if-not (lambda (f) (typep f class)) fields)))
               (setf (gethash kind imported) (length imports)
                     (gethash kind spaces) (coerce (append imports defs) 'simple-vector))))
    (values spaces imported)))

(defun walk-ref-funcs (function instrs)
  (dolist (insn instrs)
    (when (eq (instruction-op insn) :ref.func)
      (funcall function (first (instruction-args insn))))
    (walk-ref-funcs function (instruction-body insn))
    (walk-ref-funcs function (instruction-else insn))))

(defun declared-refs (fields)
  "C.refs: function indices in global inits, elem and data segments and exports
(not function bodies, not start)."
  (let ((refs (make-hash-table :test 'eql)))
    (flet ((note (idx) (when idx (setf (gethash (idx-value idx) refs) t))))
      (dolist (field fields)
        (typecase field
          (global (walk-ref-funcs #'note (global-init field)))
          (table (walk-ref-funcs #'note (table-init field)))
          (element-segment
           (walk-ref-funcs #'note (elem-offset field))
           (dolist (item (elem-items field)) (walk-ref-funcs #'note item)))
          (data-segment (walk-ref-funcs #'note (data-offset field)))
          (wasm-export (when (eq (export-kind field) :func) (note (export-index field)))))))
    refs))

(defun type-space (fields)
  "The type index space of FIELDS: the type definitions (rec groups flattened),
then the implicit types the text format adds for inline type uses that match
none (ASSIGN-TYPES, the binary writer's numbering), as fresh type-defs owned by
the context. Second value: type use -> its index in that space."
  (let ((defs (type-defs-of fields)))
    (multiple-value-bind (entries uses) (assign-types fields)
      (values
       (coerce (append defs
                       (mapcar (lambda (entry)
                                 (make-instance 'type-def
                                                :sig (make-instance 'func-type
                                                                    :params (mapcar (lambda (p) (cons nil p))
                                                                                    (car entry))
                                                                    :results (cdr entry))))
                               (nthcdr (length defs) entries)))
               'simple-vector)
       uses))))

(defun make-context (fields module)
  "A context for FIELDS (in index order); MODULE is passed to type matching."
  (multiple-value-bind (spaces imported) (build-spaces fields)
    (multiple-value-bind (types uses) (type-space fields)
      (setf (gethash :type spaces) types)
      (%make-vctx :module module :fields fields :spaces spaces :imported imported
                  :uses uses
                  :refs (declared-refs fields)
                  :exports (coerce (remove-if-not (lambda (f) (typep f 'wasm-export)) fields)
                                   'simple-vector)))))

;;; Conditions

(defun field-space (field)
  (car (find-if (lambda (entry) (typep field (cdr entry))) *space-classes*)))

(defun field-index (ctx field)
  "An idx naming FIELD in its index space, or NIL."
  (flet ((in-space (kind node)
           (let ((n (position node (ctx-space ctx kind))))
             (and n (make-idx n :name (node-name node))))))
    (typecase field
      (null nil)
      (wasm-export (let ((n (position field (vctx-exports ctx))))
                     (and n (make-idx n))))
      (wasm-import (in-space (import-kind field) (import-desc field)))
      (t (let ((kind (field-space field)))
           (and kind (in-space kind field)))))))

(defun current-path (ctx)
  (let ((frame (first (vctx-frames ctx))))
    (and frame (append (frame-prefix frame) (list (frame-pos frame))))))

(defun invalid (ctx message insn &key expected actual)
  "Signal WASM-VALIDATION-ERROR with MESSAGE at instruction INSN (or NIL) of the
field and position CTX is at."
  (error 'wasm-validation-error
         :message message
         :field (vctx-field ctx)
         :index (field-index ctx (vctx-field ctx))
         :instruction insn
         :path (current-path ctx)
         :expected expected
         :actual (remove '%bottom actual)))

(defun unknown (ctx kind n insn)
  (invalid ctx (format nil "unknown ~A ~D" (cdr (assoc kind *space-words*)) n) insn))

;;; Lookups

(defun idx-number (idx)
  (if (typep idx 'idx) (idx-value idx) idx))

(defun ctx-ref (ctx kind idx insn)
  "The declaration IDX names in index space KIND, or an \"unknown\" error."
  (let* ((n (idx-number (or idx 0)))
         (space (ctx-space ctx kind))
         (limit (if (and (eq kind :global) (vctx-global-limit ctx))
                    (vctx-global-limit ctx)
                    (length space))))
    (if (and (integerp n) (< -1 n limit))
        (svref space n)
        (unknown ctx kind n insn))))

(defun def-sig (func-type)
  (cons (mapcar #'cdr (func-type-params func-type)) (func-type-results func-type)))

(defun type-use-sig (ctx use insn)
  "The function type (PARAMS . RESULTS) of type use USE: its type definition when
it has an index, else its inline params and results."
  (cond ((null use) (cons nil nil))
        ((type-use-index use)
         (let ((comp (type-def-type (ctx-ref ctx :type (type-use-index use) insn))))
           (unless (typep comp 'func-type)
             (invalid ctx "type mismatch" insn))
           (def-sig comp)))
        (t (cons (mapcar #'cdr (type-use-params use)) (type-use-results use)))))

(defun func-sig (ctx func insn)
  (type-use-sig ctx (func-type-use func) insn))

(defun address-type (limits)
  (designator-type (limits-address-type limits)))

(defun local-type (ctx idx insn)
  (let ((n (idx-number idx))
        (locals (vctx-locals ctx)))
    (if (and (integerp n) (< -1 n (length locals)))
        (svref locals n)
        (unknown ctx :local n insn))))

;;; Operand and control stacks

(defun top-frame (ctx)
  (first (vctx-frames ctx)))

(defun frame-count (ctx frame)
  (- (vctx-depth ctx) (frame-height frame)))

(defun frame-values (ctx frame)
  "The operands of FRAME, bottom first (the bottom type included)."
  (reverse (subseq (vctx-stack ctx) 0 (frame-count ctx frame))))

(defun push-types (ctx types)
  (dolist (type types)
    (push type (vctx-stack ctx))
    (incf (vctx-depth ctx))))

(defun push-frame (ctx kind start end prefix)
  (let ((frame (make-frame kind start end (vctx-depth ctx) prefix)))
    (setf (frame-inits frame) (vctx-inits ctx))
    (push frame (vctx-frames ctx)))
  (push-types ctx start))

(defun drop-to-height (ctx frame)
  (setf (vctx-stack ctx) (nthcdr (frame-count ctx frame) (vctx-stack ctx))
        (vctx-depth ctx) (frame-height frame)))

(defun pop-frame (ctx)
  (let ((frame (pop (vctx-frames ctx))))
    (setf (vctx-inits ctx) (frame-inits frame))
    (drop-to-height ctx frame)))

(defun set-unreachable (ctx)
  (let ((frame (top-frame ctx)))
    (drop-to-height ctx frame)
    (setf (frame-unreachable frame) t)))

(defun fits-p (ctx actual expected)
  (or (eq actual '%bottom)
      (val-type-matches-p actual expected (ctx-types ctx))))

(defun inferring-p (ctx frame)
  "FRAME takes missing operands as params: the outermost frame of a bare
sequence, while reachable."
  (and (vctx-inferring ctx)
       (null (rest (vctx-frames ctx)))
       (not (frame-unreachable frame))))

(defun pop-operands (ctx expected insn)
  "Pop operands of types EXPECTED (bottom first; val-types, or :any :num :ref)
from the current frame for INSN. Values: the popped types, bottom first; the
bottom type for an operand a polymorphic frame does not hold; in a bare
sequence, a missing operand of a known type becomes a param."
  (let* ((frame (top-frame ctx))
         (n (length expected))
         (avail (min n (frame-count ctx frame)))
         (missing (- n avail))
         (taken (reverse (subseq (vctx-stack ctx) 0 avail))))
    (unless (every (lambda (a e) (fits-p ctx a e)) taken (nthcdr missing expected))
      (invalid ctx "type mismatch" insn :expected expected :actual taken))
    (when (plusp missing)
      (cond ((frame-unreachable frame))
            ((inferring-p ctx frame)
             (let ((need (subseq expected 0 missing)))
               (when (some #'keywordp need)
                 (invalid ctx "type of operand unknown" insn :expected expected :actual taken))
               (setf (vctx-params ctx) (append need (vctx-params ctx)))))
            (t (invalid ctx "type mismatch" insn :expected expected :actual taken))))
    (setf (vctx-stack ctx) (nthcdr avail (vctx-stack ctx)))
    (decf (vctx-depth ctx) avail)
    (if (zerop missing)
        taken
        (append (if (frame-unreachable frame)
                    (make-list missing :initial-element '%bottom)
                    (subseq expected 0 missing))
                taken))))

(defun check-frame-end (ctx)
  "The operands of the current frame are exactly its end types."
  (let* ((frame (top-frame ctx))
         (end (frame-end frame)))
    (unless (eq end :unknown)
      (when (> (frame-count ctx frame) (length end))
        (invalid ctx "type mismatch" nil :expected end :actual (frame-values ctx frame)))
      (pop-operands ctx end nil))))

(defun label-types (ctx idx insn)
  (let* ((n (idx-number idx))
         (frame (and (integerp n) (< -1 n (length (vctx-frames ctx)))
                     (nth n (vctx-frames ctx)))))
    (unless frame (unknown ctx :label n insn))
    (let ((types (if (eq (frame-kind frame) :loop) (frame-start frame) (frame-end frame))))
      (when (eq types :unknown)
        (invalid ctx "unknown result type" insn))
      types)))

;;; Instructions

(defvar *instruction-checkers* (make-hash-table :test 'eq)
  "Op keyword -> function (CTX INSN) for instructions typed in code: control,
variables, references, calls, tables, select. Fixed signatures are rows in the
op table (ops.lisp).")

(defun set-checker (ops function)
  (dolist (op (if (listp ops) ops (list ops)))
    (setf (gethash op *instruction-checkers*) function)))

(defun copy-length-type (dst src)
  "The length type of a copy between address types DST and SRC: i64 only when
both are i64."
  (if (and (eq dst (designator-type :i64)) (eq src (designator-type :i64)))
      dst
      (designator-type :i32)))

(defun row-types (designators addr &optional (src addr))
  "Types of row DESIGNATORS: :addr is ADDR, :src-addr SRC, :copy-length the
length type of a copy from SRC to ADDR."
  (mapcar (lambda (d)
            (case d
              (:addr addr)
              (:src-addr src)
              (:copy-length (copy-length-type addr src))
              (t (designator-type d))))
          designators))

(defun check-row-immediates (ctx insn info)
  "Look up the immediates of an instruction typed by its row, by immediate kind.
Values: the address type of its (destination) memory, or NIL, and that of its
source memory."
  (let ((args (instruction-args insn)))
    (flet ((memory-addr (idx)
             (address-type (memory-limits (ctx-ref ctx :memory idx insn))))
           (check-lane (lane limit)
             (unless (< lane limit)
               (invalid ctx "invalid lane index" insn))))
      (flet ((check-memarg (memarg)
               (let ((addr (memory-addr (memarg-memory memarg))))
                 (when (> (memarg-align memarg) (op-info-align info))
                   (invalid ctx "alignment must not be larger than natural" insn))
                 (when (and (eq addr (designator-type :i32))
                            (> (memarg-offset memarg) #xFFFFFFFF))
                   (invalid ctx "offset out of range" insn))
                 addr)))
        (case (op-info-imm info)
          (:memarg (check-memarg (first args)))
          (:memarg-lane (prog1 (check-memarg (first args))
                          (check-lane (second args) (op-lane-count info))))
          (:lane (check-lane (first args) (op-lane-count info)) nil)
          (:shuffle (dolist (lane (first args)) (check-lane lane 32)) nil)
          (:memory (memory-addr (first args)))
          (:memory-copy (let ((dst (memory-addr (first args))))
                          (values dst (memory-addr (second args)))))
          (:memory-init (prog1 (memory-addr (first args)) (ctx-ref ctx :data (second args) insn)))
          (:data (ctx-ref ctx :data (first args) insn) nil)
          (t nil))))))

(defun check-instruction (ctx insn)
  (let* ((op (instruction-op insn))
         (info (op-info-of op))
         (sig (and info (op-info-sig info))))
    (if sig
        (multiple-value-bind (addr src) (check-row-immediates ctx insn info)
          (let ((src (or src addr)))
            (pop-operands ctx (row-types (first sig) addr src) insn)
            (push-types ctx (row-types (second sig) addr src))))
        (let ((checker (gethash op *instruction-checkers*)))
          (if checker
              (funcall checker ctx insn)
              (invalid ctx (format nil "unknown operator ~A" (op-name op)) insn))))))

(defun check-sequence (ctx instrs)
  (let ((frame (top-frame ctx)))
    (loop for insn in instrs
          for i from 0
          do (setf (frame-pos frame) i)
             (check-instruction ctx insn))
    (setf (frame-pos frame) (length instrs))))

(defun check-block (ctx kind sig body prefix)
  (push-frame ctx kind (car sig) (cdr sig) prefix)
  (check-sequence ctx body)
  (check-frame-end ctx)
  (pop-frame ctx))

(defun here (ctx)
  "The path prefix of a block at the current position."
  (current-path ctx))

(defun i32-type () (designator-type :i32))

(set-checker :unreachable (lambda (ctx insn) (declare (ignore insn)) (set-unreachable ctx)))

(set-checker '(:block :loop)
             (lambda (ctx insn)
               (let ((sig (type-use-sig ctx (instruction-block-type insn) insn))
                     (prefix (here ctx)))
                 (pop-operands ctx (car sig) insn)
                 (check-block ctx (instruction-op insn) sig (instruction-body insn) prefix)
                 (push-types ctx (cdr sig)))))

(set-checker :if
             (lambda (ctx insn)
               (let ((sig (type-use-sig ctx (instruction-block-type insn) insn))
                     (prefix (here ctx)))
                 (pop-operands ctx (append (car sig) (list (i32-type))) insn)
                 (check-block ctx :if sig (instruction-body insn) prefix)
                 (check-block ctx :else sig (instruction-else insn) (append prefix '(:else)))
                 (push-types ctx (cdr sig)))))

(set-checker :br
             (lambda (ctx insn)
               (pop-operands ctx (label-types ctx (first (instruction-args insn)) insn) insn)
               (set-unreachable ctx)))

(set-checker :br_if
             (lambda (ctx insn)
               (let ((types (label-types ctx (first (instruction-args insn)) insn)))
                 (pop-operands ctx (append types (list (i32-type))) insn)
                 (push-types ctx types))))

(set-checker :br_table
             (lambda (ctx insn)
               (let* ((labels (instruction-args insn))
                      (default (label-types ctx (car (last labels)) insn))
                      (others (mapcar (lambda (label) (label-types ctx label insn))
                                      (butlast labels))))
                 (pop-operands ctx (list (i32-type)) insn)
                 (dolist (types others)
                   (unless (= (length types) (length default))
                     (invalid ctx "type mismatch" insn :expected default :actual types))
                   (push-types ctx (pop-operands ctx types insn)))
                 (pop-operands ctx default insn)
                 (set-unreachable ctx))))

(set-checker :return
             (lambda (ctx insn)
               (let ((results (vctx-return ctx)))
                 (when (eq results :unknown)
                   (invalid ctx "unknown result type" insn))
                 (pop-operands ctx results insn)
                 (set-unreachable ctx))))

(set-checker :call
             (lambda (ctx insn)
               (let ((sig (func-sig ctx (ctx-ref ctx :func (first (instruction-args insn)) insn)
                                    insn)))
                 (pop-operands ctx (car sig) insn)
                 (push-types ctx (cdr sig)))))

(set-checker :call_indirect
             (lambda (ctx insn)
               (destructuring-bind (table-idx use) (instruction-args insn)
                 (let* ((table (ctx-ref ctx :table table-idx insn))
                        (sig (type-use-sig ctx use insn)))
                   (unless (val-type-matches-p (table-ref-type table) (designator-type :funcref)
                                               (ctx-types ctx))
                     (invalid ctx "type mismatch" insn
                              :expected (list (designator-type :funcref))
                              :actual (list (table-ref-type table))))
                   (pop-operands ctx (append (car sig) (list (address-type (table-limits table))))
                                 insn)
                   (push-types ctx (cdr sig))))))

(defun check-tail-call (ctx insn sig)
  "A tail call of signature SIG ((params) . (results)): the callee's results
match the function's, its params are popped, the rest is unreachable."
  (let ((results (vctx-return ctx)))
    (when (eq results :unknown)
      (invalid ctx "unknown result type" insn))
    (unless (val-types-match-p (cdr sig) results (ctx-types ctx))
      (invalid ctx "type mismatch" insn :expected results :actual (cdr sig)))
    (pop-operands ctx (car sig) insn)
    (set-unreachable ctx)))

(set-checker :return_call
             (lambda (ctx insn)
               (check-tail-call ctx insn
                                (func-sig ctx (ctx-ref ctx :func (first (instruction-args insn)) insn)
                                          insn))))

(set-checker :return_call_indirect
             (lambda (ctx insn)
               (destructuring-bind (table-idx use) (instruction-args insn)
                 (let* ((table (ctx-ref ctx :table table-idx insn))
                        (sig (type-use-sig ctx use insn)))
                   (unless (val-type-matches-p (table-ref-type table) (designator-type :funcref)
                                               (ctx-types ctx))
                     (invalid ctx "type mismatch" insn
                              :expected (list (designator-type :funcref))
                              :actual (list (table-ref-type table))))
                   (pop-operands ctx (list (address-type (table-limits table))) insn)
                   (check-tail-call ctx insn sig)))))

(set-checker :ref.null
             (lambda (ctx insn)
               (push-types ctx (list (heap-ref-type (first (instruction-args insn)))))))

(set-checker :ref.is_null
             (lambda (ctx insn)
               (pop-operands ctx '(:ref) insn)
               (push-types ctx (list (i32-type)))))

(defun func-type-index (ctx func insn)
  "The index in the type space of FUNC's type: its (type x), else the index the
binary writer gives its inline type use."
  (let ((use (func-type-use func)))
    (cond ((and use (type-use-index use)) (idx-number (type-use-index use)))
          ((and use (vctx-uses ctx) (gethash use (vctx-uses ctx))))
          (t (invalid ctx "unknown type" insn)))))

(set-checker :ref.func
             (lambda (ctx insn)
               (let* ((idx (first (instruction-args insn)))
                      (func (ctx-ref ctx :func idx insn)))
                 (unless (gethash (idx-number idx) (vctx-refs ctx))
                   (invalid ctx "undeclared function reference" insn))
                 (push-types ctx (list (make-instance 'ref-type
                                                      :nullable nil
                                                      :heap-type (make-idx (func-type-index ctx func insn))))))))

(set-checker :ref.as_non_null
             (lambda (ctx insn)
               (let ((type (first (pop-operands ctx '(:ref) insn))))
                 (push-types ctx (list (non-null-type type))))))

(set-checker :br_on_null
             (lambda (ctx insn)
               (let* ((type (first (pop-operands ctx '(:ref) insn)))
                      (types (label-types ctx (first (instruction-args insn)) insn)))
                 (pop-operands ctx types insn)
                 (push-types ctx types)
                 (push-types ctx (list (non-null-type type))))))

(set-checker :br_on_non_null
             (lambda (ctx insn)
               (let* ((type (first (pop-operands ctx '(:ref) insn)))
                      (types (label-types ctx (first (instruction-args insn)) insn))
                      (last (car (last types)))
                      (rest (butlast types)))
                 (unless (and (typep last 'ref-type)
                              (fits-p ctx (non-null-type type) last))
                   (invalid ctx "type mismatch" insn :expected types
                                                     :actual (list (non-null-type type))))
                 (pop-operands ctx rest insn)
                 (push-types ctx rest))))

(defun ref-type-to (ctx idx insn)
  "Values: the nullable (ref null IDX) and the function type IDX names."
  (let ((comp (type-def-type (ctx-ref ctx :type idx insn))))
    (unless (typep comp 'func-type)
      (invalid ctx "type mismatch" insn))
    (values (make-instance 'ref-type :nullable t :heap-type (make-idx (idx-number idx)))
            (def-sig comp))))

(set-checker :call_ref
             (lambda (ctx insn)
               (multiple-value-bind (ref sig) (ref-type-to ctx (first (instruction-args insn)) insn)
                 (pop-operands ctx (append (car sig) (list ref)) insn)
                 (push-types ctx (cdr sig)))))

(set-checker :return_call_ref
             (lambda (ctx insn)
               (multiple-value-bind (ref sig) (ref-type-to ctx (first (instruction-args insn)) insn)
                 (pop-operands ctx (list ref) insn)
                 (check-tail-call ctx insn sig))))

;;; Exceptions (3.0 slice 4)

(defvar *exn-ref* (make-instance 'ref-type :nullable nil :heap-type :exn)
  "(ref exn): what catch_ref and catch_all_ref deliver. Never modified.")

(defun tag-params (ctx idx insn)
  "The param types of the tag IDX names, or an \"unknown tag\" error."
  (car (type-use-sig ctx (tag-type-use (ctx-ref ctx :tag idx insn)) insn)))

(set-checker :throw
             (lambda (ctx insn)
               (pop-operands ctx (tag-params ctx (first (instruction-args insn)) insn) insn)
               (set-unreachable ctx)))

(set-checker :throw_ref
             (lambda (ctx insn)
               (pop-operands ctx (list (designator-type :exnref)) insn)
               (set-unreachable ctx)))

(defun check-catch (ctx clause insn)
  "Catch CLAUSE of try_table INSN: the values it delivers match its label's
types. Checked in the label context outside the try_table."
  (let* ((kind (first clause))
         (provided (append (and (member kind '(:catch :catch_ref))
                                (tag-params ctx (second clause) insn))
                           (and (member kind '(:catch_ref :catch_all_ref))
                                (list *exn-ref*))))
         (expected (label-types ctx (car (last clause)) insn)))
    (unless (val-types-match-p provided expected (ctx-types ctx))
      (invalid ctx "type mismatch" insn :expected expected :actual provided))))

(set-checker :try_table
             (lambda (ctx insn)
               (let ((sig (type-use-sig ctx (instruction-block-type insn) insn))
                     (prefix (here ctx)))
                 (dolist (clause (first (instruction-args insn)))
                   (check-catch ctx clause insn))
                 (pop-operands ctx (car sig) insn)
                 (check-block ctx :block sig (instruction-body insn) prefix)
                 (push-types ctx (cdr sig)))))

;;; Garbage collection (3.0 slice 6)

(defun ref-to (idx &optional (nullable nil))
  "(ref IDX) or, NULLABLE, (ref null IDX), IDX a type index (idx or integer)."
  (make-instance 'ref-type :nullable nullable :heap-type (make-idx (idx-number idx))))

(defun abstract-ref (heap &optional (nullable t))
  (make-instance 'ref-type :nullable nullable :heap-type heap))

(defun composite-of (ctx idx class insn)
  "The composite type (of CLASS: struct-type or array-type) type IDX names;
\"unknown type\" or \"type mismatch\" when there is none."
  (let ((comp (type-def-type (ctx-ref ctx :type idx insn))))
    (unless (typep comp class)
      (invalid ctx "type mismatch" insn))
    comp))

(defun unpacked-type (field)
  "The operand type of FIELD: i32 for a packed field, else its storage type."
  (let ((storage (field-type-storage field)))
    (if (keywordp storage) (i32-type) storage)))

(defun field-defaultable-p (field)
  (let ((storage (field-type-storage field)))
    (or (keywordp storage) (defaultable-p storage))))

(defun storage-matches-p (actual expected types)
  "Storage type ACTUAL is below EXPECTED: the same packed type, or matching
value types."
  (if (or (keywordp actual) (keywordp expected))
      (eq actual expected)
      (val-type-matches-p actual expected types)))

(defun field-matches-p (actual expected types)
  "Field type ACTUAL is below EXPECTED: same mutability; a mutable field's
storage both ways, an immutable one's covariantly."
  (and (eq (and (field-type-mutable actual) t) (and (field-type-mutable expected) t))
       (storage-matches-p (field-type-storage actual) (field-type-storage expected) types)
       (or (not (field-type-mutable actual))
           (storage-matches-p (field-type-storage expected) (field-type-storage actual) types))))

(defun struct-field (ctx idx field-idx insn)
  "Values: the field FIELD-IDX of struct type IDX, and the struct ref type."
  (let* ((comp (composite-of ctx idx 'struct-type insn))
         (n (idx-number field-idx))
         (fields (struct-type-fields comp)))
    (unless (and (integerp n) (< -1 n (length fields)))
      (invalid ctx (format nil "unknown field ~D" n) insn))
    (values (nth n fields) (ref-to idx t))))

(defun array-field (ctx idx insn)
  "The element field of array type IDX."
  (array-type-field (composite-of ctx idx 'array-type insn)))

(set-checker :ref.eq
             (lambda (ctx insn)
               (let ((eq (abstract-ref :eq)))
                 (pop-operands ctx (list eq eq) insn)
                 (push-types ctx (list (i32-type))))))

(set-checker :ref.i31
             (lambda (ctx insn)
               (pop-operands ctx (list (i32-type)) insn)
               (push-types ctx (list (abstract-ref :i31 nil)))))

(set-checker '(:i31.get_s :i31.get_u)
             (lambda (ctx insn)
               (pop-operands ctx (list (abstract-ref :i31)) insn)
               (push-types ctx (list (i32-type)))))

(set-checker '(:any.convert_extern :extern.convert_any)
             (lambda (ctx insn)
               (multiple-value-bind (from to)
                   (if (eq (instruction-op insn) :any.convert_extern)
                       (values :extern :any)
                       (values :any :extern))
                 (let ((type (first (pop-operands ctx (list (abstract-ref from)) insn))))
                   (push-types ctx (list (abstract-ref to (and (typep type 'ref-type)
                                                               (ref-type-nullable type)))))))))

(defun cast-operand (ctx type insn)
  "The nullable top type of the hierarchy of reference TYPE: what a cast to
TYPE takes."
  (check-heap-type ctx type insn)
  (abstract-ref (or (top-heap-type (ref-type-heap-type type) (ctx-types ctx))
                    (invalid ctx "unknown type" insn))))

(set-checker '(:ref.test :ref.cast)
             (lambda (ctx insn)
               (let ((type (first (instruction-args insn))))
                 (pop-operands ctx (list (cast-operand ctx type insn)) insn)
                 (push-types ctx (list (if (eq (instruction-op insn) :ref.test) (i32-type) type))))))

(defun ref-difference (rt1 rt2)
  "RT1 minus RT2: RT1's heap type, nullable when RT1 is and RT2 is not."
  (make-instance 'ref-type :nullable (and (ref-type-nullable rt1) (not (ref-type-nullable rt2)))
                           :heap-type (ref-type-heap-type rt1)))

(set-checker '(:br_on_cast :br_on_cast_fail)
             (lambda (ctx insn)
               (destructuring-bind (label rt1 rt2) (instruction-args insn)
                 (check-heap-type ctx rt1 insn)
                 (check-heap-type ctx rt2 insn)
                 (unless (val-type-matches-p rt2 rt1 (ctx-types ctx))
                   (invalid ctx "type mismatch" insn :expected (list rt1) :actual (list rt2)))
                 (pop-operands ctx (list rt1) insn)
                 (let* ((types (label-types ctx label insn))
                        (last (car (last types)))
                        (rest (butlast types))
                        (cast-p (eq (instruction-op insn) :br_on_cast))
                        (branch (if cast-p rt2 (ref-difference rt1 rt2)))
                        (fall (if cast-p (ref-difference rt1 rt2) rt2)))
                   (unless (and (typep last 'ref-type) (fits-p ctx branch last))
                     (invalid ctx "type mismatch" insn :expected types :actual (list branch)))
                   (pop-operands ctx rest insn)
                   (push-types ctx rest)
                   (push-types ctx (list fall))))))

(set-checker :struct.new
             (lambda (ctx insn)
               (let* ((idx (first (instruction-args insn)))
                      (comp (composite-of ctx idx 'struct-type insn)))
                 (pop-operands ctx (mapcar #'unpacked-type (struct-type-fields comp)) insn)
                 (push-types ctx (list (ref-to idx))))))

(set-checker :struct.new_default
             (lambda (ctx insn)
               (let* ((idx (first (instruction-args insn)))
                      (comp (composite-of ctx idx 'struct-type insn)))
                 (unless (every #'field-defaultable-p (struct-type-fields comp))
                   (invalid ctx "field type is not defaultable" insn))
                 (push-types ctx (list (ref-to idx))))))

(set-checker '(:struct.get :struct.get_s :struct.get_u)
             (lambda (ctx insn)
               (destructuring-bind (idx field-idx) (instruction-args insn)
                 (multiple-value-bind (field ref) (struct-field ctx idx field-idx insn)
                   (let ((packed (keywordp (field-type-storage field))))
                     (if (eq (instruction-op insn) :struct.get)
                         (when packed (invalid ctx "field is packed" insn))
                         (unless packed (invalid ctx "field is unpacked" insn))))
                   (pop-operands ctx (list ref) insn)
                   (push-types ctx (list (unpacked-type field)))))))

(set-checker :struct.set
             (lambda (ctx insn)
               (destructuring-bind (idx field-idx) (instruction-args insn)
                 (multiple-value-bind (field ref) (struct-field ctx idx field-idx insn)
                   (unless (field-type-mutable field)
                     (invalid ctx "field is immutable" insn))
                   (pop-operands ctx (list ref (unpacked-type field)) insn)))))

(defun check-mutable-array (ctx field insn)
  (unless (field-type-mutable field)
    (invalid ctx "array is immutable" insn)))

(defun check-numeric-array (ctx field insn)
  (let ((storage (field-type-storage field)))
    (unless (or (keywordp storage) (typep storage 'num-type))
      (invalid ctx "array type is not numeric or vector" insn))))

(defun check-elem-to-array (ctx field elem-idx insn)
  "The element segment ELEM-IDX holds references that fit array FIELD."
  (let ((elem-ref (elem-ref-type (ctx-ref ctx :elem elem-idx insn)))
        (storage (field-type-storage field)))
    (unless (and (not (keywordp storage))
                 (val-type-matches-p elem-ref storage (ctx-types ctx)))
      (invalid ctx "type mismatch" insn :expected (list storage) :actual (list elem-ref)))))

(set-checker '(:array.new :array.new_default :array.new_fixed :array.new_data :array.new_elem)
             (lambda (ctx insn)
               (let* ((args (instruction-args insn))
                      (idx (first args))
                      (field (array-field ctx idx insn))
                      (i32 (i32-type)))
                 (pop-operands ctx
                               (ecase (instruction-op insn)
                                 (:array.new (list (unpacked-type field) i32))
                                 (:array.new_default
                                  (unless (field-defaultable-p field)
                                    (invalid ctx "array type is not defaultable" insn))
                                  (list i32))
                                 (:array.new_fixed
                                  (make-list (second args) :initial-element (unpacked-type field)))
                                 (:array.new_data
                                  (check-numeric-array ctx field insn)
                                  (ctx-ref ctx :data (second args) insn)
                                  (list i32 i32))
                                 (:array.new_elem
                                  (check-elem-to-array ctx field (second args) insn)
                                  (list i32 i32)))
                               insn)
                 (push-types ctx (list (ref-to idx))))))

(set-checker '(:array.get :array.get_s :array.get_u)
             (lambda (ctx insn)
               (let* ((idx (first (instruction-args insn)))
                      (field (array-field ctx idx insn))
                      (packed (keywordp (field-type-storage field))))
                 (if (eq (instruction-op insn) :array.get)
                     (when packed (invalid ctx "array is packed" insn))
                     (unless packed (invalid ctx "array is unpacked" insn)))
                 (pop-operands ctx (list (ref-to idx t) (i32-type)) insn)
                 (push-types ctx (list (unpacked-type field))))))

(set-checker :array.set
             (lambda (ctx insn)
               (let* ((idx (first (instruction-args insn)))
                      (field (array-field ctx idx insn)))
                 (check-mutable-array ctx field insn)
                 (pop-operands ctx (list (ref-to idx t) (i32-type) (unpacked-type field)) insn))))

(set-checker :array.len
             (lambda (ctx insn)
               (pop-operands ctx (list (abstract-ref :array)) insn)
               (push-types ctx (list (i32-type)))))

(set-checker :array.fill
             (lambda (ctx insn)
               (let* ((idx (first (instruction-args insn)))
                      (field (array-field ctx idx insn))
                      (i32 (i32-type)))
                 (check-mutable-array ctx field insn)
                 (pop-operands ctx (list (ref-to idx t) i32 (unpacked-type field) i32) insn))))

(set-checker :array.copy
             (lambda (ctx insn)
               (destructuring-bind (dst src) (instruction-args insn)
                 (let ((dst-field (array-field ctx dst insn))
                       (src-field (array-field ctx src insn))
                       (i32 (i32-type)))
                   (check-mutable-array ctx dst-field insn)
                   (unless (storage-matches-p (field-type-storage src-field)
                                              (field-type-storage dst-field) (ctx-types ctx))
                     (invalid ctx "array types do not match" insn))
                   (pop-operands ctx (list (ref-to dst t) i32 (ref-to src t) i32 i32) insn)))))

(set-checker '(:array.init_data :array.init_elem)
             (lambda (ctx insn)
               (destructuring-bind (idx seg) (instruction-args insn)
                 (let ((field (array-field ctx idx insn))
                       (i32 (i32-type)))
                   (check-mutable-array ctx field insn)
                   (if (eq (instruction-op insn) :array.init_data)
                       (progn (check-numeric-array ctx field insn)
                         (ctx-ref ctx :data seg insn))
                       (check-elem-to-array ctx field seg insn))
                   (pop-operands ctx (list (ref-to idx t) i32 i32 i32) insn)))))

(set-checker :drop (lambda (ctx insn) (pop-operands ctx '(:any) insn)))

(set-checker :select
             (lambda (ctx insn)
               (let ((args (instruction-args insn))
                     (i32 (i32-type)))
                 (if args
                     (let ((types (first args)))
                       (unless (= 1 (length types))
                         (invalid ctx "invalid result arity" insn))
                       (let ((type (first types)))
                         (pop-operands ctx (list type type i32) insn)
                         (push-types ctx (list type))))
                     ;; Untyped: the value operands' type comes from the one known.
                     (let* ((frame (top-frame ctx))
                            (top (subseq (vctx-stack ctx) 0 (min 3 (frame-count ctx frame))))
                            (type (find-if-not (lambda (v) (eq v '%bottom)) (rest top))))
                       (when (and type (not (typep type 'num-type)))
                         (invalid ctx "type mismatch" insn :expected (list :num :num i32)
                                                           :actual (reverse top)))
                       (pop-operands ctx (if type (list type type i32) (list :num :num i32)) insn)
                       (push-types ctx (list (or type '%bottom))))))))

(set-checker :local.get
             (lambda (ctx insn)
               (let* ((idx (first (instruction-args insn)))
                      (type (local-type ctx idx insn))
                      (n (idx-number idx)))
                 (unless (or (< n (vctx-param-count ctx))
                             (defaultable-p type)
                             (member n (vctx-inits ctx)))
                   (invalid ctx "uninitialized local" insn))
                 (push-types ctx (list type)))))

(set-checker :local.set
             (lambda (ctx insn)
               (let ((idx (first (instruction-args insn))))
                 (pop-operands ctx (list (local-type ctx idx insn)) insn)
                 (pushnew (idx-number idx) (vctx-inits ctx)))))

(set-checker :local.tee
             (lambda (ctx insn)
               (let* ((idx (first (instruction-args insn)))
                      (type (local-type ctx idx insn)))
                 (pop-operands ctx (list type) insn)
                 (pushnew (idx-number idx) (vctx-inits ctx))
                 (push-types ctx (list type)))))

(set-checker :global.get
             (lambda (ctx insn)
               (let ((global (ctx-ref ctx :global (first (instruction-args insn)) insn)))
                 (push-types ctx (list (global-val-type global))))))

(set-checker :global.set
             (lambda (ctx insn)
               (let ((global (ctx-ref ctx :global (first (instruction-args insn)) insn)))
                 (unless (global-mutable global)
                   (invalid ctx "global is immutable" insn))
                 (pop-operands ctx (list (global-val-type global)) insn))))

(defun table-of (ctx insn &optional (n 0))
  "Values: the table of argument N of INSN, its ref type and its address type."
  (let ((table (ctx-ref ctx :table (nth n (instruction-args insn)) insn)))
    (values table (table-ref-type table) (address-type (table-limits table)))))

(set-checker :table.get
             (lambda (ctx insn)
               (multiple-value-bind (table ref addr) (table-of ctx insn)
                 (declare (ignore table))
                 (pop-operands ctx (list addr) insn)
                 (push-types ctx (list ref)))))

(set-checker :table.set
             (lambda (ctx insn)
               (multiple-value-bind (table ref addr) (table-of ctx insn)
                 (declare (ignore table))
                 (pop-operands ctx (list addr ref) insn))))

(set-checker :table.size
             (lambda (ctx insn)
               (multiple-value-bind (table ref addr) (table-of ctx insn)
                 (declare (ignore table ref))
                 (push-types ctx (list addr)))))

(set-checker :table.grow
             (lambda (ctx insn)
               (multiple-value-bind (table ref addr) (table-of ctx insn)
                 (declare (ignore table))
                 (pop-operands ctx (list ref addr) insn)
                 (push-types ctx (list addr)))))

(set-checker :table.fill
             (lambda (ctx insn)
               (multiple-value-bind (table ref addr) (table-of ctx insn)
                 (declare (ignore table))
                 (pop-operands ctx (list addr ref addr) insn))))

(set-checker :table.copy
             (lambda (ctx insn)
               (multiple-value-bind (dst dst-ref dst-addr) (table-of ctx insn 0)
                 (declare (ignore dst))
                 (multiple-value-bind (src src-ref src-addr) (table-of ctx insn 1)
                   (declare (ignore src))
                   (unless (val-type-matches-p src-ref dst-ref (ctx-types ctx))
                     (invalid ctx "type mismatch" insn :expected (list dst-ref)
                                                       :actual (list src-ref)))
                   (pop-operands ctx (list dst-addr src-addr (copy-length-type dst-addr src-addr)) insn)))))

(set-checker :table.init
             (lambda (ctx insn)
               (multiple-value-bind (table ref addr) (table-of ctx insn 0)
                 (declare (ignore table))
                 (let ((elem-ref (elem-ref-type (ctx-ref ctx :elem (second (instruction-args insn))
                                                         insn))))
                   (unless (val-type-matches-p elem-ref ref (ctx-types ctx))
                     (invalid ctx "type mismatch" insn :expected (list ref) :actual (list elem-ref)))
                   (pop-operands ctx (list addr (i32-type) (i32-type)) insn)))))

(set-checker :elem.drop
             (lambda (ctx insn)
               (ctx-ref ctx :elem (first (instruction-args insn)) insn)))

;;; Expressions

(defun check-expression (ctx instrs head results &key (locals #()) (return results)
                                                   (param-count (length locals)))
  "Type INSTRS as an expression with RESULTS; HEAD is the path head, e.g. (:body).
The first PARAM-COUNT of LOCALS are params (set); a non-defaultable local after
them must be set before it is read."
  (setf (vctx-stack ctx) '()
        (vctx-depth ctx) 0
        (vctx-frames ctx) '()
        (vctx-locals ctx) locals
        (vctx-inits ctx) '()
        (vctx-param-count ctx) param-count
        (vctx-return ctx) return)
  (push-frame ctx :func '() results head)
  (check-sequence ctx instrs)
  (check-frame-end ctx)
  (pop-frame ctx))

(defun const-instruction-p (ctx insn)
  "INSN may appear in a constant expression: constants, ref.null, ref.func,
global.get of an immutable global, the extended-constant i32 / i64 add, sub and
mul, and the GC allocations and conversions."
  (case (instruction-op insn)
    ((:i32.const :i64.const :f32.const :f64.const :v128.const :ref.null :ref.func
      :i32.add :i32.sub :i32.mul :i64.add :i64.sub :i64.mul
      :struct.new :struct.new_default :array.new :array.new_default :array.new_fixed
      :ref.i31 :any.convert_extern :extern.convert_any)
     t)
    (:global.get
     (let* ((n (idx-number (first (instruction-args insn))))
            (space (ctx-space ctx :global))
            (limit (or (vctx-global-limit ctx) (length space))))
       (cond ((and (integerp n) (< -1 n limit)) (not (global-mutable (svref space n))))
             ;; a defined global: refused when mutable, else unknown (not visible)
             ((and (integerp n) (< -1 n (length space)) (global-mutable (svref space n))) nil)
             (t (ctx-ref ctx :global (first (instruction-args insn)) insn)))))
    (t nil)))

(defun check-const-expression (ctx instrs head type)
  "INSTRS is a constant expression of TYPE. In 2.0 it sees only imported globals."
  (let ((limit (vctx-global-limit ctx)))
    (setf (vctx-global-limit ctx) (gethash :global (vctx-imported ctx) 0))
    (unwind-protect
         (progn
           (setf (vctx-frames ctx) (list (make-frame :func '() (list type) 0 head)))
           (loop with frame = (top-frame ctx)
                 for insn in instrs
                 for i from 0
                 do (setf (frame-pos frame) i)
                    (unless (const-instruction-p ctx insn)
                      (invalid ctx "constant expression required" insn)))
           (check-expression ctx instrs head (list type)))
      (setf (vctx-global-limit ctx) limit
            (vctx-frames ctx) '()))))
