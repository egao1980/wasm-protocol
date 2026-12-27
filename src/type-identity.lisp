(in-package #:wasm-protocol)

;;; Canonical type identity (wasm-protocol#45). A defined type is interned per
;;; rec group key and position: two types are EQ canonical-types exactly when
;;; they are the same type (iso-recursive equivalence), in any module, engine
;;; or thread. A group key holds only keywords, integers and booleans:
;;;   GROUP ::= (MEMBER ...)   MEMBER ::= (FINAL (REF ...) COMP)
;;;   COMP ::= (:func (KEY ...) (KEY ...)) | (:struct ((STORAGE MUT) ...)) | (:array (STORAGE MUT))
;;;   KEY ::= :i32 | :i64 | :f32 | :f64 | :v128 | (:ref NULLABLE HEAP)
;;;   HEAP ::= abstract heap type keyword | REF   REF ::= (:rec I) | (:id N)
;;; (:rec I) is member I of the same group, (:id N) the canonical-type of id N
;;; (an earlier type, already interned), so a key never embeds another group:
;;; interning is linear in the group's size (#41).

(defstruct (canonical-type (:constructor %make-canonical-type
                                         (id kind final supertype group uses
                                             &aux (depth (if supertype
                                                             (1+ (canonical-type-depth supertype))
                                                             0))))
                           (:copier nil)
                           (:predicate nil))
  "An interned defined type: EQ-comparable, never modified once published.
KIND :func, :struct or :array; FINAL true for a final type; SUPERTYPE the
declared supertype (a canonical-type) or NIL; DEPTH the length of the supertype
chain. DISPLAY: the chain from the root down to the type itself. GROUP (the
members vector) and USES (the types outside the group its key names) keep
alive what the type's own identity depends on."
  (id 0 :type fixnum :read-only t)
  (kind :func :type (member :func :struct :array) :read-only t)
  (final t :read-only t)
  (supertype nil :read-only t)
  (depth 0 :type fixnum :read-only t)
  (display #() :type simple-vector)
  (group #() :type simple-vector :read-only t)
  (uses '() :type list :read-only t))

(defmethod print-object ((type canonical-type) stream)
  (print-unreadable-object (type stream :type t)
    (format stream "~(~A~)~:[~; final~] ~D"
            (canonical-type-kind type) (canonical-type-final type) (canonical-type-id type))))

(defvar *identity-lock* (concurrency-protocol:make-lock :name "wasm-protocol type identities")
  "Held around lookups and inserts of *IDENTITY-GROUPS* only.")

(defvar *identity-groups*
  (concurrency-protocol:make-weak-hash-table :test 'equal :weakness :value)
  "(KEY-HASH . group key) -> members vector, while a member is referenced (#46).
The hash comes first: SXHASH need not look deep into a list.")

(defvar *identity-count* 0
  "The id of the last canonical-type made.")

(defun unknown-type ()
  (error 'wasm-validation-error :message "unknown type"))

(defun key-hash (key)
  "A hash of the whole tree KEY (keywords, integers, booleans and lists)."
  (let ((h 17))
    (declare (type (unsigned-byte 40) h))
    (labels ((mix (n) (setf h (ldb (byte 40 0) (+ (* h 31) n))))
             (walk (x)
               (cond ((consp x) (mix 1) (dolist (y x) (walk y)) (mix 2))
                     (t (mix (ldb (byte 24 0) (sxhash x)))))))
      (walk key)
      h)))

(defun comp-key (comp ref)
  "The key of composite type COMP; REF maps a type index (an idx) to its key part
or throws UNKNOWN-TYPE."
  (labels ((val (type)
             (etypecase type
               (num-type (num-type-kind type))
               (ref-type (let ((heap (ref-type-heap-type type)))
                           (list :ref (and (ref-type-nullable type) t)
                                 (if (typep heap 'idx) (funcall ref heap) heap))))))
           (field (f)
             (let ((storage (field-type-storage f)))
               (list (if (keywordp storage) storage (val storage))
                     (and (field-type-mutable f) t)))))
    (typecase comp
      (func-type (list :func
                       (mapcar (lambda (p) (val (cdr p))) (func-type-params comp))
                       (mapcar #'val (func-type-results comp))))
      (struct-type (list :struct (mapcar #'field (struct-type-fields comp))))
      (array-type (list :array (field (array-type-field comp))))
      (t (throw 'unknown-type nil)))))

(defun group-key (types start size ids)
  "Values: the key of the rec group of SIZE types from START in TYPES, each
member's supertype (a member position, a canonical-type or NIL), and the
canonical-types the key names. NIL when a reference names no type: out of range,
forward out of the group, a supertype not before its type, or an earlier type
with no identity. IDS: the identities of the types before START; NIL checks the
references only."
  (let ((end (+ start size))
        (supers '())
        (uses '()))
    (labels ((ref (idx bound)
               (let ((m (idx-value idx)))
                 (cond ((not (integerp m)) (throw 'unknown-type nil))
                       ((and (<= start m) (< m bound)) (list :rec (- m start)))
                       ((not (< -1 m start)) (throw 'unknown-type nil))
                       ((null ids) (list :index m))
                       (t (let ((id (svref ids m)))
                            (unless id (throw 'unknown-type nil))
                            (push id uses)
                            (list :id (canonical-type-id id))))))))
      (catch 'unknown-type
        (values
         (loop for n from start below end
               for def = (aref types n)
               collect (progn
                         (unless (typep def 'type-def) (throw 'unknown-type nil))
                         (let* ((declared (type-def-supertypes def))
                                (super-refs (mapcar (lambda (s) (ref s n)) declared)))
                           (push (let ((first (first super-refs)))
                                   (cond ((null first) nil)
                                         ((eq (first first) :rec) (second first))
                                         (t (and ids (svref ids (idx-value (first declared)))))))
                                 supers)
                           (list (and (type-def-final def) t)
                                 super-refs
                                 (comp-key (type-def-type def) (lambda (idx) (ref idx end)))))))
         (nreverse supers)
         uses)))))

(defun intern-group (key supers uses)
  "The members vector of the group of KEY, made with SUPERS and USES (the
canonical-types KEY names by id) on first sight."
  (let ((table-key (cons (key-hash key) key)))
    (concurrency-protocol:with-lock (*identity-lock*)
      (or (gethash table-key *identity-groups*)
          (let ((members (make-array (length key))))
            (loop for member in key
                  for super in supers
                  for i from 0
                  do (let* ((supertype (if (integerp super) (svref members super) super))
                            (type (%make-canonical-type (incf *identity-count*)
                                                        (first (third member))
                                                        (first member)
                                                        supertype
                                                        members
                                                        uses)))
                       (setf (canonical-type-display type)
                             (concatenate 'simple-vector
                                          (if supertype (canonical-type-display supertype) #())
                                          (vector type))
                             (svref members i) type)))
            (setf (gethash table-key *identity-groups*) members))))))

(defun map-groups (function types)
  "Call FUNCTION with the start and size of each rec group of TYPES, in order."
  (let ((i 0))
    (loop while (< i (length types))
          do (multiple-value-bind (start size) (type-group-bounds types i)
               (funcall function start size)
               (setf i (max (1+ i) (+ start size)))))))

(defun type-places (types)
  "EQ table: each type definition of the vector TYPES -> (index start size), START
and SIZE those of its rec group. The first index counts for one listed twice."
  (let ((places (make-hash-table :test 'eq)))
    (map-groups (lambda (start size)
                  (loop for i from start below (+ start size)
                        for def = (aref types i)
                        unless (gethash def places)
                          do (setf (gethash def places) (list i start size))))
                types)
    places))

(defun types-identities (types)
  "A fresh vector of the identities of TYPES; NIL for a type whose group has a
reference that names no type (nothing of that group is interned)."
  (let ((ids (make-array (length types) :initial-element nil)))
    (map-groups (lambda (start size)
                  (multiple-value-bind (key supers uses) (group-key types start size ids)
                    (when key
                      (replace ids (intern-group key supers uses) :start1 start))))
                types)
    ids))

(defun module-type-identities (context)
  "A fresh simple-vector of the canonical-types of the type index space of
CONTEXT (a wasm-module or a vector of type-defs), index-aligned with
MODULE-TYPE-SPACE: rec groups flattened, then the implicit types of inline type
uses. A reference out of range, or forward outside its group, signals
WASM-VALIDATION-ERROR \"unknown type\" before anything is interned."
  (let ((types (context-types context)))
    (map-groups (lambda (start size)
                  (unless (group-key types start size nil) (unknown-type)))
                types)
    (types-identities types)))

(defun func-type-identity (func-type &optional context)
  "The canonical-type of FUNC-TYPE as a singleton final group (a host function's
type). Type indices in it name types of CONTEXT (a wasm-module or a vector of
type-defs); one with no such type signals WASM-VALIDATION-ERROR \"unknown type\"."
  (check-type func-type func-type)
  (let* ((ids nil)
         (uses '())
         (key (catch 'unknown-type
                (list (list t '()
                            (comp-key func-type
                                      (lambda (idx)
                                        (let ((ids (or ids (setf ids (module-type-identities context))))
                                              (m (idx-value idx)))
                                          (unless (and (integerp m) (< -1 m (length ids)))
                                            (throw 'unknown-type nil))
                                          (push (svref ids m) uses)
                                          (list :id (canonical-type-id (svref ids m)))))))))))
    (if key
        (svref (intern-group key '(nil) uses) 0)
        (unknown-type))))

(declaim (inline canonical-subtype-p))
(defun canonical-subtype-p (a b)
  "Canonical-type A is B or declares it as a supertype, transitively. Constant
time."
  (declare (type canonical-type a b))
  (or (eq a b)
      (let ((depth (canonical-type-depth b)))
        (and (< depth (canonical-type-depth a))
             (eq b (svref (canonical-type-display a) depth))))))

(defun canonical-heap-type (heap identities)
  "HEAP as a keyword or a canonical-type: an abstract heap type keyword stays
itself, a type index (an idx) is its entry in IDENTITIES (as
MODULE-TYPE-IDENTITIES gives them)."
  (etypecase heap
    (keyword heap)
    (canonical-type heap)
    (idx (let ((n (idx-value heap)))
           (if (and (integerp n) (< -1 n (length identities)))
               (svref identities n)
               (unknown-type))))))

(defun heap-type-subtype-p (a b)
  "Heap type A is below or equal to B. Each an abstract heap type keyword or a
canonical-type; the bottom types :none, :nofunc, :noextern and :noexn included."
  (cond ((eq a b) t)
        ((eq a :bot) t)
        ((keywordp a)
         (if (keywordp b)
             (abstract-subtype-p a b)
             (eq a (if (eq (canonical-type-kind b) :func) :nofunc :none))))
        ((keywordp b) (abstract-subtype-p (canonical-type-kind a) b))
        (t (canonical-subtype-p a b))))

;;; The validator's view: identities per type context, lenient

(defvar *identity-cache* nil
  "EQ hash table type context -> its TYPES-IDENTITIES while validating, or NIL.")

(defun context-identities (context)
  "The identities of the type space of CONTEXT (NIL entries for types that name an
unknown type), cached in *IDENTITY-CACHE* when bound."
  (let ((cache *identity-cache*))
    (if cache
        (or (gethash context cache)
            (setf (gethash context cache) (types-identities (context-types context))))
        (types-identities (context-types context)))))

(defvar *type-use-cache* nil
  "EQ hash table module -> the type use table of its TYPE-SPACE while linking, or
NIL.")

(defmacro with-identity-caches (&body body)
  "Run BODY with *IDENTITY-CACHE* and *TYPE-USE-CACHE* bound, each to a fresh
table unless one is bound already: the identities and type uses of a context
are computed once in BODY (#48). BODY must not change a module it reads."
  `(let ((*identity-cache* (or *identity-cache* (make-hash-table :test 'eq)))
         (*type-use-cache* (or *type-use-cache* (make-hash-table :test 'eq))))
     ,@body))

(defun module-type-use-index (module use)
  "The index of type use USE in the type space of MODULE, or NIL; the use table
is cached in *TYPE-USE-CACHE* when bound."
  (let* ((cache *type-use-cache*)
         (uses (or (and cache (gethash module cache))
                   (let ((uses (nth-value 1 (type-space (module-fields module)))))
                     (when cache
                       (setf (gethash module cache) uses))
                     uses))))
    (values (gethash use uses))))

(defun heap-identity (heap context)
  "HEAP (in CONTEXT) as a keyword or a canonical-type; NIL for a type index that
names no valid type."
  (if (typep heap 'idx)
      (let ((ids (context-identities context))
            (n (idx-value heap)))
        (and (integerp n) (< -1 n (length ids)) (svref ids n)))
      heap))

;;; Engines

(defgeneric extern-type-identity (extern)
  (:documentation "The canonical-type of function or tag EXTERN's type, or NIL
(the default: linking compares structurally). The protocol's host-function and
host tags (MAKE-HOST-TAG) have methods; an engine adds methods for its own
functions and tags.")
  (:method (extern)
    (declare (ignore extern))
    nil))

(defgeneric value-type-identity (value)
  (:documentation "The canonical-type of reference VALUE (a GC object or a function
reference), or NIL (the default). Engines add methods for their own objects.")
  (:method (value)
    (declare (ignore value))
    nil))
