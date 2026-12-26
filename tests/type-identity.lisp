(in-package #:wasm-protocol/tests)

;;; Canonical type identity (wasm-protocol#45, release 0.14.0). Capability brief
;;; docs/capabilities/wasm.md, section "Canonical type identity (wasm-protocol
;;; 0.14.0)". A canonical-type is interned per rec group key and position: two
;;; types are EQ exactly when they are the same type, across modules, engines and
;;; threads. The new names are not exported before 0.14.0: they are read here
;;; unqualified, as tests/gc.lisp read the 0.13.0 names.

(defun tid-ids (text)
  "The identities of the module TEXT (backquotes as double quotes)."
  (module-type-identities (m text)))

(defun tid-id (text index)
  (svref (tid-ids text) index))

(defun tid-error-message (thunk)
  "The message of the WASM-VALIDATION-ERROR THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (wasm-validation-error (e) (wasm-validation-error-message e))))

;;; A stub engine for linking: it instantiates nothing; its externs carry the
;;; identity of a type of the module that defines them.

(defclass tid-engine (wasm-engine) ())

(defmethod engine-instantiate ((engine tid-engine) module externs)
  (declare (ignore module))
  (list :linked externs))

(defclass tid-func (function-extern)
  ((type :initarg :type :reader tid-func-type)
   (identity :initarg :identity :initform nil :reader tid-func-identity)))

(defmethod extern-type ((f tid-func))
  (tid-func-type f))

(defmethod extern-type-identity ((f tid-func))
  (tid-func-identity f))

(defclass tid-plain-func (function-extern)
  ((type :initarg :type :reader tid-plain-func-type))
  (:documentation "A function extern of an engine with no identity method."))

(defmethod extern-type ((f tid-plain-func))
  (tid-plain-func-type f))

(defclass tid-tag (tag-extern)
  ((tag-type :initarg :tag-type :reader tid-tag-type)
   (identity :initarg :identity :reader tid-tag-identity)))

(defmethod extern-type ((tag tid-tag))
  (tid-tag-type tag))

(defmethod extern-type-identity ((tag tid-tag))
  (tid-tag-identity tag))

(defun tid-export (class text index)
  "An extern of CLASS (tid-func or tid-tag) whose type is type INDEX of the module
TEXT, carrying its identity."
  (let* ((module (m text))
         (type (svref (module-type-space module) index))
         (identity (svref (module-type-identities module) index)))
    (ecase class
      (tid-func (make-instance 'tid-func :type type :identity identity))
      (tid-tag (make-instance 'tid-tag :tag-type type :identity identity)))))

(defun tid-link (importer name extern)
  "NIL when the module IMPORTER links with EXTERN as m.NAME, else the
wasm-link-error message."
  (handler-case
      (progn (instantiate (make-instance 'tid-engine) (m importer)
                          :imports (list (cons "m" (list (cons name extern)))))
             nil)
    (wasm-link-error (e) (wasm-link-error-message e))))

;;; A stub engine object for reference values.

(defclass tid-object ()
  ((identity :initarg :identity :reader tid-object-identity)))

(defmethod value-type-identity ((object tid-object))
  (tid-object-identity object))

;;; Identities across modules

(deftest identity-across-modules
  (let ((a (tid-ids "(module (type $a (struct)))"))
        (b (tid-ids "(module (type $b (struct)))")))
    (ok (typep (svref a 0) 'canonical-type) "an identity is a canonical-type")
    (ok (eq (svref a 0) (svref b 0)) "identical singleton groups, two modules: EQ"))
  (let ((one (tid-ids "(module (rec (type $a (struct (field (ref null $b)))) (type $b (struct (field (ref null $a))))))"))
        (two (tid-ids "(module (rec (type $c (struct (field (ref null $d)))) (type $d (struct (field (ref null $c))))))")))
    (ok (eq (svref one 0) (svref two 0)) "structurally equal rec groups, same position: EQ")
    (ok (eq (svref one 1) (svref two 1)) "the second member too")
    (ok (not (eq (svref one 0) (svref one 1))) "two members of one group are different types"))
  (ok (not (eq (tid-id "(module (rec (type $a (struct)) (type $b (struct (field i32)))))" 0)
               (tid-id "(module (rec (type $c (struct)) (type $d (struct (field i64)))))" 0)))
      "groups that differ elsewhere: different types")
  (ok (not (eq (tid-id "(module (type $a (struct)))" 0)
               (tid-id "(module (rec (type $b (struct)) (type (func))))" 0)))
      "a singleton is not a member of a larger group")
  (ok (not (eq (tid-id "(module (rec (type $x (struct)) (type $y (struct (field i32)))))" 0)
               (tid-id "(module (rec (type $y (struct (field i32))) (type $x (struct))))" 1)))
      "position in the group matters")
  (let ((ids (tid-ids "(module (rec (type $a (struct (field (ref null $b)))) (type $b (struct))) (rec (type $c (struct (field (ref null $d)))) (type $d (struct))))")))
    (ok (and (eq (svref ids 0) (svref ids 2)) (eq (svref ids 1) (svref ids 3)))
        "two equal groups in one module: EQ"))
  (let ((ids (tid-ids "(module (type $a (struct)) (rec (type $b (struct (field (ref null $a)))) (type $c (array i8))) (type $d (struct)) (rec (type $e (struct (field (ref null $d)))) (type $f (array i8))))")))
    (ok (and (eq (svref ids 1) (svref ids 4)) (eq (svref ids 2) (svref ids 5)))
        "outer references compare by identity: an equal type in another position")))

;;; Finality and inline type uses

(deftest identity-finality
  (let* ((module (m "(module (type $a (func)) (type $b (sub final (func))) (type $c (sub (func))) (type $p (func (param i32))) (func (type $p)) (func (param i32)) (func (param i64)))"))
         (ids (module-type-identities module)))
    (ok (simple-vector-p ids) "a simple vector")
    (ok (= (length (module-type-space module)) (length ids))
        "index-aligned with module-type-space")
    (ok (= 5 (length ids)) "four definitions and one new inline type use")
    (ok (eq (svref ids 0) (svref ids 1)) "(type (func)) is (sub final (func))")
    (ok (not (eq (svref ids 0) (svref ids 2))) "(sub (func)) is a different type")
    (ok (canonical-type-final (svref ids 0)) "(type (func)) is final")
    (ok (not (canonical-type-final (svref ids 2))) "(sub (func)) is not final")
    (ok (eq :func (canonical-type-kind (svref ids 0))) "kind :func")
    (ok (eq (svref ids 4) (tid-id "(module (type (func (param i64))))" 0))
        "an inline type use is the identity of the explicit (type (func ...))")
    (ok (eq (svref ids 3) (tid-id "(module (func (param i32)))" 0))
        "an inline use in a module with no type definitions")
    (let ((again (module-type-identities module)))
      (ok (not (eq ids again)) "a fresh vector each call")
      (ok (every #'eq ids again) "with the same identities")
      (setf (svref ids 0) nil)
      (ok (typep (svref (module-type-identities module) 0) 'canonical-type)
          "changing a returned vector changes nothing else"))
    (let ((from-defs (module-type-identities (coerce (module-types module) 'simple-vector)))
          (fresh (module-type-identities module)))
      (ok (= 4 (length from-defs)) "a type-def vector context: its definitions")
      (ok (every #'eq from-defs (subseq fresh 0 4)) "with the same identities"))))

;;; Subtyping and the heap-type order

(deftest identity-subtyping
  (let* ((text "(module (type $a (sub (struct))) (type $b (sub $a (struct (field i32)))) (type $c (sub $b (struct (field i32) (field i64)))) (type $d (sub $a (struct (field f32)))))")
         (ids (tid-ids text))
         (other (tid-ids text)))
    (destructuring-bind (a b c d) (coerce ids 'list)
      (ok (canonical-subtype-p a a) "reflexive")
      (ok (canonical-subtype-p b a) "declared supertype")
      (ok (canonical-subtype-p c a) "transitive over a chain of three")
      (ok (canonical-subtype-p c b) "the direct supertype")
      (ok (not (canonical-subtype-p a b)) "not symmetric")
      (ok (not (canonical-subtype-p d b)) "siblings are unrelated")
      (ok (not (canonical-subtype-p b d)) "either way")
      (ok (canonical-subtype-p c (svref other 0)) "across modules")
      (ok (eq c (svref other 2)) "a second parse gives the same identities")
      (ok (= 0 (canonical-type-depth a)) "depth 0 without a supertype")
      (ok (= 1 (canonical-type-depth b)) "depth 1")
      (ok (= 2 (canonical-type-depth c)) "depth 2")
      (ok (null (canonical-type-supertype a)) "no supertype")
      (ok (eq b (canonical-type-supertype c)) "the supertype is an identity")
      (ok (eq a (canonical-type-supertype d)) "of either branch")
      (ok (eq :struct (canonical-type-kind a)) "kind :struct")
      (ok (not (canonical-type-final a)) "a sub type is not final")))
  (let ((one (tid-ids "(module (rec (type $t (sub (struct))) (type $u (sub $t (struct (field (ref null $u)))))))"))
        (two (tid-ids "(module (rec (type $t2 (sub (struct))) (type $u2 (sub $t2 (struct (field (ref null $u2)))))))")))
    (ok (canonical-subtype-p (svref one 1) (svref two 0)) "subtyping through an equivalent group"))
  (let ((ids (tid-ids "(module (type $f (sub (func))) (type $g (sub $f (func))) (type $a (array i8)))")))
    (ok (canonical-subtype-p (svref ids 1) (svref ids 0)) "function subtyping")
    (ok (eq :array (canonical-type-kind (svref ids 2))) "kind :array")
    (ok (canonical-type-final (svref ids 2)) "(type (array ...)) is final")))

(deftest identity-heap-lattice
  (let* ((ids (tid-ids "(module (type $s (struct)) (type $a (array i8)) (type $f (func)) (type $t (sub (struct))) (type $u (sub $t (struct (field i32)))))")))
    (destructuring-bind (s a f tt u) (coerce ids 'list)
      (flet ((is (expected sub super)
               (ok (eq expected (and (heap-type-subtype-p sub super) t))
                   (format nil "~S <: ~S is ~S" sub super expected))))
        (is t :i31 :eq)
        (is t :eq :any)
        (is t :struct :eq)
        (is t :array :any)
        (is nil :i31 :struct)
        (is nil :any :eq)
        (is nil :func :any)
        (is nil :extern :any)
        (is t s :struct)
        (is nil s :array)
        (is t s :eq)
        (is t s :any)
        (is t a :array)
        (is t a :eq)
        (is nil a :struct)
        (is t f :func)
        (is nil f :any)
        (is t u tt)
        (is nil tt u)
        (is nil s tt)
        (is t :none s)
        (is t :none :i31)
        (is nil :none f)
        (is t :nofunc f)
        (is t :nofunc :func)
        (is nil :nofunc s)
        (is t :noextern :extern)
        (is nil :none :extern)
        (is t :noexn :exn)
        (is nil :noexn :any)))
    (let* ((text "(module (type $s (struct)) (type $t (array i8)) (func (param (ref $t))))")
           (ids (tid-ids text))
           (heap (ref-type-heap-type (gc-param text))))
      (ok (eq (svref ids 1) (canonical-heap-type heap ids)) "an idx becomes its identity")
      (ok (eq :struct (canonical-heap-type :struct ids)) "a keyword stays itself")
      (ok (eq :nofunc (canonical-heap-type :nofunc ids)) "a bottom type too"))))

;;; Host functions and host tags

(deftest identity-host-function
  (let ((host (make-host-function '((:i32) (:i32)) #'identity))
        (final (tid-id "(module (type (func (param i32) (result i32))))" 0))
        (open (tid-id "(module (type (sub (func (param i32) (result i32)))))" 0)))
    (ok (eq final (extern-type-identity host)) "a host function: a singleton final group")
    (ok (not (eq open (extern-type-identity host))) "not the non-final (sub (func ...))")
    (ok (eq final (func-type-identity (host-function-type host))) "func-type-identity of its type")
    (ok (eq final (func-type-identity (svref (module-type-space (m "(module (type (sub final (func (param i32) (result i32)))))")) 0)))
        "(sub final (func ...)) is the same identity"))
  (let* ((module (m "(module (type $s (struct)) (type $g (func (param (ref $s)))))"))
         (type (type-def-type (second (module-types module)))))
    (ok (equal "unknown type" (tid-error-message (lambda () (func-type-identity type))))
        "a type index with no context: wasm-validation-error")
    (ok (eq (svref (module-type-identities module) 1) (func-type-identity type module))
        "with its module as context"))
  (ok (null (extern-type-identity (make-instance 'tid-plain-func :type (make-instance 'func-type :params '() :results '()))))
      "an extern with no method: NIL"))

(deftest identity-host-tag
  (let ((tag (make-host-tag '(:i32)))
        (other (make-host-tag '(:i32))))
    (ok (eq (tid-id "(module (type (func (param i32))))" 0) (extern-type-identity tag))
        "a host tag: the identity of its final singleton type")
    (ok (eq (extern-type-identity tag) (extern-type-identity other))
        "two host tags of one type share the type identity")
    (ok (null (tid-link "(module (type $a (func (param i32))) (import `m` `e` (tag (type $a))))" "e" tag))
        "a tag import of the same type links")
    (ok (equal "incompatible import type"
               (tid-link "(module (rec (type $a (func (param i32))) (type (struct))) (import `m` `e` (tag (type $a))))" "e" tag))
        "a tag type from another group is refused")))

;;; Reference values against heap types

(deftest identity-ref-values
  (let* ((ids (tid-ids "(module (type $node (sub (struct))) (type $leaf (sub $node (struct (field i32)))) (type $other (struct)) (type $arr (array i8)) (type $fn (func)))")))
    (destructuring-bind (node leaf other arr fn) (coerce ids 'list)
      (let ((leaf-object (make-instance 'tid-object :identity leaf))
            (arr-object (make-instance 'tid-object :identity arr))
            (fn-object (make-instance 'tid-object :identity fn))
            (i31 (make-i31 5))
            (host (list :host 1)))
        (flet ((is (expected value heap)
                 (ok (eq expected (and (ref-value-matches-p value heap) t))
                     (format nil "~S against ~S is ~S" value heap expected))))
          (is t leaf-object leaf)
          (is t leaf-object node)
          (is t leaf-object :struct)
          (is t leaf-object :eq)
          (is t leaf-object :any)
          (is nil leaf-object other)
          (is nil leaf-object arr)
          (is nil leaf-object :array)
          (is nil leaf-object :i31)
          (is nil leaf-object :func)
          (is nil leaf-object :none)
          (is t arr-object :array)
          (is nil arr-object node)
          (is t fn-object fn)
          (is t fn-object :func)
          (is nil fn-object :any)
          (is t i31 :i31)
          (is t i31 :eq)
          (is t i31 :any)
          (is nil i31 :struct)
          (is nil i31 node)
          (is t host :extern)
          (is t host :any)
          (is nil host :struct)
          (is nil host node)
          (is nil host :func))
        (ok (eq leaf (value-type-identity leaf-object)) "an engine method")
        (ok (null (value-type-identity host)) "NIL by default")))))

(defstruct (tid-struct (:include gc-struct) (:constructor make-tid-struct (def fields identity)))
  "A stub engine struct: its type definition, field values and identity (or NIL)."
  def fields identity)

(defmethod gc-struct-type ((s tid-struct)) (tid-struct-def s))
(defmethod gc-struct-field ((s tid-struct) i) (nth i (tid-struct-fields s)))
(defmethod value-type-identity ((s tid-struct)) (tid-struct-identity s))

(defstruct (tid-array (:include gc-array) (:constructor make-tid-array ())))

(deftest identity-to-wasm-value-context
  ;; #42: a concrete reference type read in its context checks the value's kind,
  ;; or its identity when it has one; with no context any GC object fits.
  (let* ((module (m "(module (type $s (struct)) (type $a (array i8)) (type $t (struct (field i32))) (func (param (ref $s) (ref $a))))"))
         (ids (module-type-identities module))
         (f (find-if (lambda (x) (typep x 'func)) (module-fields module)))
         (types (mapcar #'cdr (type-use-params (func-type-use f))))
         (ref-s (first types))
         (ref-a (second types))
         (plain (make-tid-struct nil '() nil))
         (array (make-tid-array))
         (same (make-tid-struct nil '() (svref ids 0)))
         (other (make-tid-struct nil '() (svref ids 2))))
    (flet ((fits (value type &optional context)
             (handler-case (progn (to-wasm-value value type context) t)
               (wasm-value-error () nil))))
      (ok (fits plain ref-a) "no context: a struct passes for an array type (the engine checks)")
      (ok (fits plain ref-s module) "a struct with no identity fits a struct type")
      (ok (not (fits plain ref-a module)) "a struct is refused for an array type")
      (ok (fits array ref-a module) "an array fits an array type")
      (ok (not (fits array ref-s module)) "an array is refused for a struct type")
      (ok (fits same ref-s module) "a struct of that very type fits")
      (ok (not (fits other ref-s module)) "a struct of another struct type is refused by identity"))))

(deftest identity-snapshot-gc-constant
  ;; #42: a struct made by another module is saved with this module's equivalent
  ;; type; one with no identity has no constant form. Through VALUE-CONSTANT
  ;; (#53); shared and cyclic objects: tests/value-constant.lisp.
  (let* ((other (m "(module (type $p (struct (field i32))))"))
         (def (first (module-types other)))
         (id (svref (module-type-identities other) 0))
         (instance (make-instance 'wasm-instance
                                  :module (m "(module (type $f (func)) (type $q (struct (field i32))))")))
         (structref (make-instance 'ref-type :nullable t :heap-type :struct))
         (s (make-tid-struct def '(7) id))
         (insns (value-constant s structref instance)))
    (ok (equal '(:i32.const :struct.new) (mapcar #'instruction-op insns))
        "field constants, then struct.new")
    (ok (eql 1 (idx-value (first (instruction-args (second insns)))))
        "struct.new names the equivalent type $q (index 1)")
    (ok (equal "q" (idx-name (first (instruction-args (second insns)))))
        "by its $name")
    (ok (null (value-constant (make-tid-struct def '(7) nil) structref instance))
        "a foreign struct with no identity has no constant form")))

;;; No exponential walk (#41)

(defun tid-chain-text (n)
  "A module of N structs, each with two references to the one before, a function
type over the last one and a function import of that type."
  (with-output-to-string (s)
    (format s "(module (type $s0 (struct))")
    (loop for i from 1 below n
          do (format s " (type $s~D (struct (field (ref null $s~D)) (field (ref null $s~D))))"
                     i (1- i) (1- i)))
    (format s " (type $f (func (param (ref null $s~D)))) (import `m` `f` (func (type $f))))" (1- n))))

(deftest identity-no-blowup
  (let* ((text (tid-chain-text 60))
         (start (get-internal-real-time))
         (ids (tid-ids text))
         (again (tid-ids text))
         (export (tid-export 'tid-func text 60))
         (linked (tid-link text "f" export))
         (seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
    (ok (= 61 (length ids)) "60 structs and the function type")
    (ok (every #'eq ids again) "a second parse: the same identities")
    (ok (null linked) "the import of the last type links")
    (ok (< seconds 2) (format nil "in under 2 s (~,2F s)" seconds))))

;;; Linking

(deftest identity-linking
  (let ((sub (tid-export 'tid-func "(module (type $t (sub (func))) (type $u (sub $t (func))))" 1))
        (super (tid-export 'tid-func "(module (type $t (sub (func))) (type $u (sub $t (func))))" 0)))
    (ok (null (tid-link "(module (type $t (sub (func))) (import `m` `f` (func (type $t))))" "f" sub))
        "a declared subtype links")
    (ok (equal "incompatible import type"
               (tid-link "(module (type $t (sub (func))) (type $u (sub $t (func))) (import `m` `f` (func (type $u))))" "f" super))
        "a supertype does not link where its subtype is imported"))
  (ok (equal "incompatible import type"
             (tid-link "(module (import `m` `f` (func (param i32))))" "f"
                       (tid-export 'tid-func "(module (type (sub (func (param i32)))))" 0)))
      "an inline import type is final: a non-final export is refused (#41)")
  (ok (null (tid-link "(module (import `m` `f` (func (param i32))))" "f"
                      (tid-export 'tid-func "(module (type (func (param i32))))" 0)))
      "an inline import type links with the same final type")
  (let ((tag (tid-export 'tid-tag "(module (rec (type $a (func (param i32))) (type $b (struct))))" 0)))
    (ok (null (tid-link "(module (rec (type $x (func (param i32))) (type $y (struct))) (import `m` `e` (tag (type $x))))" "e" tag))
        "a tag of an equivalent group links")
    (ok (equal "incompatible import type"
               (tid-link "(module (type $x (func (param i32))) (import `m` `e` (tag (type $x))))" "e" tag))
        "a tag of another group is refused"))
  (ok (null (tid-link "(module (type $t (sub (func))) (import `m` `f` (func (type $t))))" "f"
                      (make-instance 'tid-plain-func
                                     :type (svref (module-type-space (m "(module (type (func)))")) 0))))
      "an extern with no identity: the structural comparison"))

(deftest identity-link-cache
  ;; #48: linking computes each module's type space and identities once, not once
  ;; per import.
  (let* ((ft (mapcar #'type-def-type
                     (module-types (m "(module (type (func (param i32))) (type (func (param i64))))"))))
         (module (m "(module (type $a (func (param i32))) (type $b (func (param i64))) (import `m` `f` (func (type $a))) (import `m` `g` (func (type $b))) (import `m` `h` (func (param i32))))"))
         (externs (list (cons "f" (make-host-function (first ft) #'identity))
                        (cons "g" (make-host-function (second ft) #'identity))
                        (cons "h" (make-host-function (first ft) #'identity))))
         (ids (make-hash-table :test 'eq))
         (uses (make-hash-table :test 'eq)))
    (let ((wasm-protocol::*identity-cache* ids)
          (wasm-protocol::*type-use-cache* uses))
      (ok (instantiate (make-instance 'tid-engine) module :imports (list (cons "m" externs)))
          "three function imports link by identity"))
    (ok (= 1 (hash-table-count uses)) "one use table: the importing module's")
    (ok (gethash module ids) "the importing module's identities are cached")
    (ok (eq (svref (gethash module ids) 0) (extern-type-identity (cdr (first externs))))
        "the cached identities are the canonical ones")))

;;; Threads

(deftest identity-threads
  (let* ((text "(module (rec (type $a (sub (struct (field (ref null $b))))) (type $b (struct (field (ref null $a))))) (type $c (sub $a (struct (field (ref null $b)) (field i64)))) (type $f (func (param (ref $c)) (result i32))) (type $v (array (mut i8))))")
         (expected (tid-ids text))
         (threads (loop for i below 4
                        collect (concurrency-protocol:make-thread
                                 (lambda () (loop repeat 25 collect (tid-ids text)))
                                 :name (format nil "identity ~D" i))))
         (results (mapcan #'concurrency-protocol:join-thread threads)))
    (ok (= 100 (length results)) "4 threads, 25 modules each")
    (ok (every (lambda (ids) (every #'eq expected ids)) results)
        "every thread interns the same identities")))

;;; Weak interning (#46)

(defun tid-numbered-type (n)
  "A func type of its own for each N below 2^20: one parameter per bit."
  (make-instance 'func-type
                 :params (loop for bit below 20
                               collect (cons nil (vt (if (logbitp bit n) :i64 :i32))))))

(defun tid-intern-many (count)
  "Intern COUNT types nothing references afterwards (in its own frame)."
  (loop for n below count do (func-type-identity (tid-numbered-type n)))
  (values))

(defun tid-interned-count ()
  (hash-table-count wasm-protocol::*identity-groups*))

(defun tid-cons-until (test)
  "Make garbage until TEST holds: true, or NIL after 30 s."
  (loop with deadline = (+ (get-universal-time) 30)
        with junk = nil
        thereis (funcall test)
        while (< (get-universal-time) deadline)
        do (dotimes (i 200)
             (setf junk (make-array 10000 :initial-element i)))
           ;; read JUNK, so that no compiler drops the allocation
           (assert (vectorp junk))))

(deftest identity-table-drops-unused-types
  (let* ((text "(module (type $a (struct (field f32 f32 f64))) (type $b (struct (field (ref null $a)))) (rec (type $c (struct (field (ref null $d) f32))) (type $d (array (ref null $b)))))")
         (context "(module (type $a (struct (field f32 f64 f32))) (type (func (param (ref $a)))))")
         (field-user (svref (tid-ids text) 1))
         (group-member (svref (tid-ids text) 3))
         (host (flet ((identity-in (module)
                        (func-type-identity (type-def-type (second (module-types module))) module)))
                 (identity-in (m context))))
         (before (tid-interned-count)))
    (tid-intern-many 5000)
    ;; a conservative collector may keep a few
    (ok (tid-cons-until (lambda () (< (tid-interned-count) (+ before 500))))
        "types nothing references leave the table")
    (ok (eq field-user (svref (tid-ids text) 1))
        "a kept type keeps the types its fields name, so it stays the same type")
    (ok (eq group-member (svref (tid-ids text) 3))
        "a kept member keeps its whole rec group")
    (ok (eq host (svref (tid-ids context) 1))
        "a kept host function type keeps the types it names")))

;;; Errors

(deftest identity-errors
  (let ((before (tid-ids "(module (type $a (struct)) (type $b (struct (field (ref null $a)))))")))
    (ok (equal "unknown type"
               (tid-error-message (lambda () (tid-ids "(module (type $s (struct (field (ref 9)))))"))))
        "a reference out of range: wasm-validation-error")
    (ok (equal "unknown type"
               (tid-error-message (lambda () (tid-ids "(module (type $a (struct)) (type $b (struct (field (ref null $a)) (field (ref 7)))))"))))
        "in a later type")
    (ok (equal "unknown type"
               (tid-error-message
                (lambda () (module-type-identities
                            (vector (third (module-types (m "(module (type $a (struct)) (type $b (struct)) (type $c (struct (field (ref $b)))))"))))))))
        "a type-def vector that lacks a referenced type")
    (ok (every #'eq before (tid-ids "(module (type $a (struct)) (type $b (struct (field (ref null $a)))))"))
        "a later valid module interns the same identities")))
