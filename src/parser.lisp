(in-package #:wasm-protocol)

;;; Parser: token tree -> model. Each top-level field is parsed on its own,
;;; returning its nodes; references are collected as data and resolved after
;;; the field loop over index spaces built from the fields themselves.

(defvar *pending* '()
  "Comments waiting for the next item of the innermost container, newest first.")
(defvar *refs* '() "Deferred references of the current field, newest first.")
(defvar *type-uses* '() "Type uses with a (type x) of the current field.")
(defvar *labels* '() "Label names of the enclosing blocks, innermost first.")
(defvar *func* nil "The function whose body is being read, for local references.")
(defvar *def-pos* nil "Definition node -> its id token, for duplicate-id errors.")
(defvar *wast* nil "True while reading .wast actions and results.")

(defvar *wast-result* nil
  "True while reading the results of an assert_return: v128 float lanes may be
nan:canonical or nan:arithmetic.")

(defvar *wide-offsets* '()
  "(memarg . token) of memargs read with an offset above 2^32-1, newest first:
malformed when their memory turns out to be an i32 memory.")

(defstruct ref idx space name where func target owner)
(defstruct tu-entry use written where)
(defstruct mctx (defined nil) (start nil))

;;; Comments

(defun tok->comment (tok)
  (make-comment (if (eq (tok-kind tok) :lc) :line :block) (tok-text tok)))

(defun drain ()
  (prog1 (nreverse *pending*) (setf *pending* '())))

;;; Cursor over the items of a group

(defstruct (cur (:constructor make-cur (items end)))
  items end)

(defun group-cursor (group)
  (make-cur (grp-items group) (or (grp-close group) group)))

(defun cpeek (c)
  "The next non-comment item of C; comments on the way become pending."
  (loop for item = (car (cur-items c))
        while (and item (comment-tok-p item))
        do (push (tok->comment item) *pending*)
           (pop (cur-items c)))
  (car (cur-items c)))

(defun cnext (c)
  (prog1 (cpeek c) (pop (cur-items c))))

(defun cwhere (c)
  (or (cpeek c) (cur-end c)))

(defun item-text (item)
  (cond ((tok-p item) (tok-text item))
        ((grp-p item) "(")
        (t "end of input")))

(defun kw-p (item &optional text)
  (and (tok-p item) (eq (tok-kind item) :kw)
       (or (null text) (string= (tok-text item) text))))

(defun id-tok-p (item)
  (and (tok-p item) (eq (tok-kind item) :id)))

(defun idx-tok-p (item)
  (and (tok-p item) (member (tok-kind item) '(:num :id)) t))

(defun group-head (group)
  (find-if-not #'comment-tok-p (grp-items group)))

(defun head-p (item text)
  (and (grp-p item) (kw-p (group-head item) text)))

(defun custom-head-p (item)
  (and (grp-p item)
       (let ((head (group-head item)))
         (and (tok-p head) (eq (tok-kind head) :reserved)
              (string= (tok-text head) "@custom")))))

(defun field-group-p (item)
  (and (grp-p item)
       (or (custom-head-p item)
           (let ((head (group-head item)))
             (and (kw-p head)
                  (member (tok-text head) *field-keywords* :test #'string=)
                  t)))))

(defun unexpected (where)
  (syntax-error-at where "unexpected token ~A" (item-text (if (cur-p where) (cpeek where) where))))

(defun expect-end (c)
  (let ((item (cpeek c)))
    (when item (unexpected item))))

(defun opt-id (c)
  (when (id-tok-p (cpeek c)) (cnext c)))

(defun opt-id-raw (c)
  "An id token right at the front of C (no comment skipped), or NIL."
  (when (id-tok-p (car (cur-items c))) (pop (cur-items c))))

(defun id-name (tok)
  (and tok (tok-text tok)))

(defun enter (group)
  "A cursor over GROUP's items after its head."
  (let ((c (group-cursor group)))
    (cnext c)
    c))

(defun note-def (node id)
  (when (and id *def-pos*)
    (setf (gethash node *def-pos*) id))
  node)

;;; Strings and numbers

(defun utf-8-octets (string)
  (if (every (lambda (ch) (< (char-code ch) 128)) string)
      (map '(vector (unsigned-byte 8)) #'char-code string)
      (coerce (encoding-protocol:encode string :encoding :utf-8)
              '(vector (unsigned-byte 8)))))

(defun octets-string (octets where)
  "OCTETS decoded as strict UTF-8; malformed input is a WAT-SYNTAX-ERROR at WHERE."
  (handler-case (encoding-protocol:decode-utf-8-strict octets)
    (encoding-protocol:encoding-decode-error ()
      (syntax-error-at where "malformed UTF-8 encoding"))))

(defun string-bytes (tok)
  "The octets of string token TOK, escapes decoded."
  (let* ((text (tok-text tok))
         (n (length text))
         (out (make-array n :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (i 0))
    (flet ((bad (what) (syntax-error-at tok "malformed string: ~A" what))
           (add-octets (octets) (loop for b across octets do (vector-push-extend b out))))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   ((char= c #\\)
                    (when (>= (1+ i) n) (bad "escape at end"))
                    (let ((d (char text (1+ i))))
                      (case d
                        (#\t (vector-push-extend 9 out) (incf i 2))
                        (#\n (vector-push-extend 10 out) (incf i 2))
                        (#\r (vector-push-extend 13 out) (incf i 2))
                        (#\" (vector-push-extend 34 out) (incf i 2))
                        (#\' (vector-push-extend 39 out) (incf i 2))
                        (#\\ (vector-push-extend 92 out) (incf i 2))
                        (#\u
                         (unless (and (< (+ i 2) n) (char= (char text (+ i 2)) #\{))
                           (bad "\\u needs {"))
                         (multiple-value-bind (code end) (scan-digits text (+ i 3) 16)
                           (unless (and code (< end n) (char= (char text end) #\}))
                             (bad "bad \\u{...} escape"))
                           (unless (or (< code #xD800) (<= #xE000 code #x10FFFF))
                             (bad "\\u{...} is not a Unicode scalar value"))
                           (if (< code 128)
                               (vector-push-extend code out)
                               (add-octets (utf-8-octets (encoding-protocol:code-point-string code))))
                           (setf i (1+ end))))
                        (t
                         (let ((hi (digit-char-p d 16))
                               (lo (and (< (+ i 2) n) (digit-char-p (char text (+ i 2)) 16))))
                           (unless (and hi lo) (bad "unknown escape"))
                           (vector-push-extend (+ (* 16 hi) lo) out)
                           (incf i 3))))))
                   ((< (char-code c) 128)
                    (vector-push-extend (char-code c) out)
                    (incf i))
                   (t
                    ;; a run of non-ASCII characters, encoded together so a UTF-16
                    ;; surrogate pair (ABCL) stays one code point
                    (let ((end (or (position-if (lambda (ch) (< (char-code ch) 128)) text :start i) n)))
                      (add-octets (utf-8-octets (subseq text i end)))
                      (setf i end)))))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun string-tok-p (item)
  (and (tok-p item) (eq (tok-kind item) :str)))

(defun expect-string (c)
  (let ((item (cnext c)))
    (unless (string-tok-p item)
      (syntax-error-at (or item (cur-end c)) "expected a string, got ~A" (item-text item)))
    (string-bytes item)))

(defun expect-name (c)
  (let ((item (cpeek c)))
    (octets-string (expect-string c) item)))

(defun concat-octets (list)
  (let ((out (make-array (reduce #'+ list :key #'length) :element-type '(unsigned-byte 8)))
        (i 0))
    (dolist (v list out)
      (replace out v :start1 i)
      (incf i (length v)))))

(defun parse-strings (c)
  (concat-octets (loop while (string-tok-p (cpeek c)) collect (expect-string c))))

(defun parse-u32 (c)
  (let ((item (cnext c)))
    (unless (and (tok-p item) (eq (tok-kind item) :num))
      (syntax-error-at (or item (cur-end c)) "expected a number, got ~A" (item-text item)))
    (or (parse-u32-text (tok-text item))
        (syntax-error-at item "i32 constant out of range: ~A" (tok-text item)))))

(defun parse-u64 (c)
  (let ((item (cnext c)))
    (unless (and (tok-p item) (eq (tok-kind item) :num))
      (syntax-error-at (or item (cur-end c)) "expected a number, got ~A" (item-text item)))
    (or (parse-u64-text (tok-text item))
        (syntax-error-at item "i64 constant out of range: ~A" (tok-text item)))))

;;; Types

(defun parse-heap-type (c)
  "A heap type: an abstract one (a keyword of *HEAP-TYPES*), or a type index (an
idx resolved in the type space)."
  (let ((item (cpeek c)))
    (cond ((and (kw-p item) (lookup-keyword (tok-text item) *heap-types*))
           (cnext c)
           (lookup-keyword (tok-text item) *heap-types*))
          ((idx-tok-p item) (parse-idx c :type))
          (t (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected a heap type"
                              (item-text item))))))

(defun parse-ref-type-group (group)
  "The ref type of the (ref null? heaptype) GROUP."
  (let* ((gc (enter group))
         (nullable (when (kw-p (cpeek gc) "null") (cnext gc) t))
         (heap (parse-heap-type gc)))
    (expect-end gc)
    (make-instance 'ref-type :nullable nullable :heap-type heap)))

(defun parse-val-type (c &optional (table *val-types*))
  "A value type from C: a (ref ...) group, a shorthand reference type, or a
keyword of TABLE."
  (let ((item (cnext c)))
    (cond ((head-p item "ref") (parse-ref-type-group item))
          ((and (kw-p item) (lookup-keyword (tok-text item) *ref-shorthands*))
           (make-instance 'ref-type :nullable t
                                    :heap-type (lookup-keyword (tok-text item) *ref-shorthands*)))
          (t
           (let ((designator (and (kw-p item) (lookup-keyword (tok-text item) table))))
             (unless designator
               (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected a value type"
                                (item-text item)))
             (make-val-type designator))))))

(defparameter *ref-types* '(("funcref" . :funcref) ("externref" . :externref)))

(defun ref-type-kw-p (item)
  "ITEM starts a reference type: a shorthand such as funcref or anyref, or a
(ref ...) group."
  (or (and (kw-p item) (lookup-keyword (tok-text item) *ref-shorthands*) t)
      (head-p item "ref")))

(defun parse-ref-type (c)
  "A reference type from C: a shorthand or a (ref ...) group."
  (let ((item (cpeek c)))
    (unless (ref-type-kw-p item)
      (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected a reference type"
                       (item-text item)))
    (parse-val-type c)))

(defun parse-params-results (c names)
  (let ((params '()) (results '()))
    (loop while (head-p (cpeek c) "param")
          do (let* ((gc (enter (cnext c)))
                    (id (opt-id gc)))
               (if id
                   (progn
                     (unless names
                       (syntax-error-at id "unexpected token $~A: named parameter" (tok-text id)))
                     (push (cons (tok-text id) (parse-val-type gc)) params)
                     (expect-end gc))
                   (loop while (cpeek gc)
                         do (push (cons nil (parse-val-type gc)) params)))))
    (loop while (head-p (cpeek c) "result")
          do (let ((gc (enter (cnext c))))
               (loop while (cpeek gc) do (push (parse-val-type gc) results))))
    (values (nreverse params) (nreverse results))))

(defun parse-type-use (c &key names)
  (let ((start (cwhere c))
        (index nil))
    (when (head-p (cpeek c) "type")
      (let ((gc (enter (cnext c))))
        (setf index (parse-idx gc :type))
        (expect-end gc)))
    (multiple-value-bind (params results) (parse-params-results c names)
      (let ((use (make-instance 'type-use :index index :params params :results results)))
        (when index
          (push (make-tu-entry :use use :written (or params results) :where start)
                *type-uses*))
        use))))

(defun parse-locals (c)
  (let ((locals '()))
    (loop while (head-p (cpeek c) "local")
          do (let* ((gc (enter (cnext c)))
                    (id (opt-id gc)))
               (if id
                   (progn (push (cons (tok-text id) (parse-val-type gc)) locals)
                          (expect-end gc))
                   (loop while (cpeek gc)
                         do (push (cons nil (parse-val-type gc)) locals)))))
    (nreverse locals)))

(defun opt-address-type (c)
  "The address type written after a memory or table id (i64 or i32), :i32 when none."
  (let ((item (cpeek c)))
    (cond ((kw-p item "i64") (cnext c) :i64)
          ((kw-p item "i32") (cnext c) :i32)
          (t :i32))))

(defun parse-limits (c &optional (address-type :i32) table)
  "Limits with ADDRESS-TYPE. The text format reads u64 bounds for every memory
and table (WebAssembly 3.0): the validator refuses a size past the address
type's range (\"memory size\", \"table size\"). TABLE is accepted for callers."
  (declare (ignore table))
  (let* ((minimum (parse-u64 c))
         (maximum (when (and (tok-p (cpeek c)) (eq (tok-kind (cpeek c)) :num))
                    (parse-u64 c))))
    (make-instance 'limits :minimum minimum :maximum maximum
                           :address-type address-type)))

(defun parse-global-type (c)
  (if (head-p (cpeek c) "mut")
      (let* ((gc (enter (cnext c)))
             (type (parse-val-type gc)))
        (expect-end gc)
        (values type t))
      (values (parse-val-type c) nil)))

;;; References

(defun idx-from-tok (tok space)
  (if (eq (tok-kind tok) :num)
      (make-idx (or (parse-u32-text (tok-text tok))
                    (syntax-error-at tok "malformed index ~A" (tok-text tok))))
      (let ((idx (make-idx nil :name (tok-text tok))))
        (push (make-ref :idx idx :space space :name (tok-text tok) :where tok :func *func*)
              *refs*)
        idx)))

(defun parse-idx (c space)
  (let ((item (cnext c)))
    (unless (idx-tok-p item)
      (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected an index"
                       (item-text item)))
    (idx-from-tok item space)))

(defun opt-idx (c space)
  (when (idx-tok-p (cpeek c)) (parse-idx c space)))

(defun parse-label (c)
  (let ((item (cnext c)))
    (unless (idx-tok-p item)
      (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected a label"
                       (item-text item)))
    (if (eq (tok-kind item) :num)
        (idx-from-tok item :label)
        (let* ((name (tok-text item))
               (depth (position name *labels* :test #'equal)))
          (if depth
              (make-idx depth :name name)
              (let ((idx (make-idx nil :name name)))
                (push (make-ref :idx idx :space :label :name name :where item) *refs*)
                idx))))))

(defun target-idx (node name space)
  "An idx to definition NODE in SPACE, resolved to its position later."
  (let ((idx (make-idx nil :name name)))
    (push (make-ref :idx idx :space space :name name :target node) *refs*)
    idx))

;;; Instructions

(defun find-op-or-fail (tok)
  (let ((info (find-op (tok-text tok))))
    (when (or (null info)
              (and (eq (op-info-imm info) :ref-extern) (not *wast*))
              (and (eq (op-info-imm info) :wast-pattern) (not *wast-result*)))
      (syntax-error-at tok "unknown operator ~A" (tok-text tok)))
    info))

(defun mark-source (node where &optional operands)
  "NODE, remembering that it was written at WHERE (see SOURCE-MARK)."
  (multiple-value-bind (line column) (position-of where)
    (when (or line operands)
      (setf (node-source node) (make-source-mark line column operands))))
  node)

(defun make-instr (info args &optional comments)
  (make-instance 'instruction :op (op-info-keyword info) :args args :comments comments))

(defun parse-instrs (c &optional stops)
  "Instructions from C until it is empty or, at this level, a keyword in STOPS.
Values: the instructions and the stop token (NIL when C ran out)."
  (let ((out '()))
    (loop
      (let ((item (cpeek c)))
        (cond ((null item) (return (values (nreverse out) nil)))
              ((grp-p item)
               (cnext c)
               (dolist (insn (parse-folded item)) (push insn out)))
              ((and stops (kw-p item) (member (tok-text item) stops :test #'string=))
               (cnext c)
               (return (values (nreverse out) item)))
              ((kw-p item)
               (cnext c)
               (push (mark-source (parse-flat item c) item :plain) out))
              (t (unexpected item)))))))

(defun check-end-label (c label)
  (let ((id (opt-id-raw c)))
    (when (and id (not (equal (tok-text id) label)))
      (syntax-error-at id "mismatching label $~A" (tok-text id)))))

(defparameter *catch-kinds*
  '(("catch" . :catch) ("catch_ref" . :catch_ref)
    ("catch_all" . :catch_all) ("catch_all_ref" . :catch_all_ref))
  "The catch clauses of try_table.")

(defun opt-block-type (use)
  "USE, or NIL when it has no index, params or results (try_table without a
block type)."
  (and (or (type-use-index use) (type-use-params use) (type-use-results use)) use))

(defun parse-catches (c)
  "The catch clauses at C: lists (KIND TAG-IDX LABEL-IDX) or (KIND LABEL-IDX),
in written order. Labels resolve in the context of *LABELS* as it is: outside
the try_table."
  (loop for item = (cpeek c)
        for kind = (and (grp-p item) (kw-p (group-head item))
                        (lookup-keyword (tok-text (group-head item)) *catch-kinds*))
        while kind
        collect (let ((gc (enter (cnext c))))
                  (prog1 (if (member kind '(:catch :catch_ref))
                             (let ((tag (parse-idx gc :tag)))
                               (list kind tag (parse-label gc)))
                             (list kind (parse-label gc)))
                    (expect-end gc)))))

(defun parse-flat (tok c)
  (let ((leading (drain))
        (info (find-op-or-fail tok)))
    (case (op-info-imm info)
      ((:block :loop)
       (let (label bt body trailing)
         (let ((*pending* '()))
           (setf label (id-name (opt-id c))
                 bt (parse-type-use c))
           (multiple-value-bind (instrs stop)
               (let ((*labels* (cons label *labels*))) (parse-instrs c '("end")))
             (unless stop (syntax-error-at (cur-end c) "missing end"))
             (setf body instrs trailing (drain))))
         (check-end-label c label)
         (make-instance 'instruction :op (op-info-keyword info) :label label :block-type bt
                                     :body body :comments leading :trailing-comments trailing)))
      (:try-table
       (let (label bt catches body trailing)
         (let ((*pending* '()))
           (setf label (id-name (opt-id c))
                 bt (opt-block-type (parse-type-use c))
                 catches (parse-catches c))
           (multiple-value-bind (instrs stop)
               (let ((*labels* (cons label *labels*))) (parse-instrs c '("end")))
             (unless stop (syntax-error-at (cur-end c) "missing end"))
             (setf body instrs trailing (drain))))
         (check-end-label c label)
         (make-instance 'instruction :op :try_table :label label :block-type bt
                                     :args (list catches) :body body :comments leading
                                     :trailing-comments trailing)))
      (:if
       (let (label bt then then-trailing else else-trailing stop)
         (let ((*pending* '()))
           (setf label (id-name (opt-id c))
                 bt (parse-type-use c))
           (multiple-value-setq (then stop)
             (let ((*labels* (cons label *labels*))) (parse-instrs c '("else" "end"))))
           (setf then-trailing (drain)))
         (unless stop (syntax-error-at (cur-end c) "missing end"))
         (when (string= (tok-text stop) "else")
           (check-end-label c label)
           (let ((*pending* '()))
             (multiple-value-setq (else stop)
               (let ((*labels* (cons label *labels*))) (parse-instrs c '("end"))))
             (setf else-trailing (drain)))
           (unless stop (syntax-error-at (cur-end c) "missing end")))
         (check-end-label c label)
         (make-instance 'instruction :op :if :label label :block-type bt :body then
                                     :else else :comments leading
                                     :trailing-comments then-trailing
                                     :else-trailing-comments else-trailing)))
      (t (make-instr info (parse-immediates info c) leading)))))

(defun parse-folded (group)
  "The instructions of folded GROUP, unfolded: operands first, then the op."
  (let ((instrs (parse-folded-group group)))
    (mark-source (first (last instrs)) group (1- (length instrs)))
    instrs))

(defun parse-folded-group (group)
  "PARSE-FOLDED without the source mark of the op."
  (let ((leading (drain))
        (c (group-cursor group))
        (*pending* '()))
    (let ((head (cnext c)))
      (unless (kw-p head)
        (syntax-error-at (or head group) "unexpected token ~A: expected an instruction"
                         (item-text head)))
      (let ((info (find-op-or-fail head)))
        (case (op-info-imm info)
          ((:block :loop)
           (let* ((label (id-name (opt-id c)))
                  (bt (parse-type-use c))
                  (body (let ((*labels* (cons label *labels*))) (parse-instrs c))))
             (list (make-instance 'instruction :op (op-info-keyword info) :label label
                                               :block-type bt :body body :comments leading
                                               :trailing-comments (drain)))))
          (:try-table
           (let* ((label (id-name (opt-id c)))
                  (bt (opt-block-type (parse-type-use c)))
                  (catches (parse-catches c))
                  (body (let ((*labels* (cons label *labels*))) (parse-instrs c))))
             (list (make-instance 'instruction :op :try_table :label label
                                               :block-type bt :args (list catches)
                                               :body body :comments leading
                                               :trailing-comments (drain)))))
          (:if (parse-folded-if c leading))
          (t
           (let ((args (parse-immediates info c))
                 (operands '()))
             (loop for item = (cpeek c)
                   while item
                   do (unless (grp-p item) (unexpected item))
                      (cnext c)
                      (setf operands (revappend (parse-folded item) operands)))
             (nreverse (cons (make-instr info args (append leading (drain))) operands)))))))))

(defun parse-folded-if (c leading)
  (let* ((label (id-name (opt-id c)))
         (bt (parse-type-use c))
         (operands '())
         then then-trailing else else-trailing else-p)
    (loop for item = (cpeek c)
          while (and (grp-p item) (not (head-p item "then")))
          do (cnext c)
             (setf operands (revappend (parse-folded item) operands)))
    (let ((item (cnext c)))
      (unless (head-p item "then")
        (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected (then ...)"
                         (item-text item)))
      (let ((*pending* *pending*)
            (tc (group-cursor item)))
        (cnext tc)
        (setf then (let ((*labels* (cons label *labels*))) (parse-instrs tc))
              then-trailing (drain))))
    (setf *pending* '())
    (when (head-p (cpeek c) "else")
      (setf else-p t)
      (let ((item (cnext c)))
        (let ((*pending* *pending*)
              (ec (group-cursor item)))
          (cnext ec)
          (setf else (let ((*labels* (cons label *labels*))) (parse-instrs ec))
                else-trailing (drain))))
      (setf *pending* '()))
    (expect-end c)
    (let ((rest (drain)))
      (if else-p
          (setf else-trailing (append else-trailing rest))
          (setf then-trailing (append then-trailing rest))))
    (nreverse (cons (make-instance 'instruction :op :if :label label :block-type bt
                                                :body then :else else :comments leading
                                                :trailing-comments then-trailing
                                                :else-trailing-comments else-trailing)
                    operands))))

(defun parse-const-tok (c)
  (let ((item (cnext c)))
    (unless (and (tok-p item) (member (tok-kind item) '(:num :kw)))
      (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected a constant"
                       (item-text item)))
    item))

(defun parse-int-arg (c bits)
  (let ((tok (parse-const-tok c)))
    (or (and (eq (tok-kind tok) :num) (parse-int-const (tok-text tok) bits))
        (syntax-error-at tok "i~D constant out of range or malformed: ~A" bits (tok-text tok)))))

(defun parse-float-arg (c bits)
  (let* ((tok (parse-const-tok c))
         (text (tok-text tok)))
    (cond ((and *wast* (string= text "nan:canonical")) :nan-canonical)
          ((and *wast* (string= text "nan:arithmetic")) :nan-arithmetic)
          (t (or (parse-float-const text bits)
                 (syntax-error-at tok "f~D constant out of range or malformed: ~A" bits text))))))

(defun parse-lane (c)
  "A lane index (extract / replace lane, shuffle, lane loads and stores): an
unsigned integer below 256; the validator checks the lane count."
  (let ((item (cnext c)))
    (unless (and (tok-p item) (eq (tok-kind item) :num))
      (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected a lane index"
                       (item-text item)))
    (let ((n (parse-u32-text (tok-text item))))
      (unless (and n (< n 256))
        (syntax-error-at item "malformed lane index ~A" (tok-text item)))
      n)))

(defun parse-v128-float-lane (c bits)
  (let* ((tok (parse-const-tok c))
         (text (tok-text tok)))
    (cond ((and *wast-result* (string= text "nan:canonical")) :nan-canonical)
          ((and *wast-result* (string= text "nan:arithmetic")) :nan-arithmetic)
          (t (or (parse-float-const text bits)
                 (syntax-error-at tok "f~D constant out of range or malformed: ~A" bits text))))))

(defun v128-pack (lanes width)
  "One unsigned integer of LANES (integers, signed or unsigned), lane 0 in the
low bits."
  (loop for lane in lanes
        for shift from 0 by width
        sum (ash (ldb (byte width 0) lane) shift)))

(defun parse-v128-const (c)
  "The args of v128.const: (BITS), one unsigned integer. A .wast result with
NaN-pattern lanes gives (BITS SHAPE LANES): BITS with 0 in the pattern lanes,
SHAPE :f32x4 or :f64x2, LANES the lane bits or :nan-canonical / :nan-arithmetic."
  (let* ((tok (cnext c))
         (shape (and (kw-p tok) (v128-shape (tok-text tok)))))
    (unless shape
      (syntax-error-at (or tok (cur-end c)) "unexpected token ~A: expected a v128 shape"
                       (item-text tok)))
    (destructuring-bind (name count width kind &rest more) shape
      (declare (ignore more))
      (let ((lanes (loop repeat count
                         collect (if kind
                                     (parse-v128-float-lane c width)
                                     (parse-int-arg c width)))))
        (if (some #'keywordp lanes)
            (list (v128-pack (substitute-if 0 #'keywordp lanes) width)
                  (intern (string-upcase name) :keyword)
                  lanes)
            (list (v128-pack lanes width)))))))

(defun lane-memory-p (c)
  "The next token of a lane load or store is its memory index: a $name, or a
number followed by another number or by offset= / align=."
  (let ((item (cpeek c)))
    (and (idx-tok-p item)
         (or (id-tok-p item)
             (let ((next (second-item c)))
               (or (and (tok-p next) (eq (tok-kind next) :num))
                   (and (kw-p next)
                        (let ((text (tok-text next)))
                          (or (eql 0 (search "offset=" text))
                              (eql 0 (search "align=" text)))))))))))

(defun prefixed-kw (c prefix)
  "The text after PREFIX of the next keyword when it starts with PREFIX."
  (let ((item (cpeek c)))
    (when (and (kw-p item)
               (> (length (tok-text item)) (length prefix))
               (string= prefix (tok-text item) :end2 (length prefix)))
      (cnext c)
      (values (subseq (tok-text item) (length prefix)) item))))

(defun parse-memarg (c info &optional (memory-p t))
  (let ((memory (or (and memory-p (opt-idx c :memory)) (make-idx 0)))
        (offset 0)
        (align (op-info-align info)))
    (multiple-value-bind (text tok) (prefixed-kw c "offset=")
      (when text
        (setf offset (or (parse-u64-text text)
                         (syntax-error-at tok "malformed offset ~A" text)))))
    (multiple-value-bind (text tok) (prefixed-kw c "align=")
      (when text
        (let ((a (parse-u64-text text)))
          (unless (and a (plusp a) (zerop (logand a (1- a))))
            (syntax-error-at tok "alignment must be a power of two: ~A" text))
          (setf align a))))
    (let ((memarg (make-instance 'memarg :offset offset :align align :memory memory)))
      memarg)))

(defun second-item (c)
  "The non-comment item after the next one."
  (cpeek c)
  (find-if-not #'comment-tok-p (cdr (cur-items c))))

(defun parse-field-idx (c owner)
  "A field index of the struct type OWNER (an idx): a number, or a $name resolved
against that struct's field names after the types are known."
  (let ((item (cnext c)))
    (unless (idx-tok-p item)
      (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected a field index"
                       (item-text item)))
    (if (eq (tok-kind item) :num)
        (idx-from-tok item :field)
        (let ((idx (make-idx nil :name (tok-text item))))
          (push (make-ref :idx idx :space :field :name (tok-text item) :where item :owner owner)
                *refs*)
          idx))))

(defun parse-immediates (info c)
  (ecase (op-info-imm info)
    (:none '())
    (:i32 (list (parse-int-arg c 32)))
    (:i64 (list (parse-int-arg c 64)))
    (:f32 (list (parse-float-arg c 32)))
    (:f64 (list (parse-float-arg c 64)))
    (:local (list (parse-idx c :local)))
    (:global (list (parse-idx c :global)))
    (:func (if (and *wast* (null (cpeek c)))
               '()
               (list (parse-idx c :func))))
    (:type (list (parse-idx c :type)))
    (:tag (list (parse-idx c :tag)))
    (:elem (list (parse-idx c :elem)))
    (:data (list (parse-idx c :data)))
    (:label (list (parse-label c)))
    (:br-table
     (let ((labels (loop while (idx-tok-p (cpeek c)) collect (parse-label c))))
       (unless labels
         (syntax-error-at (cwhere c) "unexpected token ~A: br_table needs a label"
                          (item-text (cpeek c))))
       labels))
    (:call-indirect
     (let ((table (or (opt-idx c :table) (make-idx 0))))
       (list table (parse-type-use c))))
    (:memarg (list (parse-memarg c info)))
    (:memarg-lane
     (let ((memarg (parse-memarg c info (lane-memory-p c))))
       (list memarg (parse-lane c))))
    (:v128 (parse-v128-const c))
    (:lane (list (parse-lane c)))
    (:shuffle
     (let ((lanes (loop while (let ((item (cpeek c)))
                                (and (tok-p item) (eq (tok-kind item) :num)))
                        collect (parse-lane c))))
       (unless (= 16 (length lanes))
         (syntax-error-at (cwhere c) "invalid lane length"))
       (list lanes)))
    (:select
     (let ((types '()) (written nil))
       (loop while (head-p (cpeek c) "result")
             do (setf written t)
                (let ((gc (enter (cnext c))))
                  (loop while (cpeek gc) do (push (parse-val-type gc) types))))
       (if written (list (nreverse types)) '())))
    (:heap-type (if (and *wast* (null (cpeek c)))
                    '()
                    (list (parse-heap-type c))))
    (:table (list (or (opt-idx c :table) (make-idx 0))))
    (:table-copy
     (if (idx-tok-p (cpeek c))
         (list (parse-idx c :table) (parse-idx c :table))
         (list (make-idx 0) (make-idx 0))))
    (:table-init
     (if (and (idx-tok-p (cpeek c)) (idx-tok-p (second-item c)))
         (list (parse-idx c :table) (parse-idx c :elem))
         (list (make-idx 0) (parse-idx c :elem))))
    (:memory (list (or (opt-idx c :memory) (make-idx 0))))
    (:memory-copy
     (if (idx-tok-p (cpeek c))
         (list (parse-idx c :memory) (parse-idx c :memory))
         (list (make-idx 0) (make-idx 0))))
    (:memory-init
     (if (and (idx-tok-p (cpeek c)) (idx-tok-p (second-item c)))
         (list (parse-idx c :memory) (parse-idx c :data))
         (list (make-idx 0) (parse-idx c :data))))
    (:ref-extern (if (and *wast-result* (null (cpeek c)))
                     '()
                     (list (parse-u32 c))))
    (:wast-pattern '())
    (:type-field (let ((type (parse-idx c :type)))
                   (list type (parse-field-idx c type))))
    (:type-n (let ((type (parse-idx c :type)))
               (list type (parse-u32 c))))
    (:type-data (let ((type (parse-idx c :type)))
                  (list type (parse-idx c :data))))
    (:type-elem (let ((type (parse-idx c :type)))
                  (list type (parse-idx c :elem))))
    (:type-type (let ((type (parse-idx c :type)))
                  (list type (parse-idx c :type))))
    (:ref-type (list (parse-ref-type c)))
    (:br-cast (let ((label (parse-label c)))
                (let ((rt1 (parse-ref-type c)))
                  (list label rt1 (parse-ref-type c)))))))

(defun make-ref-func (idx)
  (make-instance 'instruction :op :ref.func :args (list idx)))

;;; Fields

(defun parse-inline-exports (c)
  (loop while (head-p (cpeek c) "export")
        collect (let* ((gc (enter (cnext c)))
                       (name (expect-name gc)))
                  (expect-end gc)
                  name)))

(defun parse-inline-import (c ctx)
  (when (head-p (cpeek c) "import")
    (let* ((group (cnext c))
           (gc (enter group)))
      (when (mctx-defined ctx)
        (syntax-error-at group "import after a definition"))
      (let* ((module (expect-name gc))
             (name (expect-name gc)))
        (expect-end gc)
        (cons module name)))))

(defun make-exports (names node id kind)
  (mapcar (lambda (name)
            (make-instance 'wasm-export :name name :kind kind
                                        :index (target-idx node id kind)))
          names))

(defun make-import (import desc kind)
  (make-instance 'wasm-import :module (car import) :name (cdr import) :desc desc :kind kind))

(defun zero-offset (address-type)
  "The offset expression of an inline segment: (i32.const 0) or (i64.const 0)."
  (list (make-instance 'instruction :op (if (eq address-type :i64) :i64.const :i32.const)
                                    :args (list 0))))

(defun parse-elem-exprs (c)
  (loop for item = (cpeek c)
        while item
        collect (progn
                  (unless (grp-p item) (unexpected item))
                  (cnext c)
                  (if (head-p item "item")
                      (parse-instrs (enter item))
                      (parse-folded item)))))

(defun parse-func-idxs (c)
  (loop while (idx-tok-p (cpeek c))
        collect (list (make-ref-func (parse-idx c :func)))))

(defun parse-storage-type (c)
  "A storage type: i8, i16 (packed, fields only) or a value type."
  (let ((item (cpeek c)))
    (cond ((kw-p item "i8") (cnext c) :i8)
          ((kw-p item "i16") (cnext c) :i16)
          (t (parse-val-type c)))))

(defun parse-field-type (c name)
  "A field type named NAME: a storage type or (mut storagetype)."
  (if (head-p (cpeek c) "mut")
      (let* ((gc (enter (cnext c)))
             (storage (parse-storage-type gc)))
        (expect-end gc)
        (make-instance 'field-type :name name :storage storage :mutable t))
      (make-instance 'field-type :name name :storage (parse-storage-type c) :mutable nil)))

(defun parse-struct-fields (c)
  "The fields of a struct type: (field $x ft) one named field, (field ft*) any
number of anonymous ones. A name used twice is malformed."
  (let ((fields '())
        (names (make-hash-table :test 'equal)))
    (loop while (head-p (cpeek c) "field")
          do (let* ((gc (enter (cnext c)))
                    (id (opt-id gc)))
               (if id
                   (progn
                     (when (gethash (tok-text id) names)
                       (syntax-error-at id "duplicate field $~A" (tok-text id)))
                     (setf (gethash (tok-text id) names) t)
                     (push (parse-field-type gc (tok-text id)) fields)
                     (expect-end gc))
                   (loop while (cpeek gc)
                         do (push (parse-field-type gc nil) fields)))))
    (nreverse fields)))

(defun parse-comp-type (group)
  "The composite type of GROUP: (func ...), (struct ...) or (array ft)."
  (unless (or (head-p group "func") (head-p group "struct") (head-p group "array"))
    (syntax-error-at group "unexpected token ~A: expected (func ...), (struct ...) or (array ...)"
                     (item-text (if (grp-p group) (group-head group) group))))
  (let ((gc (enter group)))
    (prog1 (cond ((head-p group "func")
                  (multiple-value-bind (params results) (parse-params-results gc t)
                    (make-instance 'func-type :params params :results results)))
                 ((head-p group "struct")
                  (make-instance 'struct-type :fields (parse-struct-fields gc)))
                 (t (make-instance 'array-type :field (parse-field-type gc nil))))
      (expect-end gc))))

(defun parse-sub-type (group)
  "Values: final, supertypes (a list of idx) and the composite type of GROUP, a
(sub final? idx* comptype) or a bare composite type (final, no supertypes)."
  (if (head-p group "sub")
      (let* ((gc (enter group))
             (final (when (kw-p (cpeek gc) "final") (cnext gc) t))
             (supertypes (loop while (idx-tok-p (cpeek gc)) collect (parse-idx gc :type)))
             (item (cnext gc)))
        (unless (grp-p item)
          (syntax-error-at (or item (cur-end gc)) "unexpected token ~A: expected a composite type"
                           (item-text item)))
        (let ((comp (parse-comp-type item)))
          (expect-end gc)
          (values final supertypes comp)))
      (values t nil (parse-comp-type group))))

(defun parse-type-field (c)
  "(type $t? T): T a composite type (func, struct, array) or (sub final? idx*
comptype)."
  (let* ((id (opt-id c))
         (group (cnext c)))
    (unless (grp-p group)
      (syntax-error-at (or group (cur-end c)) "unexpected token ~A: expected (func ...)"
                       (item-text group)))
    (multiple-value-bind (final supertypes comp) (parse-sub-type group)
      (list (note-def (make-instance 'type-def :name (id-name id) :sig comp
                                               :final final :supertypes supertypes)
                      id)))))

(defun parse-rec-field (c)
  "(rec (type ...)*): one rec-group node; each member keeps its own comments."
  (let ((types '()))
    (loop for item = (cpeek c)
          while item
          do (unless (head-p item "type") (unexpected item))
             (let* ((leading (drain))
                    (gc (enter (cnext c)))
                    (def (first (parse-type-field gc))))
               (expect-end gc)
               (setf (slot-value def 'comments) leading
                     (slot-value def 'trailing-comments) (drain))
               (push (mark-source def item) types)))
    (list (make-instance 'rec-group :types (nreverse types)))))

(defun check-duplicate-locals (use locals where)
  (let ((names (remove nil (append (mapcar #'car (type-use-params use))
                                   (mapcar #'car locals)))))
    (when (rest names)
      (let ((counts (make-hash-table :test 'equal)))
        (dolist (name names) (incf (gethash name counts 0)))
        (let ((twice (find-if (lambda (name) (< 1 (gethash name counts))) names)))
          (when twice
            (syntax-error-at where "duplicate local $~A" twice)))))))

(defun parse-func-field (c ctx group)
  (let* ((id (opt-id c))
         (name (id-name id))
         (exports (parse-inline-exports c))
         (import (parse-inline-import c ctx)))
    (if import
        (let ((desc (note-def (make-instance 'func :name name
                                                   :type-use (parse-type-use c :names t))
                              id)))
          (cons (make-import import desc :func) (make-exports exports desc name :func)))
        (let* ((func (make-instance 'func :name name))
               (*func* func)
               (use (parse-type-use c :names t))
               (locals (parse-locals c))
               (body (let ((*labels* '())) (parse-instrs c))))
          (check-duplicate-locals use locals group)
          (setf (slot-value func 'type-use) use
                (slot-value func 'locals) locals
                (slot-value func 'body) body)
          (note-def func id)
          (cons func (make-exports exports func name :func))))))

(defun parse-table-field (c ctx)
  (let* ((id (opt-id c))
         (name (id-name id))
         (exports (parse-inline-exports c))
         (import (parse-inline-import c ctx))
         (address-type (opt-address-type c)))
    (cond
      (import
       (let* ((limits (parse-limits c address-type t))
              (desc (note-def (make-instance 'table :name name :limits limits
                                                    :ref-type (parse-val-type c *ref-types*))
                              id)))
         (cons (make-import import desc :table) (make-exports exports desc name :table))))
      ((ref-type-kw-p (cpeek c))
       (let* ((ref-type (parse-val-type c *ref-types*))
              (group (cnext c)))
         (unless (head-p group "elem")
           (syntax-error-at (or group (cur-end c)) "unexpected token ~A: expected (elem ...)"
                            (item-text group)))
         (let* ((gc (enter group))
                (func-idxs (idx-tok-p (cpeek gc)))
                (items (if func-idxs (parse-func-idxs gc) (parse-elem-exprs gc)))
                (n (length items))
                (table (note-def (make-instance 'table :name name
                                                       :limits (make-instance 'limits :minimum n
                                                                                      :maximum n
                                                                                      :address-type address-type)
                                                       :ref-type ref-type)
                                 id)))
           (expect-end gc)
           (append (list table)
                   (make-exports exports table name :table)
                   (list (make-instance 'element-segment
                                        :mode :active :table (target-idx table name :table)
                                        :offset (zero-offset address-type)
                                        :ref-type (let ((heap (ref-type-heap-type ref-type)))
                                                    (cond ((and func-idxs (keywordp heap)) (ref-func-type)) ; (elem x*) is func x*
                                                          ((keywordp heap) (make-instance 'ref-type :nullable t :heap-type heap))
                                                          (t ref-type)))
                                        :items items))))))
      (t
       (let* ((limits (parse-limits c address-type t))
              (ref-type (parse-val-type c *ref-types*))
              (init (let ((*labels* '())) (parse-instrs c)))
              (table (note-def (make-instance 'table :name name :limits limits
                                                     :ref-type ref-type :init init)
                               id)))
         (cons table (make-exports exports table name :table)))))))

(defun parse-memory-field (c ctx)
  (let* ((id (opt-id c))
         (name (id-name id))
         (exports (parse-inline-exports c))
         (import (parse-inline-import c ctx))
         (address-type (opt-address-type c)))
    (cond
      (import
       (let ((desc (note-def (make-instance 'memory :name name
                                                    :limits (parse-limits c address-type))
                             id)))
         (cons (make-import import desc :memory) (make-exports exports desc name :memory))))
      ((head-p (cpeek c) "data")
       (let* ((gc (enter (cnext c)))
              (bytes (parse-strings gc))
              (pages (ceiling (length bytes) 65536))
              (memory (note-def (make-instance 'memory :name name
                                                       :limits (make-instance 'limits
                                                                              :minimum pages
                                                                              :maximum pages
                                                                              :address-type address-type))
                                id)))
         (expect-end gc)
         (append (list memory)
                 (make-exports exports memory name :memory)
                 (list (make-instance 'data-segment :mode :active
                                                    :memory (target-idx memory name :memory)
                                                    :offset (zero-offset address-type)
                                                    :bytes bytes)))))
      (t
       (let ((memory (note-def (make-instance 'memory :name name
                                                      :limits (parse-limits c address-type))
                               id)))
         (cons memory (make-exports exports memory name :memory)))))))

(defun parse-global-field (c ctx)
  (let* ((id (opt-id c))
         (name (id-name id))
         (exports (parse-inline-exports c))
         (import (parse-inline-import c ctx)))
    (multiple-value-bind (type mutable) (parse-global-type c)
      (if import
          (let ((desc (note-def (make-instance 'global :name name :val-type type
                                                       :mutable mutable)
                                id)))
            (cons (make-import import desc :global) (make-exports exports desc name :global)))
          (let ((global (note-def (make-instance 'global :name name :val-type type
                                                         :mutable mutable
                                                         :init (let ((*labels* '()))
                                                                 (parse-instrs c)))
                                  id)))
            (cons global (make-exports exports global name :global)))))))

(defun parse-tag-field (c ctx)
  (let* ((id (opt-id c))
         (name (id-name id))
         (exports (parse-inline-exports c))
         (import (parse-inline-import c ctx))
         (tag (note-def (make-instance 'tag :name name :type-use (parse-type-use c :names t))
                        id)))
    (cons (if import (make-import import tag :tag) tag)
          (make-exports exports tag name :tag))))

(defun parse-import-field (c ctx group)
  (when (mctx-defined ctx)
    (syntax-error-at group "import after a definition"))
  (let* ((module (expect-name c))
         (name (expect-name c))
         (desc-group (cnext c))
         (head (and (grp-p desc-group) (group-head desc-group)))
         (kind (and (kw-p head)
                    (lookup-keyword (tok-text head) '(("func" . :func) ("table" . :table) ("memory" . :memory) ("global" . :global)
                                                      ("tag" . :tag))))))
    (unless kind
      (syntax-error-at (or desc-group (cur-end c)) "unexpected token ~A: expected an import description"
                       (item-text desc-group)))
    (let* ((gc (enter desc-group))
           (id (opt-id gc))
           (desc (ecase kind
                   (:func (make-instance 'func :name (id-name id)
                                               :type-use (parse-type-use gc :names t)))
                   (:table (let ((limits (parse-limits gc (opt-address-type gc) t)))
                             (make-instance 'table :name (id-name id) :limits limits
                                                   :ref-type (parse-val-type gc *ref-types*))))
                   (:memory (make-instance 'memory :name (id-name id)
                                                   :limits (parse-limits gc (opt-address-type gc))))
                   (:global (multiple-value-bind (type mutable) (parse-global-type gc)
                              (make-instance 'global :name (id-name id) :val-type type
                                                     :mutable mutable)))
                   (:tag (make-instance 'tag :name (id-name id) :type-use (parse-type-use gc :names t))))))
      (expect-end gc)
      (note-def desc id)
      (list (make-import (cons module name) desc kind)))))

(defun parse-export-field (c)
  (let* ((name (expect-name c))
         (group (cnext c))
         (head (and (grp-p group) (group-head group)))
         (kind (and (kw-p head)
                    (lookup-keyword (tok-text head) '(("func" . :func) ("table" . :table) ("memory" . :memory) ("global" . :global)
                                                      ("tag" . :tag))))))
    (unless kind
      (syntax-error-at (or group (cur-end c)) "unexpected token ~A: expected an export description"
                       (item-text group)))
    (let* ((gc (enter group))
           (index (parse-idx gc kind)))
      (expect-end gc)
      (list (make-instance 'wasm-export :name name :kind kind :index index)))))

(defun parse-start-field (c ctx group)
  (when (mctx-start ctx)
    (syntax-error-at group "multiple start sections"))
  (list (make-instance 'start :func (parse-idx c :func))))

(defun parse-offset (c)
  (let ((item (cnext c)))
    (unless (grp-p item)
      (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected an offset"
                       (item-text item)))
    (if (head-p item "offset")
        (parse-instrs (enter item))
        (parse-folded item))))

(defun ref-func-type ()
  "(ref func): the type of an element list of function indices (WebAssembly 3.0)."
  (make-instance 'ref-type :nullable nil :heap-type :func))

(defun parse-elem-field (c)
  (let* ((id (opt-id c))
         (item (cpeek c))
         (mode :passive)
         (table nil)
         (offset nil)
         (explicit-table nil))
    (cond ((kw-p item "declare")
           (cnext c)
           (setf mode :declarative))
          ((head-p item "table")
           (let ((gc (enter (cnext c))))
             (setf table (parse-idx gc :table) explicit-table t)
             (expect-end gc))
           (setf mode :active offset (parse-offset c)))
          ((and (grp-p item) (not (head-p item "item")) (not (head-p item "ref")))
           (setf mode :active table (make-idx 0) offset (parse-offset c))))
    (let ((next (cpeek c))
          ref-type items)
      (cond ((kw-p next "func")
             ;; WebAssembly 3.0: `func x*` is (ref func) (ref.func x)*
             (cnext c)
             (setf ref-type (ref-func-type) items (parse-func-idxs c)))
            ((ref-type-kw-p next)
             (setf ref-type (parse-val-type c *ref-types*) items (parse-elem-exprs c)))
            ((and (eq mode :active) (not explicit-table))
             (setf ref-type (ref-func-type) items (parse-func-idxs c)))
            (t (syntax-error-at (cwhere c) "unexpected token ~A: expected an element list"
                                (item-text next))))
      (list (note-def (make-instance 'element-segment :name (id-name id) :mode mode
                                                      :table table :offset offset
                                                      :ref-type ref-type :items items)
                      id)))))

(defun parse-data-field (c)
  (let* ((id (opt-id c))
         (item (cpeek c))
         (mode :passive)
         (memory nil)
         (offset nil))
    (cond ((head-p item "memory")
           (let ((gc (enter (cnext c))))
             (setf memory (parse-idx gc :memory))
             (expect-end gc))
           (setf mode :active offset (parse-offset c)))
          ((grp-p item)
           (setf mode :active memory (make-idx 0) offset (parse-offset c))))
    (list (note-def (make-instance 'data-segment :name (id-name id) :mode mode
                                                 :memory memory :offset offset
                                                 :bytes (parse-strings c))
                    id))))

(defun parse-custom-field (c)
  (let* ((name (expect-name c))
         (placement
           (let ((item (cpeek c)))
             (when (or (head-p item "before") (head-p item "after"))
               (cnext c)
               (let* ((gc (group-cursor item))
                      (where (cnext gc))
                      (section-tok (cnext gc))
                      (section (and (kw-p section-tok)
                                    (lookup-keyword (tok-text section-tok) *section-names*))))
                 (unless section
                   (syntax-error-at (or section-tok item) "unknown section ~A"
                                    (item-text section-tok)))
                 (expect-end gc)
                 (list (if (string= (tok-text where) "before") :before :after) section))))))
    (list (make-instance 'custom-section :name name :placement placement
                                         :bytes (parse-strings c)))))

(defun parse-field (group leading ctx)
  "The nodes of top-level field GROUP; the first takes LEADING comments."
  (let ((*pending* '())
        (c (group-cursor group)))
    (let* ((head (cnext c))
           (text (and (tok-p head) (tok-text head)))
           (nodes (cond ((custom-head-p group) (parse-custom-field c))
                        ((not (kw-p head))
                         (syntax-error-at (or head group) "unexpected token ~A: expected a module field"
                                          (item-text head)))
                        ((string= text "type") (parse-type-field c))
                        ((string= text "rec") (parse-rec-field c))
                        ((string= text "func") (parse-func-field c ctx group))
                        ((string= text "table") (parse-table-field c ctx))
                        ((string= text "memory") (parse-memory-field c ctx))
                        ((string= text "global") (parse-global-field c ctx))
                        ((string= text "tag") (parse-tag-field c ctx))
                        ((string= text "import") (parse-import-field c ctx group))
                        ((string= text "export") (parse-export-field c))
                        ((string= text "start") (parse-start-field c ctx group))
                        ((string= text "elem") (parse-elem-field c))
                        ((string= text "data") (parse-data-field c))
                        (t (syntax-error-at head "unknown module field ~A" text)))))
      (expect-end c)
      (let ((primary (first nodes)))
        (setf (slot-value primary 'comments) leading
              (slot-value primary 'trailing-comments) (drain)))
      nodes)))

(defun note-fields (ctx nodes)
  (dolist (node nodes)
    (typecase node
      ((or func table memory global tag) (setf (mctx-defined ctx) t))
      (start (setf (mctx-start ctx) t)))))

(defun ctx-for-fields (fields redefine)
  "The reader context of fields added after FIELDS. With REDEFINE the definitions
of FIELDS do not refuse an import: VALIDATE-FIELDS and REDEFINE-FIELDS do, with
their own messages (#25)."
  (let ((ctx (make-mctx)))
    (note-fields ctx fields)
    (when redefine (setf (mctx-defined ctx) nil))
    ctx))

(defun parse-module-fields (c ctx)
  "Fields from cursor C, each under a SKIP-FIELD restart.
Values: fields, references (source order), type-use entries and wide memarg
offsets (see *WIDE-OFFSETS*)."
  (let ((fields '()) (refs '()) (uses '()) (wide '()))
    (loop for item = (cpeek c)
          while item
          do (cnext c)
             (unless (grp-p item) (unexpected item))
             (let ((leading (drain)))
               (restart-case
                   (let ((*refs* '()) (*type-uses* '()) (*wide-offsets* '())
                         (*func* nil) (*labels* '()))
                     (let ((nodes (parse-field item leading ctx)))
                       (dolist (node nodes)
                         (mark-source node item))
                       (note-fields ctx nodes)
                       (setf fields (revappend nodes fields)
                             refs (append *refs* refs)
                             uses (append *type-uses* uses)
                             wide (append *wide-offsets* wide))))
                 (skip-field ()
                   :report "Drop this module field and go on with the next one."
                   nil))))
    (values (nreverse fields) (nreverse refs) (nreverse uses) (nreverse wide))))

;;; Resolution

(defun node-name (node)
  (typecase node
    (type-def (type-def-name node))
    (func (func-name node))
    (table (table-name node))
    (memory (memory-name node))
    (global (global-name node))
    (tag (tag-name node))
    (element-segment (elem-name node))
    (data-segment (data-name node))))

(defun redefinitions (old-fields new-fields)
  "The alist ((NEW . OLD) ...), in the order of NEW-FIELDS: each NEW, a named
field of NEW-FIELDS, redefines OLD, the field of OLD-FIELDS of the same class
and name. A field never redefines an import (an import is a WASM-IMPORT, not
the class of its description), and each OLD is redefined at most once: a
second NEW of that name stays a duplicate."
  (let ((replaces '()))
    (dolist (new new-fields (nreverse replaces))
      (let* ((name (node-name new))
             (old (and name
                       (find-if (lambda (old)
                                  (and (eq (class-of old) (class-of new))
                                       (equal (node-name old) name)
                                       (not (rassoc old replaces :test #'eq))))
                                old-fields))))
        (when old
          (push (cons new old) replaces))))))

(defstruct name-space
  "NODES in index order; NAMES: name -> index; PLACES: node -> index."
  (nodes (make-array 8 :adjustable t :fill-pointer 0))
  (names (make-hash-table :test 'equal))
  (places (make-hash-table :test 'eq)))

(defun index-spaces (fields)
  "EQ table: space keyword -> name-space, in field order. OWNER-NAMES keeps its
tables here too."
  (let ((spaces (make-hash-table :test 'eq)))
    (flet ((add (space node)
             (let* ((entry (or (gethash space spaces)
                               (setf (gethash space spaces) (make-name-space))))
                    (names (name-space-names entry))
                    (places (name-space-places entry))
                    (index (fill-pointer (name-space-nodes entry)))
                    (name (node-name node)))
               (when name
                 (when (gethash name names)
                   (syntax-error-at (and *def-pos* (gethash node *def-pos*))
                                    "duplicate ~(~A~) $~A" space name))
                 (setf (gethash name names) index))
               (unless (gethash node places) (setf (gethash node places) index))
               (vector-push-extend node (name-space-nodes entry)))))
      (dolist (field fields)
        (typecase field
          (type-def (add :type field))
          (rec-group (dolist (def (rec-group-types field)) (add :type def)))
          (wasm-import (add (import-kind field) (import-desc field)))
          (func (add :func field))
          (table (add :table field))
          (memory (add :memory field))
          (global (add :global field))
          (tag (add :tag field))
          (element-segment (add :elem field))
          (data-segment (add :data field)))))
    spaces))

(defun space-nodes (space spaces)
  "The nodes of SPACE, or NIL when the fields have none."
  (let ((entry (gethash space spaces)))
    (and entry (name-space-nodes entry))))

(defun owner-names (owner spaces)
  "Table: name -> index of the locals of a func or the fields of a struct type,
made once per OWNER in SPACES. A func's type use must be filled in by then: its
params shift the locals."
  (or (gethash owner spaces)
      (let ((names (make-hash-table :test 'equal)))
        (loop for name in (if (typep owner 'func)
                              (mapcar #'car (append (type-use-params (func-type-use owner))
                                                    (func-locals owner)))
                              (mapcar #'field-type-name (struct-type-fields owner)))
              for index from 0
              when (and name (not (gethash name names)))
                do (setf (gethash name names) index))
        (setf (gethash owner spaces) names))))

(defun lookup-ref (ref spaces)
  (let ((entry (gethash (ref-space ref) spaces)))
    (cond ((ref-target ref)
           (and entry (gethash (ref-target ref) (name-space-places entry))))
          ((eq (ref-space ref) :label) nil)
          ((eq (ref-space ref) :local)
           (and (ref-func ref) (gethash (ref-name ref) (owner-names (ref-func ref) spaces))))
          ((eq (ref-space ref) :field)
           (let* ((types (space-nodes :type spaces))
                  (n (idx-value (ref-owner ref)))
                  (def (and types (integerp n) (< -1 n (length types)) (aref types n)))
                  (comp (and def (type-def-type def))))
             (and (typep comp 'struct-type)
                  (gethash (ref-name ref) (owner-names comp spaces)))))
          (t (and entry (gethash (ref-name ref) (name-space-names entry)))))))

(defun index-name (space index spaces func)
  "The name the entry at INDEX of SPACE was defined with, or NIL."
  (case space
    (:label nil)
    (:local (and func
                 (car (nth index (append (type-use-params (func-type-use func))
                                         (func-locals func))))))
    (t (let ((nodes (space-nodes space spaces)))
         (and (< index (length nodes)) (node-name (aref nodes index)))))))

(defun resolve-ref (ref spaces)
  (let ((idx (ref-idx ref)))
    (setf (slot-value idx 'value)
          (or (lookup-ref ref spaces)
              (multiple-value-bind (line column) (position-of (ref-where ref))
                (restart-case
                    (error 'wat-unknown-identifier
                           :line line :column column :name (ref-name ref) :space (ref-space ref)
                           :message (format nil "unknown ~(~A~) $~A" (ref-space ref) (ref-name ref)))
                  (use-value (index)
                    :report "Use an integer index for this identifier."
                    :interactive (lambda ()
                                   (format *query-io* "Index: ")
                                   (finish-output *query-io*)
                                   (list (parse-integer (read-line *query-io*))))
                    (check-type index (integer 0))
                    ;; The unknown name would not read back: take the name of
                    ;; the entry INDEX points at, or none (printed as a number).
                    (setf (slot-value idx 'name)
                          (index-name (ref-space ref) index spaces (ref-func ref)))
                    index)))))))

(defun same-val-types-p (a b)
  "Lists A and B hold the same value types, type indices compared by value (the
names they were written with ignored)."
  (and (= (length a) (length b))
       (every (lambda (x y)
                (or (model-equal x y)
                    (and (typep x 'ref-type) (typep y 'ref-type)
                         (eq (ref-type-nullable x) (ref-type-nullable y))
                         (let ((hx (ref-type-heap-type x))
                               (hy (ref-type-heap-type y)))
                           (and (typep hx 'idx) (typep hy 'idx)
                                (eql (idx-value hx) (idx-value hy)))))))
              a b)))

(defun fill-type-use (entry spaces)
  (let* ((use (tu-entry-use entry))
         (index (idx-value (type-use-index use)))
         (types (space-nodes :type spaces))
         (def (and types (< index (length types)) (aref types index))))
    (cond ((and def (not (typep (type-def-type def) 'func-type)))
           ;; a struct or array type: the validator refuses the use
           (when (tu-entry-written entry)
             (syntax-error-at (tu-entry-where entry) "inline function type does not match its (type ~A)"
                              index)))
          (def
           (let ((sig (type-def-type def)))
             (if (tu-entry-written entry)
                 (unless (and (same-val-types-p (mapcar #'cdr (type-use-params use))
                                                (mapcar #'cdr (func-type-params sig)))
                              (same-val-types-p (type-use-results use) (func-type-results sig)))
                   (syntax-error-at (tu-entry-where entry) "inline function type does not match its (type ~A)"
                                    index))
                 (setf (slot-value use 'params)
                       (mapcar (lambda (p) (cons nil (cdr p))) (func-type-params sig))
                       (slot-value use 'results) (copy-list (func-type-results sig))))))
          ((tu-entry-written entry)
           (syntax-error-at (tu-entry-where entry) "unknown type ~A" index)))))

(defun check-wide-offsets (wide spaces)
  "Signal for an entry of WIDE whose memory is an i32 memory: its offset is not
an i32 constant. An unknown memory is left to the validator."
  (let ((memories (space-nodes :memory spaces)))
    (loop for (memarg . tok) in wide
          for k = (idx-value (memarg-memory memarg))
          for memory = (and memories (integerp k) (< k (length memories)) (aref memories k))
          when (and memory (eq :i32 (limits-address-type (memory-limits memory))))
            do (syntax-error-at tok "i32 constant out of range: ~A" (tok-text tok)))))

(defun resolve (fields refs uses &optional wide)
  "Resolve REFS and fill USES against the index spaces of FIELDS, then check
the WIDE memarg offsets against the address type of their memory. Field names
resolve after the type indices they belong to."
  (let ((spaces (index-spaces fields)))
    (dolist (ref refs)
      (unless (member (ref-space ref) '(:local :field)) (resolve-ref ref spaces)))
    (dolist (ref refs)
      (when (eq (ref-space ref) :field) (resolve-ref ref spaces)))
    (dolist (entry uses)
      (fill-type-use entry spaces))
    (dolist (ref refs)
      (when (eq (ref-space ref) :local) (resolve-ref ref spaces)))
    (check-wide-offsets wide spaces)))

;;; Modules

(defun parse-module-body (c id leading)
  "The module of the fields at cursor C, a (module ...) group entered past its
head and $ID (the id token or NIL)."
  (let ((ctx (make-mctx)))
    (multiple-value-bind (fields refs uses wide) (parse-module-fields c ctx)
      (let ((trailing (drain)))
        (resolve fields refs uses wide)
        (make-instance 'wasm-module :name (id-name id) :fields fields
                                    :comments leading :trailing-comments trailing)))))

(defun parse-module-group (group leading)
  "The module of the (module ...) GROUP."
  (let* ((*pending* '())
         (c (enter group)))
    (mark-source (parse-module-body c (opt-id c) leading) group)))

(defun parse-module-items (items)
  "The module of top-level ITEMS: one (module ...) or bare fields."
  (let ((*pending* '())
        (c (make-cur items nil)))
    (let ((first (cpeek c)))
      (cond ((head-p first "module")
             (cnext c)
             (let ((module (parse-module-group first (drain))))
               (expect-end c)
               (setf (slot-value module 'trailing-comments)
                     (append (node-trailing-comments module) (drain)))
               module))
            ((null first)
             ;; no fields at all (e.g. only comments or annotations): the empty module
             (make-instance 'wasm-module :fields '() :trailing-comments (drain)))
            ((field-group-p first)
             (multiple-value-bind (fields refs uses wide) (parse-module-fields c (make-mctx))
               (let ((trailing (drain)))
                 (resolve fields refs uses wide)
                 (make-instance 'wasm-module :fields fields :trailing-comments trailing))))
            (t (syntax-error-at (or first (cons 1 1)) "unexpected token ~A: expected a module"
                                (item-text first)))))))

;;; Sources and entry points

(defun read-octets (pathname)
  (with-open-file (in pathname :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (let ((n (read-sequence octets in)))
        (if (= n (length octets)) octets (subseq octets 0 n))))))

(defun read-stream-text (stream)
  (if (subtypep (stream-element-type stream) 'character)
      (with-output-to-string (out)
        (loop for line = (read-line stream nil nil)
              while line
              do (write-string line out) (terpri out)))
      (octets-string (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                                              :adjustable t :fill-pointer 0)))
                       (loop for b = (read-byte stream nil nil)
                             while b do (vector-push-extend b out))
                       out)
                     (cons 1 1))))

(defun source-string (source)
  "SOURCE as a string: a string, a character or octet stream, a UTF-8 octet
vector, or a pathname read as octets."
  (etypecase source
    (string source)
    (pathname (octets-string (read-octets source) (cons 1 1)))
    ((vector (unsigned-byte 8)) (octets-string source (cons 1 1)))
    (stream (read-stream-text source))))

(defun source-items (source)
  "Top-level items of SOURCE: a list is forms (FORMS-ITEMS), anything else text."
  (if (listp source)
      (forms-items source)
      (lex (source-string source))))

(defun read-wat (source)
  "Read SOURCE (string, character stream, UTF-8 octet vector, pathname, or a list
of forms as READ-WAT-FORMS takes) as a wasm-module: one (module ...) or bare
module fields."
  (let ((*def-pos* (make-hash-table :test 'eq)))
    (parse-module-items (source-items source))))

(defun read-wat-input (source &key module redefine func)
  "Read SOURCE as a module, module fields or instructions. SOURCE is WAT text (a
string, character stream, UTF-8 octet vector or pathname) or a list of forms
(see READ-WAT-FORMS).
Values: the object, its kind (:module, :fields or :instructions) and, for
fields, the redefinitions. Ids in fields and instructions resolve against
MODULE; new fields are appended after its fields. A field whose $name MODULE
already defines, in the same index space, is a duplicate (WAT-SYNTAX-ERROR)
unless REDEFINE is true and MODULE's field of that name has the same class
(func for func, global for global, ...): then the new field redefines it,
takes its index, and every reference to the name, in the field itself and in
the other fields read, resolves to that index; a redefinition adds no index.
An import is not redefined by a definition, and a name defined twice in
SOURCE is still a duplicate. The third value is the alist ((NEW . OLD) ...)
in input order, NEW the field read and OLD MODULE's field, ready for
VALIDATE-FIELDS :REPLACES; it is NIL when nothing is redefined, without
REDEFINE or MODULE, and for :module and :instructions input. FUNC, a func
node: ids of locals in instructions resolve against its params and locals.
MODULE is not modified."
  (declare (type (or null func) func))
  (read-items (source-items source) :module module :redefine redefine :func func))

(defun read-items (items &key module redefine func)
  "READ-WAT-INPUT of top-level ITEMS: tokens and groups, from text or forms."
  (declare (type (or null func) func))
  (let* ((*def-pos* (make-hash-table :test 'eq))
         (*pending* '())
         (c (make-cur items nil))
         (first (cpeek c))
         (old-fields (and module (module-fields module))))
    (cond ((head-p first "module")
           (values (parse-module-items items) :module nil))
          ((field-group-p first)
           (multiple-value-bind (fields refs uses wide)
               (parse-module-fields c (ctx-for-fields old-fields redefine))
             (let ((replaces (and redefine (redefinitions old-fields fields))))
               ;; NEW takes OLD's place, so names and inline-export targets
               ;; both resolve to OLD's index; the rest are appended.
               (resolve (merge-fields old-fields fields replaces) refs uses wide)
               (values fields :fields replaces))))
          (t
           (let ((*refs* '()) (*type-uses* '()) (*wide-offsets* '()) (*labels* '()) (*func* func))
             (let ((instrs (parse-instrs c)))
               (resolve old-fields (reverse *refs*) (reverse *type-uses*)
                        (reverse *wide-offsets*))
               (values instrs :instructions nil)))))))

(defun line-starts (src)
  "Character index where each line of SRC starts, as the lexer counts lines
(CR LF, LF and a lone CR each end one)."
  (let ((starts (list 0)) (n (length src)) (i 0))
    (loop while (< i n)
          do (let ((c (char src i)))
               (cond ((and (char= c #\Return) (< (1+ i) n) (char= (char src (1+ i)) #\Newline))
                      (incf i 2) (push i starts))
                     ((or (char= c #\Return) (char= c #\Newline))
                      (incf i) (push i starts))
                     (t (incf i)))))
    (coerce (nreverse starts) 'simple-vector)))

(defun split-wat-input (source)
  "Top-level items of SOURCE, a WAT string as a REPL gets it: a list of
(KIND START END), in order. KIND is :MODULE, :FIELD (a field group, @custom
included) or :INSTRUCTION (any other top-level token or group). START and END
are character indexes into SOURCE: an item starts at its first leading comment
and ends where the next item's leading comments start, blanks trimmed;
comments after the last item go with it. Input of comments only gives
((:COMMENT START END)); blank input NIL. Unbalanced parens, unterminated
strings and block comments signal WAT-SYNTAX-ERROR. Nothing is parsed beyond
the lexer, so an item may still fail READ-WAT-INPUT."
  (check-type source string)
  (let* ((src (coerce source 'simple-string))
         (starts (line-starts src))
         (items (lex src))
         (regions '())
         (region-start nil))
    (flet ((offset (tok)
             (+ (svref starts (1- (tok-line tok))) (1- (tok-col tok))))
           (trim-end (end)
             (loop while (and (> end 0)
                              (member (char src (1- end)) '(#\Space #\Tab #\Newline #\Return)))
                   do (decf end))
             end))
      (dolist (item items)
        (let ((start (offset (if (grp-p item) (grp-open item) item))))
          (cond ((comment-tok-p item)
                 (unless region-start (setf region-start start)))
                (t
                 (push (list (cond ((head-p item "module") :module)
                                   ((field-group-p item) :field)
                                   (t :instruction))
                             (or region-start start))
                       regions)
                 (setf region-start nil)))))
      (let ((result '())
            (end (trim-end (length src))))
        (cond ((and (null regions) region-start)
               (list (list :comment region-start end)))
              (t
               (dolist (r regions result)
                 (push (list (first r) (second r) end) result)
                 (setf end (trim-end (second r))))))))))
