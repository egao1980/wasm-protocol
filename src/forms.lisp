(in-package #:wasm-protocol)

;;; Slice 9 (#56): WAT as Lisp forms, the way in. Forms become the lexer's
;;; token tree (positions NIL) and go through the same parser as text.

(defun form-text (form)
  "FORM printed for a message, never signalling PRINT-NOT-READABLE."
  (let ((*print-readably* nil) (*print-escape* t) (*print-circle* t)
        (*print-length* 8) (*print-level* 3))
    (prin1-to-string form)))

(defun malformed-form (form why)
  (error 'wat-syntax-error :line nil :column nil
                           :message (format nil "malformed form ~A: ~A" (form-text form) why)))

(defun loose-tok (kind text)
  "A token made from a form: no line, no column."
  (make-tok kind text nil nil))

(defun lexer-blank-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return)))

(defun text-token (text form)
  "The one token the lexer reads from all of TEXT, or MALFORMED-FORM."
  (let ((n (length text)))
    (cond ((zerop n) (malformed-form form "no token"))
          ((every #'idchar-p text)
           ;; what LEX makes of a run of idchars, without lexing
           (multiple-value-bind (kind token-text) (classify-run text 0 n 0 nil)
             (loose-tok kind token-text)))
          ((or (lexer-blank-p (char text 0)) (lexer-blank-p (char text (1- n))))
           (malformed-form form "not exactly one token"))
          (t
           (let ((items (handler-case (lex text)
                          (wat-syntax-error () nil))))
             (if (and items (null (rest items)) (tok-p (first items))
                      (not (comment-tok-p (first items))))
                 (loose-tok (tok-kind (first items)) (tok-text (first items)))
                 (malformed-form form "not exactly one token")))))))

(defun symbol-token-text (name)
  "The token text of a symbol named NAME: NAME downcased when it has no
lower-case letter, else NAME."
  (if (some #'lower-case-p name) name (string-downcase name)))

(defun symbol-tok (symbol)
  (let ((name (symbol-name symbol)))
    (when (find-if (lambda (c) (or (lexer-blank-p c) (member c '(#\( #\) #\; #\"))))
                   name)
      (malformed-form symbol "not one token"))
    (text-token (symbol-token-text name) symbol)))

(defun float-hex-text (x)
  "The exact value of the float X as WAT hex float text."
  (multiple-value-bind (mantissa exponent sign) (integer-decode-float x)
    (format nil "~:[~;-~]0x~(~X~)p~:[~;+~]~D" (minusp sign) mantissa (>= exponent 0) exponent)))

(defun float-tok (x)
  (when (or (host-float-nan-p x) (host-float-infinite-p x))
    (malformed-form x "not a finite float"))
  (loose-tok :num (float-hex-text x)))

(defun octets-tok (octets)
  "A string token of OCTETS: printable ASCII as is, any other octet escaped."
  (loose-tok :str (with-output-to-string (s)
                    (loop for b across octets
                          do (if (and (<= 32 b 126) (/= b 34) (/= b 92))
                                 (write-char (code-char b) s)
                                 (format s "\\~(~2,'0X~)" b))))))

(defun string-form-tok (string)
  (octets-tok (handler-case (utf-8-octets string)
                (encoding-protocol:encoding-error ()
                  (malformed-form string "not encodable as UTF-8")))))

(defun vector-form-tok (vector)
  (unless (every (lambda (b) (typep b '(unsigned-byte 8))) vector)
    (malformed-form vector "a vector holds octets only"))
  (octets-tok vector))

(defun directive-tok (form)
  "The token of the directive FORM: (:id t), (:token t), (:comment t) or
(:block-comment t)."
  (destructuring-bind (head &optional (text nil textp) &rest more) form
    (unless (and textp (null more) (stringp text))
      (malformed-form form "a directive takes one string"))
    (case head
      (:id (if (plusp (length text))
               (loose-tok :id text)
               (malformed-form form "an empty id")))
      (:token (text-token text form))
      (:comment (if (find-if (lambda (c) (member c '(#\Newline #\Return))) text)
                    (malformed-form form "a line comment has no newline")
                    (loose-tok :lc text)))
      (:block-comment
       ;; TEXT balances when (;TEXT;) lexes to one block comment of TEXT
       (let ((items (handler-case (lex (concatenate 'string "(;" text ";)"))
                      (wat-syntax-error () nil))))
         (if (and items (null (rest items)) (tok-p (first items))
                  (eq :bc (tok-kind (first items)))
                  (string= text (tok-text (first items))))
             (loose-tok :bc text)
             (malformed-form form "a block comment balances its (; and ;)"))))
      (t (malformed-form form "unknown directive")))))

(defun proper-list-p (x)
  "X is a list that ends in NIL (not dotted, not circular)."
  (loop for slow = x then (cdr slow)
        for fast = x then (cddr fast)
        for first = t then nil
        do (cond ((null fast) (return t))
                 ((atom fast) (return nil))
                 ((null (cdr fast)) (return t))
                 ((atom (cdr fast)) (return nil))
                 ((and (not first) (eq slow fast)) (return nil)))))

(defun annotation-form-p (form)
  "FORM is an annotation group, (@id ...) other than (@custom ...): dropped, as
the lexer drops it from text."
  (and (consp form)
       (symbolp (first form))
       (first form)
       (not (keywordp (first form)))
       (let ((text (symbol-token-text (symbol-name (first form)))))
         (and (> (length text) 1)
              (char= #\@ (char text 0))
              (string/= text "@custom")))))

(defvar *form-words*
  '("module" "param" "result" "local" "then" "else" "end" "offset" "item" "mut" "ref" "struct"
    "array" "field" "sub" "final" "catch" "catch_ref" "catch_all" "catch_all_ref")
  "Words that head a WAT group and are neither a module field nor an instruction.")

(defvar *wat-macros* (make-hash-table :test 'eq)
  "Symbol -> expander of the macros DEFINE-WAT-MACRO defines.")

(defconstant +wat-macro-depth+ 200
  "How many macro calls may expand inside one another's expansion.")

(defvar *expanding* 0 "How many macro expansions the form being read is in.")

(defun wat-macro (form)
  "The expander of the macro call FORM, or NIL when it is none."
  (and (consp form) (symbolp (first form)) (values (gethash (first form) *wat-macros*))))

(defun wat-splice (value)
  "The items VALUE stands for: a run-time argument of WAT, or an expansion."
  (cond ((null value) '())
        ((or (atom value) (symbolp (first value))) (list value))
        (t (copy-list value))))

(defun wat-macroexpand (form)
  "The list of items the WAT form FORM stands for: while an item is a call of a
DEFINE-WAT-MACRO macro, its expansion takes its place. Calls inside the items
stay. A FORM that is no macro call gives (FORM)."
  (labels ((expand (form depth)
             (let ((expander (wat-macro form)))
               (cond ((null expander) (list form))
                     ((not (proper-list-p form)) (malformed-form form "not a proper list"))
                     ((>= depth +wat-macro-depth+)
                      (malformed-form form "macro calls expand without end"))
                     (t (mapcan (lambda (item) (expand item (1+ depth)))
                                (wat-splice (funcall expander form))))))))
    (expand form 0)))

(defun form-items (forms)
  "The items of the list FORMS, macro calls expanded, annotation groups dropped."
  (loop for form in forms
        nconc (cond ((wat-macro form)
                     (let ((*expanding* (1+ *expanding*)))
                       (when (> *expanding* +wat-macro-depth+)
                         (malformed-form form "macro calls expand without end"))
                       (form-items (wat-macroexpand form))))
                    ((annotation-form-p form) '())
                    (t (list (form-item form))))))

(defun form-item (form)
  "The token or group FORM stands for."
  (typecase form
    (null (malformed-form form "NIL is no item and () no group"))
    (symbol (symbol-tok form))
    (integer (loose-tok :num (format nil "~D" form)))
    (float (float-tok form))
    (string (string-form-tok form))
    (vector (vector-form-tok form))
    (cons
     (unless (proper-list-p form)
       (malformed-form form "not a proper list"))
     (if (keywordp (first form))
         (directive-tok form)
         (let ((group (make-grp (loose-tok :lp "("))))
           (setf (grp-items group) (form-items form)
                 (grp-close group) (loose-tok :rp ")"))
           group)))
    (t (malformed-form form "not a WAT form"))))

(defun forms-items (forms)
  "The lexer's top-level items (tokens and groups) for the list of FORMS."
  (unless (proper-list-p forms)
    (malformed-form forms "not a proper list of items"))
  (form-items forms))

(defun read-wat-forms (items &key module redefine func)
  "Read ITEMS, a list of top-level WAT items written as Lisp forms, as
READ-WAT-INPUT reads text: same keys, kinds (:module :fields :instructions) and
values. A list is a group, a list headed by a keyword a directive ((:id t),
(:token t), (:comment t), (:block-comment t)), a list headed by the name of a
DEFINE-WAT-MACRO macro its expansion, a symbol one token named by its name
(downcased when it has no lower-case letter), an integer its decimal text, a
float its exact value, a string or octet vector a WAT string. Malformed forms
signal WAT-SYNTAX-ERROR with line and column NIL. Nothing is interned, and
nothing but the macros evaluated."
  (declare (type (or null func) func))
  (read-items (forms-items items) :module module :redefine redefine :func func))

;;; The WAT macro

(defun wat-word-p (head)
  "HEAD names module, a module field keyword, an @ annotation or an instruction."
  (and (symbolp head) head (not (keywordp head))
       (let ((text (symbol-token-text (symbol-name head))))
         (or (string= text "module")
             (and (member text *field-keywords* :test #'string=) t)
             (and (plusp (length text)) (char= #\@ (char text 0)))
             (and (find-op text) t)))))

(defun wat-literal-p (arg)
  "ARG of WAT is a WAT item taken as written."
  (or (atom arg) (keywordp (first arg)) (wat-word-p (first arg)) (and (wat-macro arg) t)))

(defun define-wat-expander (name expander)
  "Make EXPANDER, a function of the whole form, the WAT macro NAME."
  (when (or (null name) (keywordp name) (wat-word-p name)
            (member (symbol-token-text (symbol-name name)) *form-words* :test #'string=))
    (error 'type-error :datum name :expected-type '(and symbol (not (satisfies wat-word-p)))))
  (setf (gethash name *wat-macros*) expander)
  name)

(defmacro define-wat-macro (name lambda-list &body body)
  "Define NAME, a symbol that is no WAT word, as a macro over WAT forms. A group
(NAME ...) in the forms READ-WAT-FORMS and WAT read, at any depth, is replaced by
what BODY returns with LAMBDA-LIST (a destructuring lambda list) bound to the
unevaluated rest of the group: one item when that is an atom or a list headed by
a symbol, otherwise a list of items spliced in, NIL for nothing. Outer calls
expand first, and expansions are expanded again. WAT text names no Lisp symbol,
so it never calls a macro. The model holds the expansion only."
  (check-type name symbol)
  (multiple-value-bind (doc body)
      (if (and (stringp (first body)) (rest body))
          (values (list (first body)) (rest body))
          (values '() body))
    (let ((form (gensym "FORM")))
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         (define-wat-expander ',name
             (lambda (,form)
               ,@doc
               (destructuring-bind ,lambda-list (rest ,form)
                 ,@body)))))))

(defmacro wat (&rest args)
  "Read WAT items written in place as forms (READ-WAT-FORMS). Leading
keyword-value pairs are options, evaluated: :module :redefine :func. Any other
argument is an item taken as written when it is an atom, a directive or a list
headed by a WAT word (module, a field keyword, an @ annotation, an
instruction); else it is Lisp code: its value is one item when an atom or a
list headed by a symbol, otherwise a list of items spliced in; NIL adds
nothing."
  (let ((keys '()) (vars '()) (vals '()))
    (loop while (and args (keywordp (first args)))
          do (unless (rest args)
               (error "~S: option ~S has no value" 'wat (first args)))
             (let ((var (gensym (symbol-name (first args)))))
               (push (pop args) keys)
               (push var vars)
               (push (pop args) vals)))
    (setf keys (nreverse keys) vars (nreverse vars) vals (nreverse vals))
    `(let ,(mapcar #'list vars vals)
       (read-wat-forms (append ,@(mapcar (lambda (arg)
                                           (if (wat-literal-p arg)
                                               `(list ',arg)
                                               `(wat-splice ,arg)))
                                         args))
                       ,@(mapcan #'list keys vars)))))
