(in-package #:wasm-protocol)

;;; .wast scripts of the spec test suite.

(defparameter *wast-commands*
  '(("module" . :module) ("register" . :register) ("invoke" . :invoke) ("get" . :get)
    ("assert_return" . :assert-return) ("assert_trap" . :assert-trap)
    ("assert_exception" . :assert-exception)
    ("assert_exhaustion" . :assert-exhaustion) ("assert_malformed" . :assert-malformed)
    ("assert_invalid" . :assert-invalid) ("assert_unlinkable" . :assert-unlinkable)
    ("assert_uninstantiable" . :assert-uninstantiable)))

(defun parse-wast-module (group)
  "Values: module (or NIL), form, source octets and $id of the (module ...) GROUP,
then its variant (NIL, :definition or :instance) and, for (module instance $I $M),
the $M name. A definition reads as a module; its $id names the definition in the
script, not the module (no module name, as the wat crate). An instance has no
module."
  (let* ((*pending* '())
         (c (enter group))
         (variant (cond ((kw-p (cpeek c) "definition") (cnext c) :definition)
                        ((kw-p (cpeek c) "instance") (cnext c) :instance))))
    (if (eq variant :instance)
        (let* ((instance (opt-id c))
               (definition (opt-id c)))
          (expect-end c)
          (values nil nil nil (id-name instance) :instance (id-name definition)))
        (let* ((id (opt-id c))
               (next (cpeek c)))
          (cond ((or (kw-p next "binary") (kw-p next "quote"))
                 (cnext c)
                 (let ((octets (parse-strings c)))
                   (expect-end c)
                   (values nil (if (string= (tok-text next) "binary") :binary :quote)
                           octets (id-name id) variant)))
                (t (values (parse-module-body c (and (not (eq variant :definition)) id) '())
                           :text nil (id-name id) variant)))))))

(defun parse-action (group)
  (let* ((c (group-cursor group))
         (head (cnext c))
         (kind (cond ((kw-p head "invoke") :invoke)
                     ((kw-p head "get") :get)
                     (t (syntax-error-at (or head group) "unexpected token ~A: expected an action"
                                         (item-text head)))))
         (id (opt-id c))
         (name (expect-name c))
         (args (when (eq kind :invoke) (parse-wast-instrs c))))
    (expect-end c)
    (make-instance 'wast-action :kind kind :module (id-name id) :name name :args args)))

(defun parse-wast-instrs (c)
  (let ((*wast* t) (*refs* '()) (*type-uses* '()) (*wide-offsets* '()) (*labels* '()) (*func* nil))
    (let ((instrs (parse-instrs c)))
      (when *refs*
        (syntax-error-at (ref-where (first *refs*)) "unexpected identifier in a .wast value"))
      instrs)))

(defun parse-wast-results (c)
  "The expected results of an assert_return, one instruction per result. An
(either r...) is one instruction with op :EITHER whose args are the
alternatives. v128 float lanes may be NaN patterns here."
  (let ((*wast* t) (*wast-result* t) (*refs* '()) (*type-uses* '()) (*wide-offsets* '())
        (*labels* '()) (*func* nil))
    (let ((results
            (loop for item = (cnext c)
                  while item
                  append (cond ((not (grp-p item)) (unexpected item))
                               ((head-p item "either")
                                (let ((alternatives (parse-instrs (enter item))))
                                  (unless alternatives
                                    (syntax-error-at item "unexpected token ): expected a result"))
                                  (list (make-instance 'instruction :op :either
                                                                    :args alternatives))))
                               (t (parse-folded item))))))
      (when *refs*
        (syntax-error-at (ref-where (first *refs*)) "unexpected identifier in a .wast value"))
      results)))

(defun expect-group (c)
  (let ((item (cnext c)))
    (unless (grp-p item)
      (syntax-error-at (or item (cur-end c)) "unexpected token ~A: expected (" (item-text item)))
    item))

(defun parse-command (group)
  (let* ((*pending* '())
         (c (group-cursor group))
         (head (cnext c))
         (kind (and (kw-p head) (lookup-keyword (tok-text head) *wast-commands*)))
         (command (make-instance 'wast-command :kind kind
                                               :line (tok-line (grp-open group)))))
    (unless kind
      (syntax-error-at (or head group) "unknown command ~A" (item-text head)))
    (flet ((set-slot (slot value) (setf (slot-value command slot) value))
           (module-from (g &optional command-p)
             (unless (head-p g "module")
               (syntax-error-at g "unexpected token ~A: expected (module ...)"
                                (item-text (group-head g))))
             (multiple-value-bind (module form source name variant definition)
                 (parse-wast-module g)
               (when (and (eq variant :instance) (not command-p))
                 (syntax-error-at g "unexpected token instance: expected a module"))
               (setf (slot-value command 'module) module
                     (slot-value command 'module-form) form
                     (slot-value command 'module-source) source
                     (slot-value command 'module-name) name)
               (when command-p
                 (case variant
                   (:definition (setf (slot-value command 'kind) :module-definition))
                   (:instance (setf (slot-value command 'kind) :module-instance
                                    (slot-value command 'name) definition))))))
           (action-from (g)
             (let ((action (parse-action g)))
               (setf (slot-value command 'action) action
                     (slot-value command 'module-name) (wast-action-module action)))))
      (ecase kind
        (:module (module-from group t))
        (:register
         (set-slot 'name (expect-name c))
         (set-slot 'module-name (id-name (opt-id c))))
        ((:invoke :get) (action-from group))
        (:assert-return
         (action-from (expect-group c))
         (set-slot 'expected (parse-wast-results c)))
        (:assert-trap
         (let ((g (expect-group c)))
           (if (head-p g "module") (module-from g) (action-from g)))
         (set-slot 'message (expect-name c)))
        (:assert-exception
         (action-from (expect-group c)))
        (:assert-exhaustion
         (action-from (expect-group c))
         (set-slot 'message (expect-name c)))
        ((:assert-malformed :assert-invalid :assert-unlinkable :assert-uninstantiable)
         (module-from (expect-group c))
         (set-slot 'message (expect-name c))))
      (unless (member kind '(:module :invoke :get))
        (expect-end c)))
    command))

(defun read-wast (source)
  "Read the .wast script SOURCE into a list of wast-command. A script that
starts with a module field is one inline module."
  (let* ((items (lex (source-string source)))
         (*def-pos* (make-hash-table :test 'eq))
         (*pending* '())
         (c (make-cur items nil))
         (first (cpeek c)))
    (if (field-group-p first)
        (list (make-instance 'wast-command :kind :module :line (tok-line (grp-open first))
                                           :module (parse-module-items items)
                                           :module-form :text))
        (loop for item = (cnext c)
              while item
              collect (progn
                        (setf *pending* '())
                        (unless (grp-p item) (unexpected item))
                        (parse-command item))))))
