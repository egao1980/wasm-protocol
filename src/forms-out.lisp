(in-package #:wasm-protocol)

;;; Slice 9 (#56): WAT as Lisp forms, the way out. A token tree (from the
;;; printer's text, or from #w) becomes forms that FORMS-ITEMS turns back into
;;; the same tokens.

(defun symbol-form (text package)
  "The symbol of PACKAGE whose token text (SYMBOL-TOKEN-TEXT) is TEXT, or NIL
when no symbol reads back as TEXT. Only a run of idchars: anything else (a
quoted id's blanks or non-ASCII letters) needs (:id ...) or (:token ...)."
  (let ((name (string-upcase text)))
    (when (and (plusp (length text))
               (every #'idchar-p text)
               (string= text (symbol-token-text name)))
      (let ((symbol (intern name package)))
        ;; NIL (CL:NIL in a package using CL) is the empty list, no symbol item
        (and symbol (string= name (symbol-name symbol)) symbol)))))

(defun symbol-or-token (text package)
  (or (symbol-form text package) (list :token text)))

(defun string-tok-form (tok)
  "A string token as a Lisp string when its octets are UTF-8 with no control
character but tab and newline, else a simple-vector of octets; a token whose
escapes do not decode stays exact as (:token \"...\")."
  (let ((octets (handler-case (string-bytes tok)
                  (wat-syntax-error () nil))))
    (if (null octets)
        (list :token (concatenate 'string "\"" (tok-text tok) "\""))
        (let ((string (if (every (lambda (b) (< b 128)) octets)
                          (map 'string #'code-char octets)
                          (handler-case (encoding-protocol:decode-utf-8-strict octets)
                            (encoding-protocol:encoding-decode-error () nil)))))
          (if (and string
                   (notany (lambda (ch)
                             (let ((code (char-code ch)))
                               (and (or (< code 32) (<= 127 code 159))
                                    (/= code 9) (/= code 10))))
                           string))
              string
              (coerce octets 'simple-vector))))))

(defun plain-decimal-p (text)
  "TEXT is the plain decimal text of an integer: 42, -7, 0; not -0, +1, 007, 1_000."
  (let ((start (if (and (> (length text) 1) (char= #\- (char text 0))) 1 0)))
    (and (< start (length text))
         (every (lambda (c) (char<= #\0 c #\9)) (subseq text start))
         (string= text (format nil "~D" (parse-integer text))))))

(defun float-width-kw (text)
  "The float width the keyword TEXT gives the constants after it, or NIL."
  (cond ((or (string= text "f32.const") (string= text "f32x4")) 32)
        ((or (string= text "f64.const") (string= text "f64x2")) 64)))

(defun width-float (text width)
  "The Lisp float of WIDTH that the float constant TEXT is, or NIL (malformed,
infinite, NaN)."
  (let ((bits (parse-float-const text width)))
    (when bits
      (let ((x (wasm-float-number (make-wasm-float (if (= width 32) :f32 :f64) bits))))
        (and (floatp x)
             (eql bits (parse-float-const (float-hex-text x) width))
             x)))))

(defun tok-form (tok package exact width)
  "TOK as a form. EXACT (#w): only plain decimal numbers become integers.
Otherwise (WAT-FORMS) number tokens are integers, or floats of WIDTH."
  (let ((text (tok-text tok)))
    (case (tok-kind tok)
      (:str (string-tok-form tok))
      (:id (or (symbol-form (concatenate 'string "$" text) package)
               (list :id text)))
      (:num
       (cond (exact (if (plain-decimal-p text)
                        (parse-integer text)
                        (symbol-or-token text package)))
             ((parse-integer-text text))
             ((and width (width-float text width)))
             (t (symbol-or-token text package))))
      (t (symbol-or-token text package)))))

(defun group-forms (group package exact)
  "The form of GROUP. A head token @x (not @custom) is no annotation here (the
lexer drops those), so it stays (:token \"@x\"): a symbol head @x is an
annotation that forms in drop."
  (let ((forms (items-forms (grp-items group) package exact))
        (head (find-if-not #'comment-tok-p (grp-items group))))
    (if (and (tok-p head)
             (> (length (tok-text head)) 1)
             (char= #\@ (char (tok-text head) 0))
             (string/= (tok-text head) "@custom"))
        (let ((pos (position head (grp-items group))))
          (append (subseq forms 0 pos)
                  (list (list :token (tok-text head)))
                  (nthcdr (1+ pos) forms)))
        forms)))

(defun items-forms (items package exact)
  "The forms of the lexer's ITEMS (tokens and groups), symbols in PACKAGE."
  (let ((width nil))
    (loop for item in items
          collect (cond ((grp-p item) (group-forms item package exact))
                        ((eq :lc (tok-kind item)) (list :comment (tok-text item)))
                        ((eq :bc (tok-kind item)) (list :block-comment (tok-text item)))
                        (t (prog1 (tok-form item package exact width)
                             (when (eq :kw (tok-kind item))
                               (let ((w (float-width-kw (tok-text item))))
                                 (when w (setf width w))))))))))

(defun not-keyword-package-p (package)
  (not (eq package (find-package "KEYWORD"))))

(defun wat-forms (object &key (style :folded) module (package *package*))
  "OBJECT (as WRITE-WAT takes it, with STYLE and MODULE) as a list of top-level
WAT items in forms: symbols interned in PACKAGE under the up-cased token text,
ids and other tokens with an upper-case letter as (:id t) / (:token t),
integers, f32/f64 constants as single-/double-floats (non-finite ones as
symbols), strings as Lisp strings or octet vectors, comments as (:comment t)
and (:block-comment t). READ-WAT-FORMS reads the result back WASM-EQUAL."
  (let ((p (find-package package)))
    (unless (and p (not-keyword-package-p p))
      (error 'type-error :datum package
                         :expected-type '(and package (satisfies not-keyword-package-p))))
    (items-forms (lex (write-wat object :style style :module module)) p nil)))
