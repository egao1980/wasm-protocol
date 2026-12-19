(in-package #:wasm-protocol/tests)

;;; Slice 9 (wasm-protocol#56): every module of the wg-2.0 and wg-3.0 spec
;;; suites through forms: model -> forms -> model (:folded, :flat), through the
;;; Lisp printer and reader in a fresh package, and through #w on its printed
;;; text; every quote module's source through #w reads as the text does.

(defun blank-string-p (string)
  (every (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return))) string))

(defun read-through-w (text)
  "The object #w gives for TEXT (one parenthesised group) through READ-WAT-FORMS,
or :REFUSED: a WAT-SYNTAX-ERROR (at read time or after), or text left after
the group."
  (with-scratch-package (p)
    (handler-case
        (let ((source (concatenate 'string "#w" text)))
          (multiple-value-bind (form end)
              (let ((*readtable* (wat-readtable)) (*package* p))
                (read-from-string source))
            (if (blank-string-p (subseq source end))
                (read-wat-forms (list form))
                :refused)))
      (wat-syntax-error () :refused))))

(defun read-through-text (source)
  (handler-case (read-wat source)
    (wat-syntax-error () :refused)))

(defun agree-p (a b)
  (if (or (eq a :refused) (eq b :refused))
      (and (eq a :refused) (eq b :refused))
      (wasm-equal a b)))

(defun forms-failure (mod)
  "NIL when MOD survives every forms path, else what failed."
  (with-scratch-package (p)
    (dolist (style '(:folded :flat))
      (let ((forms (wat-forms mod :style style :package p)))
        (unless (wasm-equal mod (read-wat-forms forms))
          (return-from forms-failure (format nil "~(~A~) forms" style)))
        (unless (wasm-equal mod (read-wat-forms (printed-and-read forms p)))
          (return-from forms-failure (format nil "~(~A~) forms printed and read" style))))))
  (unless (node-comments mod)
    (let ((back (read-through-w (write-wat mod))))
      (unless (and (not (eq back :refused)) (wasm-equal mod back))
        (return-from forms-failure "#w of the printed text"))))
  nil)

(defun forms-failures (path)
  "Values: the failures (line-less: module number and what) of PATH's suite
modules, and how many modules were checked."
  (let ((n 0) (failures '()))
    (handler-case
        (loop for mod in (suite-modules (read-wast path))
              for i from 0
              do (incf n)
                 (let ((failure (handler-case (forms-failure mod)
                                  (error (c) (format nil "~A" c)))))
                   (when failure (push (format nil "module ~D: ~A" i failure) failures))))
      (error (c) (push (format nil "~A" c) failures)))
    (values (reverse failures) n)))

(defun module-wrapped (octets)
  "The octets of \"(module \" OCTETS \")\"."
  (concatenate '(vector (unsigned-byte 8))
               (map 'vector #'char-code "(module ") octets (map 'vector #'char-code ")")))

(defun quote-disagreements (path)
  "Values: lines of PATH's quote modules (assert_malformed included) where #w and
the text reader disagree on \"(module SOURCE)\", and how many were compared."
  (let ((n 0) (lines '()))
    (dolist (c (read-wast path))
      (when (eq :quote (wast-command-module-form c))
        (incf n)
        (let* ((wrapped (module-wrapped (wast-command-module-source c)))
               (text (handler-case (encoding-protocol:decode-utf-8-strict wrapped)
                       (error () nil)))
               (by-text (handler-case (read-through-text wrapped)
                          (error (e) (format nil "~A" e))))
               (by-w (if text
                         (handler-case (read-through-w text)
                           (error (e) (format nil "~A" e)))
                         :refused)))
          (unless (agree-p by-text by-w)
            (push (wast-command-line c) lines)))))
    (values (reverse lines) n)))

(deftest forms-spec-2-round-trip
  (let ((total 0))
    (dolist (path (fixture-files))
      (multiple-value-bind (failures n) (forms-failures path)
        (incf total n)
        (ok (null failures) (format nil "~A: ~{~A~^; ~}" (fixture-name path)
                                    (subseq failures 0 (min 5 (length failures)))))))
    (ok (= 2657 total) (format nil "~D wg-2.0 modules through forms" total))))

(deftest forms-spec-2-quotes
  (let ((total 0))
    (dolist (path (fixture-files))
      (multiple-value-bind (lines n) (quote-disagreements path)
        (incf total n)
        (ok (null lines) (report path lines "#w and text disagree"))))
    (ok (> total 500) (format nil "~D wg-2.0 quote modules through #w" total))))

(deftest-parametrize forms-spec-3-round-trip
    ((path) :ids (spec-3-ids) :rows (spec-3-files))
  (multiple-value-bind (failures n) (forms-failures path)
    (ok (null failures) (format nil "~A (~D modules): ~{~A~^; ~}" (spec-3-name path) n
                                (subseq failures 0 (min 5 (length failures)))))))

(deftest-parametrize forms-spec-3-quotes
    ((path) :ids (spec-3-ids) :rows (spec-3-files))
  (multiple-value-bind (lines n) (quote-disagreements path)
    (ok (null lines) (format nil "~A (~D quote modules): ~A" (spec-3-name path) n
                             (report-3 path lines "#w and text disagree")))))
