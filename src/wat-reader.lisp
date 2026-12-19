(in-package #:wasm-protocol)

;;; Slice 9 (#56): the opt-in reader macro #w. The scanner only finds where
;;; one parenthesised WAT group ends (as LEX would); LEX reads the group and
;;; gives every diagnostic, so text and #w fail alike.

(defun scan-wat-group (stream)
  "The characters of the group whose ( is next on STREAM, through its matching
), as a string, and T. At end of file, or at a control character inside a
string (which LEX refuses), the characters so far and NIL."
  (let ((out (make-string-output-stream))
        (depth 0))
    (labels ((next ()
               (let ((c (read-char stream nil nil)))
                 (when c (write-char c out))
                 c))
             (peek () (peek-char nil stream nil nil))
             (done (complete)
               (return-from scan-wat-group
                 (values (get-output-stream-string out) complete)))
             (block-comment ()
               ;; after (; : pairs (; and ;) count left to right, as in LEX
               (let ((d 1))
                 (loop (let ((c (next)))
                         (cond ((null c) (done nil))
                               ((and (char= c #\() (eql (peek) #\;)) (next) (incf d))
                               ((and (char= c #\;) (eql (peek) #\))) (next)
                                (when (zerop (decf d)) (return))))))))
             (wat-string ()
               (loop (let ((c (next)))
                       (cond ((null c) (done nil))
                             ((char= c #\") (return))
                             ((char= c #\\) (unless (next) (done nil)))
                             ((let ((code (char-code c))) (or (< code 32) (= code 127)))
                              (done nil))))))
             (line-comment ()
               (loop for c = (peek)
                     until (or (null c) (char= c #\Newline) (char= c #\Return))
                     do (next))))
      (loop (let ((c (next)))
              (cond ((null c) (done nil))
                    ((char= c #\") (wat-string))
                    ((and (char= c #\;) (eql (peek) #\;)) (line-comment))
                    ((char= c #\()
                     (if (eql (peek) #\;)
                         (progn (next) (block-comment))
                         (incf depth)))
                    ((char= c #\))
                     (when (zerop (decf depth)) (done t)))))))))

(defun signal-wat-reader-error (stream condition)
  "Signal WAT-READER-ERROR on STREAM with CONDITION's position and message."
  (error 'wat-reader-error :stream stream
                           :line (wat-syntax-error-line condition)
                           :column (wat-syntax-error-column condition)
                           :message (wat-syntax-error-message condition)))

(defun read-wat-group (stream sub-char arg)
  "The #w dispatch function: one parenthesised WAT group from STREAM as a form."
  (declare (ignore arg))
  (unless (eql #\( (peek-char t stream nil nil))
    (error 'wat-reader-error :stream stream
                             :message (format nil "#~C needs a parenthesised WAT group" sub-char)))
  (multiple-value-bind (text complete) (scan-wat-group stream)
    (cond ((and complete *read-suppress*) nil)
          (t (let ((items (handler-case (lex text)
                            (wat-syntax-error (c) (signal-wat-reader-error stream c)))))
               (unless (and complete items (null (rest items)) (grp-p (first items)))
                 (error 'wat-reader-error :stream stream :line 1 :column 1
                                          :message "end of file in a WAT group"))
               (first (items-forms items *package* t)))))))

(defun wat-readtable (&key (readtable *readtable*) (sub-char #\w))
  "A new readtable: a copy of READTABLE (NIL: the standard readtable) where
# SUB-CHAR (#w and #W by default) reads one parenthesised WAT group as a
form (see READ-WAT-FORMS): number tokens other than plain decimal integers
stay symbols (or (:token t)), so nothing is rounded. Neither READTABLE nor
*READTABLE* is changed. Malformed text signals WAT-READER-ERROR."
  (let ((table (copy-readtable readtable)))
    (set-dispatch-macro-character #\# sub-char #'read-wat-group table)
    table))
