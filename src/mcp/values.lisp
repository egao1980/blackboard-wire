(in-package #:blackboard-wire/mcp)

;;; Section keys and values as text.
;;;
;;; A key is a keyword. On the wire it is its name in lower case without the
;;; colon: :COLLAB/TASKS is "collab/tasks". One key has one spelling, so that
;;; a gate that looks at the key cannot be passed with another one; a keyword
;;; that has no such spelling (:|Mixed|, a space) does not cross.
;;;
;;; A value is the text of one S-expression, read with SAFE-READ-SEXP: nothing
;;; is evaluated. Numbers, characters, strings, keywords, T, NIL, conses and
;;; vectors cross; another symbol, a hash table, an object does not. A writer
;;; for this belongs in sexp-protocol (egao1980/serdes-protocol#53).

(defconstant +max-key-length+ 256)

(defconstant +max-value-depth+ 200)

(defconstant +max-value-nodes+ 1000000
  "More conses and vector elements than this in one value are refused; a
   circular list ends here.")

(defun %key-name-p (name)
  "True when NAME is the wire spelling of a key."
  (and (stringp name)
       (<= 1 (length name) +max-key-length+)
       (char/= #\: (char name 0))
       (every (lambda (char)
                (and (graphic-char-p char) (char/= #\Space char)))
              name)
       (string= name (string-downcase (string-upcase name)))))

(defun section-key-name (key)
  "The wire spelling of the section key KEY, or NIL when it has none."
  (when (keywordp key)
    (let ((name (string-downcase (symbol-name key))))
      (and (%key-name-p name)
           (string= (string-upcase name) (symbol-name key))
           name))))

(defun %require-key-name (key)
  (or (section-key-name key)
      (error 'wire-value-error
             :message (format nil "~S is not a section key another process can name"
                              key))))

(defun %check-value (value)
  "Signal WIRE-VALUE-ERROR unless VALUE reads back from its text."
  (let ((nodes 0))
    (labels ((refuse (why)
               (error 'wire-value-error
                      :message (format nil "a section value with ~A does not cross the wire"
                                       why)))
             (node (x depth)
               (when (> (incf nodes) +max-value-nodes+)
                 (refuse "too many parts, or a circle,"))
               (walk x depth))
             (walk (x depth)
               (when (> depth +max-value-depth+)
                 (refuse "deep nesting"))
               (typecase x
                 ((or null keyword (eql t) rational float character string
                      bit-vector))
                 (cons (loop for tail = x then (cdr tail)
                             while (consp tail)
                             do (node (car tail) (1+ depth))
                             finally (when tail (walk tail depth))))
                 (vector (loop for element across x
                               do (node element (1+ depth))))
                 (t (refuse (format nil "a ~(~A~)"
                                    (let ((type (type-of x)))
                                      (if (consp type) (first type) type))))))))
      (walk value 0))))

(defun section-value-text (value)
  "The text VALUE has on the wire, as in the answer of op read: one
   S-expression. WIRE-VALUE-ERROR when VALUE does not read back from it."
  (%check-value value)
  (with-standard-io-syntax
      (let ((*print-readably* nil)
            (*print-pretty* nil)
            (*read-eval* nil))
        (prin1-to-string value))))

(defun parse-section-value (text)
  "The value TEXT is the spelling of. Interns the keywords in it, so the
   serving side calls it only for a write that is permitted."
  (flet ((bad (why)
           (error 'wire-value-error
                  :message (format nil "the text of a section value ~A" why))))
    (unless (stringp text)
      (bad "is not a string"))
    (handler-case
        (with-input-from-string (in text)
          (prog1 (sexp-protocol:safe-read-sexp
                  in
                  :max-depth (1+ +max-value-depth+)
                  :unknown-symbol (lambda (name keywordp)
                                    (if keywordp
                                        (intern name :keyword)
                                        (error "a symbol"))))
            (unless (eq in (sexp-protocol:safe-read-sexp
                            in :eof-error-p nil :eof-value in))
              (error "a second value"))))
      (error ()
        (bad "is not one S-expression of numbers, characters, strings, keywords, T, NIL, lists and vectors")))))
