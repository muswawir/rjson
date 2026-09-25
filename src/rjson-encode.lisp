(in-package :org.iodb.rjson)

;(declaim (optimize (debug 3)))


(defparameter *encoding-session* nil)

(defparameter *allocation-identifier* 'rjalloc
  "Javascript identifier to use as the function name for allocating an
object.

This decoder function has the following properties:
   It takes 2 arguments: the object index, and the object type
as given by RJSON-TYPE on the original object.
   It returns an allocated instance of an object of the given type.
   It side-effects into a lookup-table or something of the like so
that subsequent calls to *XREF-IDENTIFIER* return the allocated object.")

(defparameter *initialization-identifier* 'rjinit
  "Javascript identifier to use as the function name for initializing an
object once it has been allocated.

This decoder function has the following properties:
   It takes 2 arguments: the object index, and initialization data object.
   It returns the object referenced by the provided object index.
   It initializes that object with the provided initialization data object")

(defparameter *xref-identifier* 'rjref
  "Javascript identifier to use as the function name for referencing
a previously loaded object.  Takes one argument: the reference number.

The client function it describes has the following properties:
   It takes 1 argument: the object index of the object referenced.
   It should return the referenced object.")

(defparameter *construction-identifier* 'rjconstruct
  "Javascript identifier to use as the function name for constructing.

The client function it describes has the following properties:
   It takes 2 arguments: the object type to allocate and init, and
the initialization data object.
   It should return an allocated and initialized object.")

(defparameter *rjson-natural-types*
  '("json:object" "json:array" "json:string" "json:number"))

(defgeneric rjson-type (object)
  (:documentation "Returns a string RJSON type specifier as described in the spec.")
  (:method (object)              (declare (ignore object)) "json:object")
  (:method ((object string))     (declare (ignore object)) "json:string")
  (:method ((object number))     (declare (ignore object)) "json:number")
  (:method ((object hash-table)) (declare (ignore object)) "json:object")
  (:method ((object sequence))   (declare (ignore object)) "json:array")
  (:method ((object symbol))     (declare (ignore object)) "lisp:symbol")
  (:method ((object (eql t)))    (declare (ignore object)) "json:true"))

(defgeneric xref-p (object)
  (:documentation "True if the object can or should be cross-referenced while being serialized.")
  (:method (obj)          (declare (ignore obj)) t)
  (:method ((obj string))                        (< 50 (length obj)))
  (:method ((obj null))   (declare (ignore obj)) nil)
  (:method ((obj symbol)) (declare (ignore obj)) (error "Cannot encode symbol!."))
  (:method ((obj number)) (declare (ignore obj)) nil)
  (:method ((obj hash-table)) (declare (ignore obj)) t)
  (:method ((object (eql t))) (declare (ignore object)) nil)
  (:method ((object (eql 'ps::true))) (declare (ignore object)) nil)
  (:method ((object (eql 'ps:false))) (declare (ignore object)) nil))

(defgeneric represent-rjson (object)
  (:documentation
   "Given an object, returns an intermediary SEXP representation of that object.  The SEXP
form allows Javascript literals using the ARRAY and CREATE operators, lisp number objects,
and lisp string objects.  To represent an object referenced by the representation of this
object, call REPRESENT with the object as the argument."))

(defgeneric rjson-allocation-arguments (object)
  (:documentation "Returns a list of arguments passed to the rjalloc
  function along with the cross-ref tag and the type.  This can be
  used to potentially pass along identifiers and other primitives."))


(defclass encoding-session ()
  ((history        :accessor session-history
                   ;; Append-mostly table (one entry per xref-able
                   ;; object, never removed): 4x growth keeps rehash
                   ;; passes at O(log4 N) instead of O(log1.5 N),
                   ;; while small encodes (no rehash) pay nothing.
                   :initform (make-hash-table :test 'eq
                                              :rehash-size 4.0)
		   :documentation "Maps xref-able objects to history entries by
identity. EQ matches the old linear FIND exactly: every object for
which XREF-P holds (hash-tables, sequences, CLOS instances, other
non-scalar objects) compares by identity under both EQL and EQ —
numbers are never xref-able, symbols error, null is excluded.")
   (history-vector :accessor session-history-vector
                   :initform (make-array 10 :fill-pointer 0 :adjustable t)
		   :documentation "Array of history entries, indexed by reftag."))
  (:documentation "An environmental object for encoding a set of stuff to RJSON."))

(defstruct (history-entry (:conc-name entry-)
                          (:constructor %make-history-entry
                              (object reftag)))
  "One xref-able object seen during an encode. A struct, not a class:
one per xref-able object, so CLOS instances would dominate small-object
RAM; accessor names are unchanged (ENTRY-OBJECT, ENTRY-PAREN-FORM,
ENTRY-REFCOUNT, ENTRY-REFTAG)."
  (object nil :type t)
  (paren-form nil :type t)
  (refcount 0 :type fixnum)
  (reftag 0 :type fixnum))

(defun register-xref-object (session object &optional (refcount-increase 1))
  "Registers an xref"
  (declare (type (satisfies xref-p) object))
  (with-accessors ((history session-history)
		   (history-vector session-history-vector))
    session
    (let ((entry
	   ;; find the object in the history table or create a new entry.
	   ;; O(1): the old linear FIND over the vector made encoding
	   ;; N xref-able objects O(N^2) (sprof: %FIND-POSITION + EQL
	   ;; dominate shared-structure encodes).
	   (or (gethash object history)
	       (let ((entry
		      ;; 1. create the entry.
		      (%make-history-entry object (fill-pointer history-vector))))
		 ;; 2. publish it before representing: REPRESENT-RJSON
		 ;; recurses into REGISTER-XREF-OBJECT, so a cyclic
		 ;; object must find its own entry (as with the old
		 ;; push-before-represent order).
		 (vector-push-extend entry history-vector)
		 (setf (gethash object history) entry)
		 ;; 3. set the intermediary represention of it
		 (setf (entry-paren-form entry) (represent-rjson object))
		 entry))))
      (declare (type history-entry entry))
      ;; increase the refcount
      (incf (entry-refcount entry) refcount-increase)
      (values
       (entry-reftag entry)
       (eql 1 (entry-refcount entry))))))



(defun represent (object)
  "This is the function users call to generate an appropriate parenscript form with embeddded
cross-references.  This should be called instead of represent-rjson on objects in custom
represent-rjson methods."
  (if (xref-p object)
      (multiple-value-bind (object-tag)
	  (register-xref-object *encoding-session* object)
	`(rjson-xref ,object-tag))
      (represent-rjson object)))

(defmethod represent-rjson ((string string))
  string)

(defmethod represent-rjson ((number number))
  number)

(defmethod represent-rjson ((nothing null)) 
  (declare (ignore nothing))
  nil)

(defmethod represent-rjson ((true (eql t)))
  (declare (ignore true))
  t)

(defmethod represent-rjson ((true (eql 'ps::true)))
  (declare (ignore true))
  t)

(defmethod represent-rjson ((false (eql 'ps:false)))
  (declare (ignore false))
  'ps:false)

(defmethod represent-rjson((seq sequence))
  `(array ,@(map 'list #'(lambda (obj) (represent obj)) seq)))

(defmethod represent-rjson ((object hash-table))
  (let ((create-args (list)))
    (maphash #'(lambda (key value)
		 (push key create-args)
		 (push (represent value) create-args))
	     object)
    ;; LIST* (what this backquote compiles to), not APPLY of LIST:
    ;; APPLY copies the argument list into a fresh &rest list, doubling
    ;; this node's allocation (sprof: listify_rest_arg).
    `(create ,@(nreverse create-args))))

(defmethod rjson-allocation-arguments (object)
  "By default do not pass any extra arguments."
  nil)

;(defmethod rjson-type ((object string))
;  "json:string")

(defun encode-rjson (object stream &optional (session (make-instance 'encoding-session)))
  "Encodes an object in RJSON format to the given stream."
  (let* ((*encoding-session* session)
	 ;; parenscript form (intermediate representation) of the object
	 (ir-form (represent object)) 
	 ;; objects where refcount > 1 (one pass, one list)
	 (multiref-entries
	  (loop for entry across (session-history-vector session)
		when (< 1 (entry-refcount entry))
		  collect entry))
	 ;; parenscript forms for allocating multiply-referenced objects 
	 (alloc-forms (mapcar #'(lambda (entry)
				  (declare (type history-entry entry))
				  `(,*allocation-identifier* ,(entry-reftag entry)
                                                             ,(rjson-type (entry-object entry))
                                                             (create ,@(rjson-allocation-arguments (entry-object entry)))))
			      multiref-entries))
	 ;; parenscript forms for initializing multiply-referenced objects
	 (init-forms (mapcar #'(lambda (entry)
				  `(,*initialization-identifier* ,(entry-reftag entry) ,(entry-paren-form entry)))
			     multiref-entries)))
    ;; serialize the parenscript forms to 
    (fast-encode `(create
		   :header (create
			    :allocs (array ,@alloc-forms)
			    :inits (array ,@init-forms))
		   :content ,ir-form)
		 stream)))

;;;; SEXP form serializer

;;; fast-encode-* functions take a stream as the first argument and one
;;; subform LIST as the second — never &rest: APPLY into &rest copies
;;; the argument list on every node (sprof: listify_rest_arg was ~20%
;;; of encode allocation on wide arrays/objects).  *rjson-forms* stays
;;; the single dispatch table (user-extensible per doc/CONVENTIONS.md):
;;; built-in operators take the list directly, anything else keeps the
;;; old assoc + APPLY path, so user-registered encoders (called with
;;; their (stream &rest ...) convention) behave exactly as before.
(defparameter *rjson-forms*
  `((array . fast-encode-array)
    (create . fast-encode-object)
    (object . fast-encode-object)
    (rjson-xref . fast-encode-xref)))

(defun fast-encode (form stream)
  "Encodes a parenscript form into javascript-compatable notation.
This take place after the initial history bookeeping has been performed."
  (cond
    ((consp form)
     (let ((encoder (cdr (assoc (car form) *rjson-forms*))))
       (cond ((eq encoder 'fast-encode-array)
	      (fast-encode-array stream (cdr form)))
	     ((eq encoder 'fast-encode-object)
	      (fast-encode-object stream (cdr form)))
	     ((eq encoder 'fast-encode-xref)
	      (fast-encode-xref stream (cadr form)))
	     (encoder
	      (apply encoder stream (cdr form)))
	     (t (fast-encode-funcall stream (car form) (cdr form))))))
    (t (json::encode-json form stream))))

(defun fast-encode-array (stream forms)
  "Given a bunch of forms, encodes them as an array."
  (write-char #\[ stream)
  (fast-encode-comma-delimited stream forms)
  (write-char #\] stream)
  (values))

(defun fast-encode-object (stream args)
  "Encodes a Javascript object.  Args is a list of keyword arguments (i.e. (:key1 val1
:key2 val2))."
  (write-char #\{ stream)
  (loop for (name value more?) on args by #'cddr
	do
	(fast-encode name stream)
	(write-char #\: stream)
	(fast-encode value stream)
	(when more? (write-char #\, stream)))
  (write-char #\} stream)
  (values))

(defun %write-func-name (stream func-name)
  "Lowercased function-name bytes: identical output to
\(STRING-DOWNCASE (STRING FUNC-NAME)) with no intermediate copy.
SYMBOL-NAME aliases (no copy); non-symbol names take the same
STRING coercion as before, including its error behavior."
  (let ((name (typecase func-name
                (string func-name)
                (symbol (symbol-name func-name))
                (t (string func-name)))))
    (declare (type string name))
    (loop for ch across name
          do (write-char (char-downcase ch) stream)))
  (values))

(defun fast-encode-funcall (stream func-name args)
  "Encodes a function call."
  (%write-func-name stream func-name)
  (write-char #\( stream)
  (fast-encode-comma-delimited stream args)
  (write-char #\) stream)
  (values))

(defun fast-encode-comma-delimited (stream forms &optional (form-encoder #'fast-encode))
  "Encodes the list of forms, FORMS, into the output stream, STREAM, placing a comma
in between each.  The function, FORM-ENCODER, is called with 2 arguments: the form to encode
and the stream to write to."
  (loop for (value . more?) on forms
     do
       (funcall form-encoder value stream)
       (when more? (write-char #\, stream)))
  (values))

(defun fast-encode-xref (stream reftag)
  "Serializes an intermediary RJSON-XREF form into javascript."
  (let* ((entry (aref (session-history-vector *encoding-session*) reftag))
	 (type (rjson-type (entry-object entry))))
    (declare (type history-entry entry))
    (with-accessors ((refcount entry-refcount)
		     (reftag entry-reftag)
		     (object entry-object)
		     (paren-form entry-paren-form))
      entry
      ;; The funcall branches emit directly instead of building the
      ;; (rjconstruct ...) / (rjref ...) lists and re-encoding them:
      ;; byte-identical (same name bytes, parens and comma separators
      ;; as fast-encode-funcall), minus ~6 conses per referenced node.
      (cond
	((and (= 1 refcount) type (not (= 5 (mismatch "json:" type))))
	 (%write-func-name stream *construction-identifier*)
	 (write-char #\( stream)
	 (fast-encode type stream)
	 (write-char #\, stream)
	 (fast-encode-object stream (rjson-allocation-arguments object))
	 (write-char #\, stream)
	 (fast-encode paren-form stream)
	 (write-char #\) stream))
	((and (= 1 refcount))
	 (fast-encode paren-form stream))
	(t
	 (%write-func-name stream *xref-identifier*)
	 (write-char #\( stream)
	 (fast-encode reftag stream)
	 (write-char #\) stream)))
      (values))))

(defun encode-rjson-to-string (object &optional (session (make-instance 'encoding-session)))
  "Encodes an object with ENCODE-RJSON and outputs it to a string."
  (with-output-to-string (stream)
    (encode-rjson object stream session)))