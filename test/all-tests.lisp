(in-package :rjson-tests)
(stefil:in-suite rjson-tests)

(defclass person ()
  ((first-name :initarg :first-name :initform nil)
   (last-name :initarg :last-name :initform nil)
   (email :initarg :email :initform nil)
   (best-friend :initarg :fiend :initform nil :accessor best-friend))
  (:documentation "Our greatest test class."))

(stefil:deftest nil-is-null ()
  (stefil:is (equal (rjson:encode-rjson-to-string nil)
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":null}")))

(stefil:deftest is-five ()
  (stefil:is (equal (rjson:encode-rjson-to-string 5)
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":5}")))

(stefil:deftest is-five-str ()
  (stefil:is (equal (rjson:encode-rjson-to-string "five")
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":\"five\"}")))

;;; Byte goldens: lock the encoder's output while the hot path is
;;; tuned (dispatch, xref emission). Shapes cover every fast-encode
;;; branch: plain array/object, inlined single-ref containers,
;;; multiref allocs/inits/rjref, single-ref rjconstruct (CLOS),
;;; empties, cl-json escaping, numbers.
(stefil:deftest vec-encodes-as-array ()
  (stefil:is (equal (rjson:encode-rjson-to-string #("a" "b" "c"))
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":[\"a\",\"b\",\"c\"]}")))

(stefil:deftest hash-encodes-as-object ()
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash "k1" h) 1)
    (stefil:is (equal (rjson:encode-rjson-to-string h)
		      "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":{\"k1\":1}}"))))

(stefil:deftest nested-single-ref-inlines ()
  (stefil:is (equal (rjson:encode-rjson-to-string #(#("x" "y") 7))
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":[[\"x\",\"y\"],7]}")))

(stefil:deftest shared-string-multirefs ()
  (let ((long (make-string 60 :initial-element #\z)))
    (stefil:is (equal (rjson:encode-rjson-to-string (vector long long long))
		      (format nil "{\"header\":{\"allocs\":[rjalloc(1,\"json:string\",{})],\"inits\":[rjinit(1,\"~A\")]},\"content\":[rjref(1),rjref(1),rjref(1)]}"
			      long)))))

(stefil:deftest clos-encodes-as-rjconstruct ()
  (stefil:is (equal (rjson:encode-rjson-to-string
		     (make-instance 'person :first-name "Ada" :last-name "L"
				    :email "a@x" :fiend "Bob"))
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":rjconstruct(\"rjson-tests:person\",{},{\"firstName\":\"Ada\",\"lastName\":\"L\",\"email\":\"a@x\",\"fiend\":\"Bob\"})}")))

(stefil:deftest empties-encode-bare ()
  (stefil:is (equal (rjson:encode-rjson-to-string #())
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":[]}"))
  (stefil:is (equal (rjson:encode-rjson-to-string (make-hash-table :test 'equal))
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":{}}")))

(stefil:deftest escapes-match-cl-json ()
  (stefil:is (equal (rjson:encode-rjson-to-string #("q\"q" "a
b" "tab	d"))
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":[\"q\\\"q\",\"a\\nb\",\"tab\\td\"]}")))

(stefil:deftest numbers-encode-bare ()
  (stefil:is (equal (rjson:encode-rjson-to-string #(1 -2 3.5 0))
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":[1,-2,3.5,0]}")))