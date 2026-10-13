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

(stefil:deftest ps-false-encodes-as-boolean ()
  ;; Was [true,"false",true,null]: PS:FALSE fell through to cl-json,
  ;; which stringified the symbol.
  (stefil:is (equal (rjson:encode-rjson-to-string #(ps::true ps::false t nil))
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":[true,false,true,null]}")))

(stefil:deftest non-finite-floats-signal ()
  (stefil:is (handler-case (progn (rjson:encode-rjson-to-string
				   sb-ext:single-float-positive-infinity)
				  nil)
	       (error () t)))
  (stefil:is (handler-case (progn (rjson:encode-rjson-to-string
				   (sb-kernel:make-double-float #x7ff80000 0))
				  nil)
	       (error () t))))

(stefil:deftest ratios-keep-double-precision ()
  (stefil:is (equal (rjson:encode-rjson-to-string 1000000001/1000000000)
		    "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":1.000000001}")))

(stefil:deftest hash-keys-are-json-names ()
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash "a" h) 1)
    (stefil:is (equal (rjson:encode-rjson-to-string h)
		      "{\"header\":{\"allocs\":[],\"inits\":[]},\"content\":{\"a\":1}}")))
  ;; Integer keys used to emit {42:1} (invalid JSON).
  (let ((h (make-hash-table :test 'eql)))
    (setf (gethash 42 h) 1)
    (stefil:is (handler-case (progn (rjson:encode-rjson-to-string h) nil)
		 (error () t))))
  ;; :A and "a" used to emit duplicate "a" keys, dropping one value.
  (let ((h (make-hash-table :test 'eql)))
    (setf (gethash :a h) 1 (gethash "a" h) 2)
    (stefil:is (handler-case (progn (rjson:encode-rjson-to-string h) nil)
		 (error () t)))))

(stefil:deftest circular-list-signals ()
  ;; A circular list used to walk its spine in MAP until the heap
  ;; ran out; it now signals immediately.
  (let ((x (list 1 2 3)))
    (setf (cdddr x) x)
    (stefil:is (handler-case (progn (rjson:encode-rjson-to-string x) nil)
		 (error () t)))))

(stefil:deftest huge-ratio-signals-cleanly ()
  ;; (coerce ratio 'double-float) used to escape as a raw
  ;; FLOATING-POINT-OVERFLOW.
  (stefil:is (handler-case (progn (rjson:encode-rjson-to-string
				   (/ (expt 10 400) 3))
				  nil)
	       (error (e) (not (typep e 'floating-point-overflow))))))

(stefil:deftest shared-string-initializes-before-container ()
  ;; A shared long string nested in a shared container decoded as
  ;; "" because the container init copied the empty placeholder
  ;; before the string init ran. String inits now come first.
  (let* ((s (make-string 60 :initial-element #\a))
	 (v (vector s s))
	 (out (rjson:encode-rjson-to-string (vector v v)))
	 (first-init (search "rjinit" out)))
    (stefil:is (and first-init
		    (let ((quote-pos (position #\" out :start first-init))
			  (ref-pos (search "rjref" out :start2 first-init)))
		      (and quote-pos ref-pos (< quote-pos ref-pos)))))))

(stefil:deftest session-reuse-does-not-leak ()
  (let ((s (make-instance 'rjson::encoding-session)))
    (rjson:encode-rjson-to-string #(1 2) s)
    (stefil:is (equal (rjson:encode-rjson-to-string #(1 2) s)
		      (rjson:encode-rjson-to-string #(1 2))))))