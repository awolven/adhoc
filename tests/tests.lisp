;; Copyright Andrew K. Wolven 2008, 20021
;; This file is released under the GNU General Public License v3
;; See LICENSE.txt in the main directory for details

(in-package :adhoc-tests)

(5am:test smokecheck-1
  ()
  (5am:is (typep (defobject a0 ()) 'adhoc-class)))

(5am:test smokecheck-2
  ()
  (5am:is (typep (defobject a1 (a0)) 'adhoc-class)))

(5am:test inputs-1
  ()
  #+sbcl (defobject a1 (a0))
  (defobject a0 () :inputs (a))
  #+(or CCL ALLEGRO)(defobject a1 (a0))
  (let ((a1 (make-instance 'a1 'a 1)))
    (5am:is (eq (send a1 a) 1))))

(5am:test inputs-2
  ()
  #+sbcl (defobject a1 (a0))
  (defobject a0 () :inputs ((a 0)))
  #+(or CCL ALLEGRO)(defobject a1 (a0))
  (let ((a1 (make-instance 'a1)))
    (5am:is (eq (send a1 a) 0))))

#-ccl ;; ccl does not seem to support forward referenced classes
(5am:test inputs-1.5
  ()
  (let ((fwrc (intern (symbol-name (gensym)) *package*))
	(cn (intern (symbol-name (gensym)) *package*)))
    (loop while (find-class fwrc nil)
       do (setq fwrc (intern (symbol-name (gensym)) *package*)))
    (loop while (find-class cn nil)
       do (setq cn (intern (symbol-name (gensym)) *package*)))
    (eval `(defobject ,cn (,fwrc))) ;; first encountered class def with forward referenced class
    (eval `(defobject ,fwrc () :inputs (a)))
    (let ((class (find-class cn)))
      (format t "~%Finalized: ~S"
	      (class-finalized-p class))
      
      (finalize-inheritance class)
      
      (format t "~%CPL: ~S"
	      (mapcar #'class-name
		      (class-precedence-list class)))
      
      (loop for slotd in (class-slots class)
	    do (format t "~%~S: ~S"
		       (slot-definition-name slotd)
		       (class-name (class-of slotd)))))
    (eval `(let ((self (make-instance ',cn 'a 1)))
	     (5am:is (eq (the a) 1))))))
	 
(5am:test inputs-unbound-slot-1
  ()
  (defobject a1 (a0))
  (defobject a0 () :inputs (a))
  (let ((a1 (make-instance 'a1)))
    (5am:is
     (handler-case (send a1 a)
       (unbound-slot () t)
       (error () nil)))))

(5am:test inputs-unbound-slot-2
  ()
  (defobject a1 (a0))
  (defobject a0 () :inputs ((a :descending)))
  (let ((a1 (make-instance 'a1)))
    (5am:is
     (handler-case (send a1 a)
       (unbound-slot () t)
       (error () nil)))))

(5am:test inputs-unbound-slot-3
  ()
  (defobject a1 (a0))
  (defobject a0 () :inputs ((a :defaulting)))
  (let ((a1 (make-instance 'a1)))
    (5am:is
     (handler-case (send a1 a)
       (unbound-slot () t)
       (error () nil)))))

(5am:test inputs-unbound-slot-4
  ()
  (defobject a1 (a0))
  (defobject a0 () :inputs ((a :defaulting :descending)))
  (let ((a1 (make-instance 'a1)))
    (5am:is
     (handler-case (send a1 a)
       (unbound-slot () t)
       (error () nil)))))

(5am:test inputs-3
  ()
  (defobject a1 (a0))
  (defobject a0 () :inputs ((a :defaulting :descending 2)))

  (let ((a1 (make-instance 'a1)))
    (5am:is (eq 2 (send a1 a)))))

(5am:test inputs-4
  ()
  (defobject a1 (a0))
  (defobject a0 () :inputs ((a :defaulting nil :descending)))

  (let ((a1 (make-instance 'a1)))
    (5am:is (eq :descending (send a1 a)))))

(defun settable-slot-status-1 ()
  (defobject a1 ()
    :inputs
    ((a 10)
     (b (1+ (the a))))

    :attributes
    ((c (1+ (the b)))))

  (let ((self (make-instance 'a1)))
    ;; normal dependency maintenance
    (and (eq (the c) 12)
	 (progn
	   (setf (the a) 20)
	   (eq (the c) 22)))))

(5am:test settable-slot-status-1
  ()
  (5am:is (settable-slot-status-1)))

(defun settable-slot-status-2 ()
  (defobject a1 ()
    :inputs
    ((a 10)
     (b (1+ (the a))))

    :attributes
    ((c (1+ (the b)))))

  (let ((self (make-instance 'a1)))
    ;; b is :set, c is now 1
    ;; a is :set, b stays :set, c stays 1
    (and (eq (the c) 12)
	 (progn
	   (setf (the b) 0)
	   (eq (the c) 1))
	 (progn
	   (setf (the a) 20)
	   (eq (the c) 1)))))

(5am:test settable-slot-status-2
  ()
  (5am:is (settable-slot-status-2)))

(defun settable-slot-status-3 ()
  (defobject a1 ()
    :inputs
    ((a 10))

    :attributes
    ((b :modifiable (1+ (the a))))

    :attributes
    ((c (1+ (the b)))))

  (let ((self (make-instance 'a1)))
    ;; same as settable-slot-status-2 but with modifiable attribute
    ;; instead of input
    (and (eq (the c) 12)
	 (progn
	   (setf (the b) 0)
	   (eq (the c) 1))
	 (progn
	   (setf (the a) 20)
	   (eq (the c) 1)))))

(5am:test settable-slot-status-3
  ()
  (5am:is (settable-slot-status-3)))

(defun settable-slot-status-4 ()
  (defobject a1 ()
    :inputs
    ((a 10))

    :attributes
    ((b :modifiable (1+ (the a))))

    :attributes
    ((c (1+ (the b)))))

  (let ((self (make-instance 'a1)))
    ;; same basic test as settable-slot-status-1 but with modifiable attribute
    ;; in the middle instead of input and two set calls
    (and (eq (the c) 12)
	 (progn
	   (setf (the a) 0)
	   (eq (the c) 2))
	 (progn
	   (setf (the a) 20)
	   (eq (the c) 22)))))

(5am:test settable-slot-status-4
  ()
  (5am:is (settable-slot-status-4)))

(defun settable-slot-status-5 ()
  (defobject a1 ()
    :inputs
    ((z 10)
     (a (1+ (the z))))

    :attributes
    ((b (1+ (the a)))
     (c (1+ (the b)))))

  (let ((self (make-instance 'a1)))
    (and (eq (the c) 13)
	 (progn (setf (the a) 0)
		(eq (the c) 2))
	 (progn (setf (the z) 20)
		(eq (the c) 2)))))

(5am:test settable-slot-status-5
  ()
  (5am:is (settable-slot-status-5)))

(defun settable-slot-status-6 ()
  (defobject a1 ()
    :inputs
    ((z 10)
     (a (1+ (the z))))
    
    :attributes
    ((b (1+ (the a)))
     (c (1+ (the b)))))

  (let ((self (make-instance 'a1)))
    (and (eq (the c) 13)
	 (let ((self (make-instance 'a1 'a 0)))
	   (and (eq (the c) 2)
		(progn (setf (the z) 100)
		       (eq (the c) 2)))))))

(5am:test settable-slot-status-6
  ()
  (5am:is (settable-slot-status-6)))

(defun with-slots-test-1 ()
  (defobject a1 ()
    :attributes
    ((a 1) (b (1+ (the a))) (c (1+ (the b))) (d (1+ (the c)))))

  (let ((object (make-instance 'a1)))
    (with-slots (d) object
      (eq d 4))))

(5am:test with-slots-test-1
  ()
  (5am:is (with-slots-test-1)))

(5am:test inheritance-redfinition-1
  ()
  (defobject foo-bar-0 () :inputs ((a 0)))
  (defobject baz-blah-1 (foo-bar-0))
  (defobject foo-bar-0 () :inputs ((a 2)))
  (let ((bb1 (make-instance 'baz-blah-1)))
    (5am:is (eq 2 (send bb1 a)))))

(5am:test :defaulting-1
  (defobject aaa ()
    :inputs
    ((a :defaulting 4)))

  (defobject bbb ()
    :components
    ((c :type 'aaa)))

  (defobject ccc ()
    :components
    ((cb :type 'bbb)))

  (defobject ddd ()
    :components
    ((cc :type 'ccc))

    :inputs
    ((a 0)))

  (let* ((ddd (make-instance 'ddd))
	 (cc (send ddd cc))
	 (cb (send cc cb))
	 (c (send cb c)))
    (5am:is (eq 0 (send c a)))))

(5am:test :defaulting-2
  (let ((aaa (make-instance 'aaa)))
    (5am:is (eq 4 (send aaa a)))))

(5am:test descending-attribute-test-1
  ()

  #+(or CCL ALLEGRO) (defobject baz ()
    :components
    ((b2 :type 'bar)))
  
  (defobject baz2 (baz)
    
    :attributes
    ((b3 :descending 9)))
  
  #+SBCL (defobject baz ()
    :components
    ((b2 :type 'bar)))

  (defobject bar ()
    :components
    ((f1 :type 'foo)))

  (defobject foo ())
  
  (5am:is (eq 9 (send (make-instance 'baz2) b2 f1 b3))))

(5am:test unsettable-1
  ()
  (defobject foo () :inputs (one))
  (defobject bar (foo) :attributes ((one 1)))
  (let ((result (ignore-errors (make-instance 'bar 'one 2))))
    (5am:is (null result))))

;; tests needed:
;; unbind-dependent-variable tests
;; pseudo-input tests
;; descendant attribute tests
;; inheritance tests
;; - make sure attributes are shadowed properly
;; - make sure all initargs work for inputs but not for attributes
;; components tests:
;; psuedo-inputs don't work if parent attribute is an attribute
;; todo: pass "root" down through the component tree
;; todo: part/whole-defaulting possibly through the use of descendant attributes

(5am:test dependency-maintenance-1
  ()
  (defobject a0 () :inputs ((a 0)))
  (defobject a1 (a0) :attributes ((b (1+ (the a)))))
  (let ((a1 (make-instance 'a1)))
    (5am:is (and (eq (send a1 b) 1)
		 (progn (setf (slot-value a1 'a) 1)
			(eq (send a1 b) 2))))))

(defun pseudo-input-test-1 ()
  
  (defobject a0 () :inputs ((a 0)))
  (defobject a1 (a0))
  (defobject b0 ()
    :components
    ((a1 :type 'a1
	 a 2
	 b 3)))
  (let ((b0 (make-instance 'b0)))
    (and (eq 2 (send b0 a1 a))
	 (eq 3 (send b0 a1 b)))))

(5am:test pseudo-input-test-1
  ()
  (5am:is (pseudo-input-test-1)))

(defun pseudo-input-test-2 ()
  (defobject a0 ()
    :attributes
    ((a 12)))
  (defobject a1 ()
    :components
    ((an-a0 :type 'a0
	    a 13)))
  (let ((self (make-instance 'a1)))
    (eq 12 (the an-a0 a))))

(5am:test psuedo-input-test-2
  ()
  (5am:is (pseudo-input-test-2)))
	  

(5am:test provided-inputs-1
  ()
  (defobject a0 () :inputs ((a 0)))
  (defobject a1 ()
    :components
    ((a-zero :type 'a0
	     a (list self part))))

  (let ((a1 (make-instance 'a1)))
    (5am:is (equalp (list a1 (send a1 a-zero)) (send a1 a-zero a)))))

(5am:test part-whole-defaulting-1
  ()
  (defobject a2 () :attributes ((assy (the assembly))))
  (defobject assembly ())
  (defobject a1 ()
    :components
    ((assembly :type 'assembly
	       b 99)
     (a-two :type 'a2)))
  (let ((a1 (make-instance 'a1)))
    (5am:is (eq 99 (send a1 a-two assembly b)))))

(defun spliced-provided-inputs-test-1 ()
  (defobject a0 ())
  (defobject a1 ()
    :attributes
    ((part-inputs (list 'a 1 'b 2 'c 3)))

    :components
    ((an-a0 :type 'a0
	    :@ (the part-inputs))))

  (let ((self (make-instance 'a1)))
    (eq 3 (the an-a0 c))))

(5am:test spliced-provided-inputs-test-1
  ()
  (5am:is (spliced-provided-inputs-test-1)))

(defun spliced-provided-inputs-test-2 ()
  (defobject a0 ()
    :inputs
    ((c 2)))
  
  (defobject a1 ()
    :attributes
    ((part-inputs (list 'a 1 'b 2 'c 3)))

    :components
    ((an-a0 :type 'a0
	    :@ (the part-inputs))))

  (let ((self (make-instance 'a1)))
    (eq 3 (the an-a0 c))))

(5am:test spliced-provided-inputs-test-2
  ()
  (5am:is (spliced-provided-inputs-test-2)))

(defun spliced-provided-inputs-test-3 ()
  (defobject a0 ()
    :attributes
    ((c 2)))
  
  (defobject a1 ()
    :attributes
    ((part-inputs (list 'a 1 'b 2 'c 3)))

    :components
    ((an-a0 :type 'a0
	    :@ (the part-inputs))))

  (let ((self (make-instance 'a1)))
    (handler-case (eq 2 (the an-a0 c))
      (error () nil))))

(5am:test spliced-provided-inputs-test-3
  ()
  (5am:is (spliced-provided-inputs-test-3)))

(defun spliced-provided-inputs-test-4 ()
  (defobject a0 ()
    :inputs
    (c))
  
  (defobject a1 ()
    :attributes
    ((part-inputs (list 'a 1 'b 2 'c 3)))

    :components
    ((an-a0 :type 'a0
	    :@ (the part-inputs))))

  (let ((self (make-instance 'a1)))
    (handler-case (eq 3 (the an-a0 c))
      (error () nil))))

(5am:test spliced-provided-inputs-test-4
  ()
  (5am:is (spliced-provided-inputs-test-4)))

(defun defaulting-3 ()
  (defobject bottom ()
    :inputs
    ((foo :defaulting nil)))
  (defobject top ()
    :inputs
    ((foo :bar))
    :components
    ((bottom :type 'bottom)))
  (let ((self (make-instance 'top)))
    (eq :bar (the bottom foo))))

(5am:test defaulting-3
  ()
  (5am:is (defaulting-3)))

(defun defaulting-4 ()
  (defobject bottom ()
    :inputs
    ((foo :defaulting)))
  (defobject top ()
    :inputs
    ((foo :bar))
    :components
    ((bottom :type 'bottom)))
  (let ((self (make-instance 'top)))
    (eq :bar (the bottom foo))))

(5am:test defaulting-4
  ()
  (5am:is (defaulting-4)))

#-ALLEGRO
(defun standard-class-superclass-test-1 ()
  (defclass foo-std-class ()
    ((b :initform 8)))
  (defobject bar ())
  (defobject baz (foo-std-class bar))
  (let ((instance (make-instance 'baz)))
    (eq 8 (send instance b))))

#-ALLEGRO
(5am:test standard-class-superclass-test-1
  ()
  (5am:is (standard-class-superclass-test-1)))

(defgeneric foo-b (self))

(defun defobject-slot-test-1 ()
  (defobject foo ()
    :slots
    ((b :initform 9 :reader foo-b :initarg :b)))
  (let ((self (make-instance 'foo :b 7)))
    (eq (foo-b self) 7)))

(5am:test defobject-slot-test-1
  ()
  (5am:is (defobject-slot-test-1)))

#-ALLEGRO
(defun changing-slot-structure-1 ()
  (defobject a ())
  (defobject b ()
    :components
    ((a1 :type 'a)))
  (let* ((ab (make-instance 'b)))
    (send ab a1)
    (defclass c () ((c1)))
    (defobject b (c)
      :components
      ((a1 :type 'a)))
    (typep (first (get-object-children ab)) 'a)))

(defobject child1 ()
  :inputs (chil))

(defobject base ()
  :inputs (my-object)

  :attributes
  ((my-list (send (the my-object) children)))

  :components
  ((child :type 'child1
	  :aggregate (:size (length (the my-list)))
	  chil (nth (first (the-part indices)) (the my-list)))))

(defun parser-test-1 ()
  (defobject a ()
    :slots
    (a1 (a2 :initarg :a2 :accessor a2 :initform 'a2)))

  (let ((a (make-instance 'a))) 
    (handler-case (send a a1)
      (unbound-slot () t)
      (error () nil))))

(5am:test parser-test-1
  ()
  (5am:is (parser-test-1)))

(defobject simple-foo ())

(defobject aggregate-test-1 ()
  :components
  ((sfs :type 'simple-foo
	:aggregate (:size 10))))

(defobject aggregate-test-2 ()
  :inputs
  ((indices-list '((1) (2) (3))))
  
  :components
  ((sfs :type 'simple-foo
	:aggregate (:indices (the indices-list)))))

(defobject aggregate-test-3 ()
  :inputs
  ((aggregate-size 10))
  
  :components
  ((sfs :type 'simple-foo
	:aggregate (:size (the aggregate-size)))))

(defobject hidden-components-test-1 ()
  :hidden-components
  ((sf :type 'simple-foo)
   (sf3s :type 'simple-foo
	 :aggregate (:size 3)))

  :components
  ((c1 :type 'child1)
   (c2s :type 'child1
	:aggregate (:size 2))))

(defun hidden-components-test-1 ()
  (let ((self (make-instance 'hidden-components-test-1)))
    (let ((hidden-children (adhoc::get-hidden-children self))
	  (ordinary-children (the children)))
      (and hidden-children (every #'(lambda (obj)
				      (typep obj 'simple-foo))
				  hidden-children)
	   (eq (length hidden-children) 4)
	   ordinary-children (every #'(lambda (obj)
				      (typep obj 'child1))
				    ordinary-children)
	   (eq (length ordinary-children) 3)))))

(5am:test hidden-components-test-1 ()
  (5am:is (hidden-components-test-1)))
      
(defobject class-0 ()
  :inputs
  ((one 1))

  :attributes
  ((two 2))

  :components
  ((three :type 'class-0
	  one 7)))

(defobject class-1 ()
  :inputs
  ((three 8))

  :attributes
  ((one 9))

  :components
  ((two :type 'class-0
	one 10)))

(defun change-class-test-1 ()
  (let ((inst-a (make-instance 'class-0)))
    (change-class inst-a 'class-1)
    (send inst-a one)
    (send inst-a two one)
    (send inst-a three)
    t))

(5am:test change-class-test-1 ()
  (5am:is (change-class-test-1)))

(defobject class-2 ()
  :inputs
  ((one 1))

  :attributes
  ((two 2))

  :components
  ((three :type 'class-0
	  one 11))

  :attributes
  ((four :modifiable 4)))

(defun change-class-test-2 ()
  (let ((inst (make-instance 'class-0)))
    (change-class inst 'class-2)
    (send inst one)
    (send inst two)
    (send inst three)
    (send inst four)
    t))

(5am:test change-class-test-2 ()
  (5am:is (change-class-test-2)))

(defun change-class-test-3 ()
  (let ((inst (make-instance 'class-2)))
    (change-class inst 'class-0)
    (send inst one)
    (send inst two)
    (send inst three)
    t))

(5am:test change-class-test-3 ()
  (5am:is (change-class-test-3)))

(defobject class-3 ()
  :inputs
  ((one 1))

  :attributes
  ((two :uncached 2))

  :components
  ((three :type 'class-0
	  one 11)))

(defun change-class-test-4 ()
  (let ((self (make-instance 'class-3)))
    (change-class self 'class-0)
    (the one)
    (the two)
    (the three)
    t))

(5am:test change-class-test-4 ()
  (5am:is (change-class-test-4)))

(defun change-class-test-5 ()
  (let ((self (make-instance 'class-0)))
    (change-class self 'class-3)
    (the one)
    (the two)
    (the three)
    t))

(5am:test change-class-test-5 ()
  (5am:is (change-class-test-5)))
  
(defobject odd-class ())

(defobject even-class ())

(defobject numbers ()
  :components
  ((numbers :aggregate (:size 10)
            :type (let ((index (first indices)))
                    (if (oddp index)
                        'odd-class
                        'even-class)))))
;; Concurrent basket allocation.

(defobject concurrency-test-object ()
  :inputs
  ((x 10)
   (y 20))
  :attributes
  ((product (* (the x) (the y)))
   (result (* 2 (the product)))))

(5am:test basket-allocation-1
  ()
  (let* ((instance (make-instance 'concurrency-test-object))
         (slotd (adhoc::get-slot-definition (class-of instance) 'product))
         (basket (adhoc::slot-basket instance slotd)))
    (5am:is (typep basket 'adhoc::basket))
    (5am:is (not (slot-boundp basket 'adhoc::value)))
    (5am:is (null (adhoc::dependents basket)))
    (5am:is (null (adhoc::basket-status basket)))
    (5am:is (eq basket (adhoc::slot-basket instance 'product)))
    (5am:is (eq basket (adhoc::slot-basket instance slotd)))
    (5am:is (= 200 (send instance product)))
    (5am:is (= 200 (adhoc::basket-value basket)))))

(5am:test basket-invalidation-1
  ()
  (let* ((instance (make-instance 'concurrency-test-object))
         (product-basket (adhoc::slot-basket instance 'product))
         (result-basket (adhoc::slot-basket instance 'result)))
    (5am:is (= 400 (send instance result)))
    (5am:is (slot-boundp product-basket 'adhoc::value))
    (5am:is (slot-boundp result-basket 'adhoc::value))
    (setf (slot-value instance 'x) 15)
    (5am:is (not (slot-boundp product-basket 'adhoc::value)))
    (5am:is (not (slot-boundp result-basket 'adhoc::value)))
    (5am:is (= 300 (send instance product)))
    (5am:is (= 600 (send instance result)))
    (5am:is (eq product-basket (adhoc::slot-basket instance 'product)))
    (5am:is (eq result-basket (adhoc::slot-basket instance 'result)))))

#+(and sbcl sb-thread)
(defun test-concurrent-basket-allocation (&key (thread-count 8) (iterations 100))
  (check-type thread-count (integer 2 *))
  (check-type iterations (integer 1 *))
  (dotimes (iteration iterations)
    (let* ((instance (make-instance 'concurrency-test-object))
           (class (class-of instance))
           (slotd (adhoc::get-slot-definition class 'product))
           (location (gethash 'product (adhoc::slot-locations class)))
           (ready (sb-thread:make-semaphore))
           (start (sb-thread:make-semaphore)))
      (assert (eq adhoc::+slot-unbound+
                  (sb-mop:standard-instance-access instance location)))
      (let* ((threads
               (loop for i below thread-count
                     collect
                     (let ((slot (if (evenp i) 'product slotd)))
                       (sb-thread:make-thread
                        (lambda ()
                          (sb-thread:signal-semaphore ready)
                          (sb-thread:wait-on-semaphore start)
                          (handler-case (adhoc::slot-basket instance slot)
                            (error (condition) condition)))))))
             (ready-p
               (unwind-protect
                    (sb-thread:wait-on-semaphore ready
                                                :n thread-count :timeout 10)
                 (sb-thread:signal-semaphore start thread-count)))
             (baskets
               (loop for thread in threads
                     collect (sb-thread:join-thread thread :timeout 10)))
             (basket (first baskets)))
        (assert ready-p () "Workers did not reach the start barrier.")
        (dolist (result baskets)
          (when (typep result 'error)
            (error result)))
        (assert (typep basket 'adhoc::basket))
        (assert (every (lambda (other) (eq basket other)) baskets)
                () "Different baskets returned in iteration ~D." iteration)
        (assert (eq basket
                    (sb-mop:standard-instance-access instance location)))
        (assert (not (slot-boundp basket 'adhoc::value)))
        (assert (null (adhoc::dependents basket)))
        (assert (null (adhoc::basket-status basket)))
        (assert (= 200 (send instance product))))))
  t)

#+(and sbcl sb-thread)
(5am:test concurrent-basket-allocation-1
  ()
  (5am:is (test-concurrent-basket-allocation)))

#+(and sbcl sb-thread)
(defun basket-allocation-without-inst-lock (by-name-p)
  (let* ((instance (make-instance 'concurrency-test-object))
         (class (class-of instance))
         (location (gethash 'product (adhoc::slot-locations class)))
         (slot (if by-name-p
                   'product
                   (adhoc::get-slot-definition class 'product)))
         (finished (sb-thread:make-semaphore))
         (thread nil)
         (completed-p nil))
    (assert (eq adhoc::+slot-unbound+
                (sb-mop:standard-instance-access instance location)))
    (bt:with-recursive-lock-held ((slot-value instance 'adhoc::inst-lock))
      (setf thread
            (sb-thread:make-thread
             (lambda ()
               (unwind-protect
                    (handler-case (adhoc::slot-basket instance slot)
                      (error (condition) condition))
                 (sb-thread:signal-semaphore finished)))))
      (setf completed-p
            (sb-thread:wait-on-semaphore finished :timeout 5)))
    ;; Join after releasing INST-LOCK, including when the test times out.
    (let ((basket (sb-thread:join-thread thread :timeout 10)))
      (when (typep basket 'error)
        (error basket))
      (and completed-p
           (typep basket 'adhoc::basket)
           (eq basket
               (sb-mop:standard-instance-access instance location))))))

#+(and sbcl sb-thread)
(5am:test basket-allocation-without-inst-lock-1
  ()
  (5am:is (basket-allocation-without-inst-lock t))
  (5am:is (basket-allocation-without-inst-lock nil)))


#+(and sbcl sb-thread)
(defun test-concurrent-aggregate-basket-allocation
    (aggregate slot-name &key (thread-count 8))

  (check-type thread-count (integer 2 *))

  (let* ((class (class-of aggregate))
         (slotd (adhoc::get-slot-definition class slot-name))
         (location (gethash slot-name
                            (adhoc::slot-locations class)))
         (ready (sb-thread:make-semaphore))
         (start (sb-thread:make-semaphore))
         (finished (sb-thread:make-semaphore)))

    ;; Verify the location lookup.
    (assert (integerp location))
    (assert (= location (slot-definition-location slotd)))

    ;; Verify that the basket has not already been allocated.
    (assert
      (eq adhoc::+slot-unbound+
          (funcallable-standard-instance-access aggregate location)))

    (let* ((threads
             (loop for i below thread-count
                   collect
                   (let ((slot (if (evenp i) slot-name slotd)))
                     (sb-thread:make-thread
                       (lambda ()
                         (sb-thread:signal-semaphore ready)
                         (sb-thread:wait-on-semaphore start)
                         (unwind-protect
                             (handler-case
                                 (adhoc::slot-basket aggregate slot)
                               (error (condition) condition))
                           (sb-thread:signal-semaphore finished)))))))

           (ready-p
             (sb-thread:wait-on-semaphore
               ready :n thread-count :timeout 10))

           (completed-p
             (bt:with-recursive-lock-held
                 ((slot-value aggregate 'adhoc::inst-lock))

               (sb-thread:signal-semaphore start thread-count)

               (sb-thread:wait-on-semaphore
                 finished :n thread-count :timeout 5)))

           ;; Join after releasing INST-LOCK.
           (baskets
             (loop for thread in threads
                   collect
                   (sb-thread:join-thread thread :timeout 10)))

           (basket (first baskets)))

      (assert ready-p ()
              "Workers did not reach the start barrier.")

      (dolist (result baskets)
        (when (typep result 'error)
          (error result)))

      (assert completed-p ()
              "Aggregate basket allocation blocked on INST-LOCK.")

      (assert (typep basket 'adhoc::basket))

      (assert
        (every (lambda (other)
                 (eq basket other))
               baskets))

      (assert
        (eq basket
            (funcallable-standard-instance-access aggregate location)))

      (assert
        (eq basket (adhoc::slot-basket aggregate slot-name)))

      (assert
        (eq basket (adhoc::slot-basket aggregate slotd)))

      (assert (not (slot-boundp basket 'adhoc::value)))
      (assert (null (adhoc::dependents basket)))
      (assert (null (adhoc::basket-status basket)))

      t)))

#+(and sbcl sb-thread)
(5am:test concurrent-array-aggregate-basket-allocation-1
  ()
  (dotimes (i 100)
    (let* ((instance (make-instance 'aggregate-test-1))
           (aggregate (send instance sfs)))

      (assert
        (test-concurrent-aggregate-basket-allocation
          aggregate 'size))

      (assert (= 10 (send aggregate size)))

      (assert
        (= 10
           (adhoc::basket-value
             (adhoc::slot-basket aggregate 'size))))))

  (5am:is (or t)))

#+sbcl
(5am:test inherited-descending-attributes-redefinition-1
  ()

  (defobject descending-metadata-base ()
    :attributes
    ((test-value 123)))

  (defobject descending-metadata-derived
      (descending-metadata-base))

  (let ((class (find-class 'descending-metadata-derived)))

    (finalize-inheritance class)

    (5am:is
     (not (member 'test-value
                  (adhoc::effective-descending-attributes class))))

    (defobject descending-metadata-base ()
      :attributes
      ((test-value :descending 123)))

    (5am:is
     (member 'test-value
             (adhoc::effective-descending-attributes class)))

    (defobject descending-metadata-base ()
      :attributes
      ((test-value 123)))

    (5am:is
     (not (member 'test-value
                  (adhoc::effective-descending-attributes class))))))

#+sbcl
(5am:test inherited-component-metadata-redefinition-1
  ()

  (defobject component-metadata-leaf ())

  (defobject component-metadata-base ())

  (defobject component-metadata-derived
      (component-metadata-base))

  (let ((class (find-class 'component-metadata-derived)))

    (finalize-inheritance class)

    (5am:is (null (adhoc::component-eslotds class)))
    (5am:is (null (adhoc::hidden-component-eslotds class)))

    (defobject component-metadata-base ()
      :components
      ((visible-part :type 'component-metadata-leaf))
      :hidden-components
      ((hidden-part :type 'component-metadata-leaf)))

    (5am:is
     (equal '(visible-part)
            (mapcar #'slot-definition-name
                    (adhoc::component-eslotds class))))

    (5am:is
     (equal '(hidden-part)
            (mapcar #'slot-definition-name
                    (adhoc::hidden-component-eslotds class))))

    (5am:is
     (eq (first (adhoc::component-eslotds class))
         (adhoc::get-slot-definition class 'visible-part)))

    (5am:is
     (eq (first (adhoc::hidden-component-eslotds class))
         (adhoc::get-slot-definition class 'hidden-part)))

    ;; Reverse component visibility.

    (defobject component-metadata-base ()
      :components
      ((hidden-part :type 'component-metadata-leaf))
      :hidden-components
      ((visible-part :type 'component-metadata-leaf)))

    (5am:is
     (equal '(hidden-part)
            (mapcar #'slot-definition-name
                    (adhoc::component-eslotds class))))

    (5am:is
     (equal '(visible-part)
            (mapcar #'slot-definition-name
                    (adhoc::hidden-component-eslotds class))))

    (5am:is
     (eq (first (adhoc::component-eslotds class))
         (adhoc::get-slot-definition class 'hidden-part)))

    (5am:is
     (eq (first (adhoc::hidden-component-eslotds class))
         (adhoc::get-slot-definition class 'visible-part)))

    ;; Remove both components.

    (defobject component-metadata-base ())

    (5am:is (null (adhoc::component-eslotds class)))
    (5am:is (null (adhoc::hidden-component-eslotds class)))))

(defun child-class-names (children)
  (mapcar (lambda (child)
            (class-name (class-of child)))
          children))

#+sbcl
(5am:test get-object-children-redefinition-1
  ()

  (defobject children-test-leaf-1 ())
  (defobject children-test-leaf-2 ())

  (defobject children-test-parent ()
    :components
    ((part-1 :type 'children-test-leaf-1)))

  (let ((instance (make-instance 'children-test-parent)))

    (5am:is
     (equal '(children-test-leaf-1)
            (child-class-names
             (get-object-children instance))))

    ;; Add a component and change the instance slot layout.

    (defobject children-test-parent ()
      :inputs
      ((test-input 123))
      :components
      ((part-1 :type 'children-test-leaf-1)
       (part-2 :type 'children-test-leaf-2)))

    (5am:is
     (equal '(children-test-leaf-1
              children-test-leaf-2)
            (child-class-names
             (get-object-children instance))))

    ;; Change the type of an existing component.

    (defobject children-test-parent ()
      :inputs
      ((test-input 123))
      :components
      ((part-1 :type 'children-test-leaf-2)
       (part-2 :type 'children-test-leaf-2)))

    (5am:is
     (equal '(children-test-leaf-2
              children-test-leaf-2)
            (child-class-names
             (get-object-children instance))))

    ;; Remove a component.

    (defobject children-test-parent ()
      :components
      ((part-2 :type 'children-test-leaf-2)))

    (5am:is
     (equal '(children-test-leaf-2)
            (child-class-names
             (get-object-children instance))))

    ;; Remove all components.

    (defobject children-test-parent ())

    (5am:is
     (null (get-object-children instance)))))

#+sbcl
(5am:test get-object-children-redefinition-2
  ()

  (defobject inherited-children-leaf-1 ())
  (defobject inherited-children-leaf-2 ())

  (defobject inherited-children-base ()
    :components
    ((part-1 :type 'inherited-children-leaf-1))
    :hidden-components
    ((part-2 :type 'inherited-children-leaf-2)))

  (defobject inherited-children-derived
      (inherited-children-base))

  (let ((instance
          (make-instance 'inherited-children-derived)))

    (5am:is
     (equal '(inherited-children-leaf-1)
            (child-class-names
             (get-object-children instance))))

    (5am:is
     (equal '(inherited-children-leaf-2)
            (child-class-names
             (adhoc::get-hidden-children instance))))

    ;; Reverse visibility without changing component names
    ;; or component types.

    (defobject inherited-children-base ()
      :components
      ((part-2 :type 'inherited-children-leaf-2))
      :hidden-components
      ((part-1 :type 'inherited-children-leaf-1)))

    (5am:is
     (equal '(inherited-children-leaf-2)
            (child-class-names
             (get-object-children instance))))

    (5am:is
     (equal '(inherited-children-leaf-1)
            (child-class-names
             (adhoc::get-hidden-children instance))))

    ;; Remove the hidden component.

    (defobject inherited-children-base ()
      :components
      ((part-2 :type 'inherited-children-leaf-2)))

    (5am:is
     (equal '(inherited-children-leaf-2)
            (child-class-names
             (get-object-children instance))))

    (5am:is
     (null (adhoc::get-hidden-children instance)))

    ;; Remove all inherited components.

    (defobject inherited-children-base ())

    (5am:is
     (null (get-object-children instance)))

    (5am:is
     (null (adhoc::get-hidden-children instance)))))

#+sbcl
(5am:test cached-children-redefinition-1
  ()

  (defobject cached-children-leaf-1 ())
  (defobject cached-children-leaf-2 ())

  (defobject cached-children-base ()
    :components
    ((part-1 :type 'cached-children-leaf-1))
    :hidden-components
    ((part-2 :type 'cached-children-leaf-2)))

  (defobject cached-children-derived
      (cached-children-base))

  (let ((instance
          (make-instance 'cached-children-derived)))

    ;; Compute and cache the children attribute.

    (let ((children (send instance children)))

      (5am:is
       (equal '(cached-children-leaf-1)
              (child-class-names children)))

      (5am:is
       (eq children (send instance children))))

    ;; Change visibility without changing the instance
    ;; slot layout.

    (defobject cached-children-base ()
      :components
      ((part-2 :type 'cached-children-leaf-2))
      :hidden-components
      ((part-1 :type 'cached-children-leaf-1)))

    (5am:is
     (equal '(cached-children-leaf-2)
            (child-class-names
             (send instance children))))

    ;; Remove all components.

    (defobject cached-children-base ())

    (5am:is
     (null (send instance children)))))

#+sbcl
(5am:test inherited-attribute-redefinition-1
  ()

  (defobject attribute-redefinition-base ()
    :inputs
    ((x 10))
    :attributes
    ((product (* (the x) 2))))

  (defobject attribute-redefinition-derived
      (attribute-redefinition-base)
    :attributes
    ((result (+ (the product) 1))))

  (let ((instance
          (make-instance 'attribute-redefinition-derived)))

    ;; Compute and cache both attributes.

    (5am:is (= 20 (send instance product)))
    (5am:is (= 21 (send instance result)))

    ;; Establish an explicitly set input value.

    (setf (slot-value instance 'x) 15)

    (5am:is (= 30 (send instance product)))
    (5am:is (= 31 (send instance result)))

    ;; Redefine the superclass without changing its slot layout.

    (defobject attribute-redefinition-base ()
      :inputs
      ((x 10))
      :attributes
      ((product (* (the x) 3))))

    ;; Access the dependent attribute first, without explicitly
    ;; accessing or invalidating PRODUCT.

    (5am:is (= 46 (send instance result)))
    (5am:is (= 45 (send instance product)))

    ;; Verify preservation of explicitly set inputs.

    (5am:is (= 15 (send instance x)))

    ;; Redefine the superclass again.

    (defobject attribute-redefinition-base ()
      :inputs
      ((x 10))
      :attributes
      ((product (* (the x) 4))))

    (5am:is (= 61 (send instance result)))
    (5am:is (= 60 (send instance product)))
    (5am:is (= 15 (send instance x)))

    ;; Verify that dependency propagation still works after
    ;; repeated class redefinition.

    (setf (slot-value instance 'x) 20)

    (5am:is (= 81 (send instance result)))
    (5am:is (= 80 (send instance product)))))

#+(and sbcl sb-thread)
(5am:test concurrent-table-aggregate-basket-allocation-1
  ()
  (dotimes (i 100)
    (let* ((instance (make-instance 'aggregate-test-2))
           (aggregate (send instance sfs)))

      (assert
       (test-concurrent-aggregate-basket-allocation
        aggregate 'indices))

      (assert
       (equal (send aggregate indices)
              '((1) (2) (3))))

      (assert
       (equal
        (adhoc::basket-value
         (adhoc::slot-basket aggregate 'indices))
        '((1) (2) (3))))))

  (5am:is (or t)))

#+(and sbcl sb-thread)
(defun root-lock-available-p (aggregate)
  (let ((lock (slot-value aggregate 'adhoc::root-lock)))
    (sb-thread:join-thread
     (sb-thread:make-thread
      (lambda ()
        (when (sb-thread:grab-mutex lock :waitp nil)
          (unwind-protect
               t
            (sb-thread:release-mutex lock)))))
     :timeout 10)))

#+(and sbcl sb-thread)
(defvar *aggregate-member-basket-probe* nil)

#+(and sbcl sb-thread)
(defvar *aggregate-member-value-probe* nil)

#+(and sbcl sb-thread)
(defmethod adhoc::get-aggregate-member-basket :around
    ((aggregate adhoc::aggregate-mixin) slot-name indices)
  (declare (ignore slot-name indices))
  (let ((basket (call-next-method)))
    (when *aggregate-member-basket-probe*
      (funcall *aggregate-member-basket-probe*
               aggregate basket))
    basket))

#+(and sbcl sb-thread)
(defmethod adhoc::basket-value :around
    ((basket adhoc::basket))
  (when *aggregate-member-value-probe*
    (funcall *aggregate-member-value-probe* basket))
  (call-next-method))

#+(and sbcl sb-thread)
(defun test-ensure-aggregate-member-locking
    (aggregate indices)
  (let ((probe-called-p nil))

    ;; Establish that ROOT-LOCK is initially available.
    (assert (root-lock-available-p aggregate))

    (let ((*aggregate-member-basket-probe*
            (lambda (object basket)
              (declare (ignore basket))
              (when (eq object aggregate)
                (setf probe-called-p t)
                (assert
                 (not (root-lock-available-p aggregate))
                 ()
                 "ROOT-LOCK released after member basket lookup.")))))

      (let ((basket
              (adhoc::ensure-aggregate-member
               aggregate indices)))
        (assert (typep basket 'adhoc::basket))
        (assert (slot-boundp basket 'adhoc::value))))

    (assert probe-called-p)

    ;; Verify that ROOT-LOCK was released upon return.
    (assert (root-lock-available-p aggregate))

    t))

#+(and sbcl sb-thread)
(5am:test ensure-array-aggregate-member-locking-1
  ()
  (let* ((instance (make-instance 'aggregate-test-1))
         (aggregate (send instance sfs)))
    (5am:is
     (test-ensure-aggregate-member-locking
      aggregate '(1)))))

#+(and sbcl sb-thread)
(5am:test ensure-table-aggregate-member-locking-1
  ()
  (let* ((instance (make-instance 'aggregate-test-2))
         (aggregate (send instance sfs)))
    (5am:is
     (test-ensure-aggregate-member-locking
      aggregate '(1)))))

#+(and sbcl sb-thread)
(defun test-aggregate-lookup-locking
    (aggregate indices)
  (let* ((basket
           (adhoc::ensure-aggregate-member
            aggregate indices))
         (child (adhoc::basket-value basket))
         (probe-called-p nil))

    (assert (root-lock-available-p aggregate))

    (let ((*aggregate-member-value-probe*
            (lambda (object)
              (when (eq object basket)
                (setf probe-called-p t)
                (assert
                 (not (root-lock-available-p aggregate))
                 ()
                 "ROOT-LOCK released before member value retrieval.")))))

      (assert
       (eq child
           (apply #'adhoc::aggregate-lookup
                  aggregate indices))))

    (assert probe-called-p)

    (assert (root-lock-available-p aggregate))

    t))

#+(and sbcl sb-thread)
(5am:test array-aggregate-lookup-locking-1
  ()
  (let* ((instance (make-instance 'aggregate-test-1))
         (aggregate (send instance sfs)))
    (5am:is
     (test-aggregate-lookup-locking
      aggregate '(1)))))

#+(and sbcl sb-thread)
(5am:test table-aggregate-lookup-locking-1
  ()
  (let* ((instance (make-instance 'aggregate-test-2))
         (aggregate (send instance sfs)))
    (5am:is
     (test-aggregate-lookup-locking
      aggregate '(1)))))

(defvar *aggregate-initialization-probe* nil)

(defmethod initialize-instance :around
    ((aggregate adhoc::aggregate-mixin)
     &rest initargs &key superior &allow-other-keys)
  (declare (ignore initargs))

  (when *aggregate-initialization-probe*
    (funcall *aggregate-initialization-probe*
             :before aggregate superior))

  (prog1 (call-next-method)
    (when *aggregate-initialization-probe*
      (funcall *aggregate-initialization-probe*
               :after aggregate superior))))

(defun raw-aggregate-slot-value (instance slot-name)
  (let ((location
          (gethash slot-name
                   (adhoc::slot-locations
                    (class-of instance)))))
    (assert (integerp location))
    (standard-instance-access instance location)))

(defun check-initialized-aggregate (aggregate instance slotd)
  (assert (typep aggregate (adhoc::aggregate-class slotd)))

  (assert (eq (superior aggregate) instance))

  (assert (eq (component-definition aggregate) slotd))

  (assert
   (eq (slot-value aggregate 'adhoc::root)
       (slot-value instance 'adhoc::root)))

  (assert
   (eq (slot-value aggregate 'adhoc::root-lock)
       (slot-value instance 'adhoc::root-lock)))

  (assert (slot-boundp aggregate 'adhoc::inst-lock))

  (assert (null (adhoc::dependents aggregate)))

  ;; Aggregate member storage is still lazily initialized.
  (assert (not (slot-boundp aggregate 'adhoc::value)))

  t)

(defun test-aggregate-publication (class-name)
  (let* ((instance (make-instance class-name))
         (slotd
           (adhoc::get-slot-definition
            (class-of instance) 'sfs))
         (phases nil)
         (initialized-aggregate nil))

    (assert
     (eq adhoc::+slot-unbound+
         (raw-aggregate-slot-value instance 'sfs)))

    (let ((*aggregate-initialization-probe*
            (lambda (phase aggregate superior)
              (when (eq superior instance)
                (push phase phases)

                (assert
                 (eq adhoc::+slot-unbound+
                     (raw-aggregate-slot-value
                      instance 'sfs))
                 ()
                 "Aggregate published during initialization: ~S"
                 phase)

                (when (eq phase :after)
                  (check-initialized-aggregate
                   aggregate instance slotd)
                  (setf initialized-aggregate aggregate))))))

      (let ((aggregate
              (adhoc::slot-basket instance slotd)))

        (assert (eq aggregate initialized-aggregate))

        (assert
         (eq aggregate
             (raw-aggregate-slot-value instance 'sfs)))))

    (assert (equal (reverse phases) '(:before :after)))

    t))

(5am:test array-aggregate-publication-1
  ()
  (5am:is
   (test-aggregate-publication 'aggregate-test-1)))

(5am:test table-aggregate-publication-1
  ()
  (5am:is
   (test-aggregate-publication 'aggregate-test-2)))

(define-condition aggregate-initialization-test-error
    (error)
  ())

(defun test-failed-aggregate-publication (class-name)
  (let* ((instance (make-instance class-name))
         (slotd
           (adhoc::get-slot-definition
            (class-of instance) 'sfs))
         (failed-aggregate nil))

    (assert
     (eq adhoc::+slot-unbound+
         (raw-aggregate-slot-value instance 'sfs)))

    (let ((*aggregate-initialization-probe*
            (lambda (phase aggregate superior)
              (when (and (eq superior instance)
                         (eq phase :after))
                (setf failed-aggregate aggregate)
                (error 'aggregate-initialization-test-error)))))

      (assert
       (handler-case
           (progn
             (adhoc::slot-basket instance slotd)
             nil)
         (aggregate-initialization-test-error ()
           t))))

    (assert failed-aggregate)

    ;; The failed aggregate must not have been published.
    (assert
     (eq adhoc::+slot-unbound+
         (raw-aggregate-slot-value instance 'sfs)))

    ;; Retry without the initialization probe.
    (let ((aggregate
            (adhoc::slot-basket instance slotd)))

      (assert (not (eq aggregate failed-aggregate)))

      (check-initialized-aggregate aggregate instance slotd)

      (assert
       (eq aggregate
           (raw-aggregate-slot-value instance 'sfs))))

    t))

(5am:test failed-array-aggregate-publication-1
  ()
  (5am:is
   (test-failed-aggregate-publication 'aggregate-test-1)))

(5am:test failed-table-aggregate-publication-1
  ()
  (5am:is
   (test-failed-aggregate-publication 'aggregate-test-2)))

(defun test-aggregate-allocation-order (class-name)
  (dolist (symbol-first-p '(t nil))

    (let* ((instance (make-instance class-name))
           (slotd
             (adhoc::get-slot-definition
              (class-of instance) 'sfs)))

      (assert
       (eq adhoc::+slot-unbound+
           (raw-aggregate-slot-value instance 'sfs)))

      (let* ((first-aggregate
               (adhoc::slot-basket
                instance
                (if symbol-first-p 'sfs slotd)))
             (second-aggregate
               (adhoc::slot-basket
                instance
                (if symbol-first-p slotd 'sfs))))

        (check-initialized-aggregate
         first-aggregate instance slotd)

        (assert (eq first-aggregate second-aggregate))

        (assert
         (eq first-aggregate
             (raw-aggregate-slot-value instance 'sfs)))

        ;; Initialize the aggregate member storage normally.
        (assert
         (eq first-aggregate (send instance sfs)))

        ;; Verify that the funcallable instance function works.
        (let ((child (funcall first-aggregate 1)))
          (assert (typep child 'simple-foo))
          (assert
           (eq child (funcall first-aggregate 1)))))))

  t)

(5am:test array-aggregate-allocation-order-1
  ()
  (5am:is
   (test-aggregate-allocation-order 'aggregate-test-1)))

(5am:test table-aggregate-allocation-order-1
  ()
  (5am:is
   (test-aggregate-allocation-order 'aggregate-test-2)))

#+(and sbcl sb-thread)
(defun test-concurrent-aggregate-publication
    (class-name &key (thread-count 8))

  (check-type thread-count (integer 2 *))

  (let* ((instance (make-instance class-name))
         (slotd
           (adhoc::get-slot-definition
            (class-of instance) 'sfs))
         (ready (sb-thread:make-semaphore))
         (start (sb-thread:make-semaphore))
         (counter-lock (sb-thread:make-mutex))
         (initialization-count 0)

         (probe
           (lambda (phase aggregate superior)
             (when (eq superior instance)

               (assert
                (eq adhoc::+slot-unbound+
                    (raw-aggregate-slot-value instance 'sfs)))

               (when (eq phase :after)
                 (check-initialized-aggregate
                  aggregate instance slotd)

                 (sb-thread:with-mutex (counter-lock)
                   (incf initialization-count)))))))

    (assert
     (eq adhoc::+slot-unbound+
         (raw-aggregate-slot-value instance 'sfs)))

    (let* ((threads
             (loop for i below thread-count
                   collect
                   (let ((slot (if (evenp i) 'sfs slotd)))
                     (sb-thread:make-thread
                      (lambda ()
                        (sb-thread:signal-semaphore ready)
                        (sb-thread:wait-on-semaphore start)

                        (let ((*aggregate-initialization-probe*
                                probe))
                          (handler-case
                              (adhoc::slot-basket instance slot)
                            (error (condition)
                              condition))))))))

           (ready-p
             (unwind-protect
                  (sb-thread:wait-on-semaphore
                   ready :n thread-count :timeout 10)
               (sb-thread:signal-semaphore
                start thread-count)))

           (aggregates
             (loop for thread in threads
                   collect
                   (sb-thread:join-thread thread :timeout 10)))

           (aggregate (first aggregates)))

      (assert ready-p ()
              "Workers did not reach the start barrier.")

      (dolist (result aggregates)
        (when (typep result 'error)
          (error result)))

      ;; Exactly one aggregate was initialized.
      (assert (= initialization-count 1))

      (check-initialized-aggregate aggregate instance slotd)

      ;; Every caller received the same aggregate.
      (assert
       (every (lambda (other)
                (eq aggregate other))
              aggregates))

      ;; That aggregate is the published object.
      (assert
       (eq aggregate
           (raw-aggregate-slot-value instance 'sfs)))

      ;; Both access paths continue to agree.
      (assert
       (eq aggregate
           (adhoc::slot-basket instance 'sfs)))

      (assert
       (eq aggregate
           (adhoc::slot-basket instance slotd)))

      ;; Verify normal use following concurrent publication.
      (assert (eq aggregate (send instance sfs)))

      (assert (typep (funcall aggregate 1) 'simple-foo))

      t)))

#+(and sbcl sb-thread)
(5am:test concurrent-array-aggregate-publication-1
  ()
  (dotimes (i 100)
    (assert
     (test-concurrent-aggregate-publication
      'aggregate-test-1)))

  (5am:is (or t)))

#+(and sbcl sb-thread)
(5am:test concurrent-table-aggregate-publication-1
  ()
  (dotimes (i 100)
    (assert
     (test-concurrent-aggregate-publication
      'aggregate-test-2)))

  (5am:is (or t)))


(5am:test cross-instance-children-redefinition-1
  ()

  (defobject children-redefinition-leaf ())

  (defobject children-redefinition-example ()
    :components
    ((a :type 'children-redefinition-leaf)))

  (defobject children-redefinition-container ()
    :components
    ((example :type 'children-redefinition-example))
    :attributes
    ((child-count (length (the example children)))))

  (let ((instance
          (make-instance 'children-redefinition-container)))

    ;; Compute and cache CHILD-COUNT.

    (5am:is (= 1 (send instance child-count)))

    ;; Add a component to the subordinate object's class.

    (defobject children-redefinition-example ()
      :components
      ((a :type 'children-redefinition-leaf)
       (b :type 'children-redefinition-leaf)))

    ;; Access CHILD-COUNT without first accessing EXAMPLE
    ;; or triggering its instance update explicitly.

    (5am:is (= 2 (send instance child-count)))

    ;; Remove a component.

    (defobject children-redefinition-example ()
      :components
      ((b :type 'children-redefinition-leaf)))

    (5am:is (= 1 (send instance child-count)))

    ;; Remove all components.

    (defobject children-redefinition-example ())

    (5am:is (= 0 (send instance child-count)))

    ;; Add a component to the previously empty class.

    (defobject children-redefinition-example ()
      :components
      ((c :type 'children-redefinition-leaf)))

    (5am:is (= 1 (send instance child-count)))))

(5am:test cross-instance-attribute-redefinition-1
  ()

  (defobject attribute-redefinition-subordinate ()
    :inputs
    ((x 10))
    :attributes
    ((product (* (the x) 2))))

  (defobject attribute-redefinition-container ()
    :components
    ((subordinate :type 'attribute-redefinition-subordinate))
    :attributes
    ((result (+ (the subordinate product) 1))))

  (let ((instance
          (make-instance 'attribute-redefinition-container)))

    ;; Compute and cache RESULT.

    (5am:is (= 21 (send instance result)))

    ;; Establish an explicitly set input value on the subordinate.

    (setf (slot-value (send instance subordinate) 'x) 15)

    ;; Verify ordinary cross-instance dependency propagation.

    (5am:is (= 31 (send instance result)))

    ;; Redefine the subordinate class without changing its
    ;; instance slot layout.

    (defobject attribute-redefinition-subordinate ()
      :inputs
      ((x 10))
      :attributes
      ((product (* (the x) 3))))

    ;; Access RESULT without first accessing SUBORDINATE.

    (5am:is (= 46 (send instance result)))

    ;; Redefine the subordinate class again.

    (defobject attribute-redefinition-subordinate ()
      :inputs
      ((x 10))
      :attributes
      ((product (* (the x) 4))))

    (5am:is (= 61 (send instance result)))

    ;; Verify preservation of explicitly set inputs.

    (5am:is (= 15 (send instance subordinate x)))

    ;; Verify that ordinary dependency propagation continues
    ;; to work following class redefinition.

    (setf (slot-value (send instance subordinate) 'x) 20)

    (5am:is (= 81 (send instance result)))))

(5am:test class-redefinition-basket-preservation-1
  ()

  (defobject basket-preservation-subordinate ()
    :inputs
    ((x 10))
    :attributes
    ((product (* (the x) 2))))

  (defobject basket-preservation-container ()
    :components
    ((subordinate :type 'basket-preservation-subordinate))
    :attributes
    ((result (+ (the subordinate product) 1))
     (final-result (+ (the result) 100))))

  (let ((instance
          (make-instance 'basket-preservation-container)))

    (5am:is (= 121 (send instance final-result)))

    (let ((result-basket
            (adhoc::slot-basket instance 'result))
          (final-result-basket
            (adhoc::slot-basket instance 'final-result)))

      (defobject basket-preservation-subordinate ()
        :inputs
        ((x 10))
        :attributes
        ((product (* (the x) 3))))

      ;; Class-level invalidation must unbind both baskets.

      (5am:is
       (not (slot-boundp result-basket 'adhoc::value)))

      (5am:is
       (not (slot-boundp final-result-basket 'adhoc::value)))

      ;; This triggers lazy updating of the subordinate
      ;; during recomputation of both attributes.

      (5am:is (= 131 (send instance final-result)))

      ;; Neither basket should have been discarded.

      (5am:is
       (eq result-basket
           (adhoc::slot-basket instance 'result)))

      (5am:is
       (eq final-result-basket
           (adhoc::slot-basket instance 'final-result)))

      ;; Both results should have been published successfully.

      (5am:is
       (= 31 (adhoc::basket-value result-basket)))

      (5am:is
       (= 131 (adhoc::basket-value final-result-basket)))

      ;; Verify that subsequent ordinary dependency
      ;; propagation still works.

      (setf (slot-value (send instance subordinate) 'x)
            20)

      (5am:is
       (not (slot-boundp result-basket 'adhoc::value)))

      (5am:is
       (not (slot-boundp final-result-basket 'adhoc::value)))

      (5am:is (= 161 (send instance final-result))))))

(5am:test inherited-cross-instance-redefinition-1
  ()

  (defobject inherited-cross-instance-leaf ())

  (defobject inherited-cross-instance-base ()
    :attributes
    ((product 10))
    :components
    ((a :type 'inherited-cross-instance-leaf)))

  (defobject inherited-cross-instance-derived
      (inherited-cross-instance-base))

  (defobject inherited-cross-instance-container ()
    :components
    ((subordinate :type 'inherited-cross-instance-derived))
    :attributes
    ((result (+ (the subordinate product) 1))
     (child-count (length (the subordinate children)))))

  (let ((instance
          (make-instance 'inherited-cross-instance-container)))

    (5am:is (= 11 (send instance result)))
    (5am:is (= 1 (send instance child-count)))

    (let ((result-basket
            (adhoc::slot-basket instance 'result))
          (count-basket
            (adhoc::slot-basket instance 'child-count)))

      ;; Redefine only the superclass.

      (defobject inherited-cross-instance-base ()
        :attributes
        ((product 20))
        :components
        ((a :type 'inherited-cross-instance-leaf)
         (b :type 'inherited-cross-instance-leaf)))

      ;; Both baskets must be invalidated before the derived
      ;; instance is accessed.

      (5am:is
       (not (slot-boundp result-basket 'adhoc::value)))

      (5am:is
       (not (slot-boundp count-basket 'adhoc::value)))

      (5am:is (= 21 (send instance result)))
      (5am:is (= 2 (send instance child-count)))

      ;; Redefine the superclass a second time.

      (defobject inherited-cross-instance-base ()
        :attributes
        ((product 30)))

      (5am:is
       (not (slot-boundp result-basket 'adhoc::value)))

      (5am:is
       (not (slot-boundp count-basket 'adhoc::value)))

      (5am:is (= 31 (send instance result)))
      (5am:is (= 0 (send instance child-count))))))

(5am:test array-aggregate-class-redefinition-1
  ()

  (defobject array-class-redefinition-member-a ()
    :attributes
    ((marker 10)))

  (defobject array-class-redefinition-member-b ()
    :attributes
    ((marker 20)))

  (defobject array-class-redefinition-selector ()
    :attributes
    ((member-type 'array-class-redefinition-member-a)))

  (defobject array-class-redefinition-container ()
    :components
    ((selector :type 'array-class-redefinition-selector)
     (members :type (the selector member-type)
              :aggregate (:size 3)))
    :attributes
    ((result
      (send (funcall (the members) 1) marker))))

  (let ((instance
          (make-instance 'array-class-redefinition-container)))

    (5am:is (= 10 (send instance result)))

    (let* ((aggregate (send instance members))
           (original-member (funcall aggregate 1))
           (member-basket
             (adhoc::get-aggregate-member-basket
              aggregate 'members '(1)))
           (result-basket
             (adhoc::slot-basket instance 'result)))

      (5am:is
       (typep original-member
              'array-class-redefinition-member-a))

      ;; Change the expression determining the member type.

      (defobject array-class-redefinition-selector ()
        :attributes
        ((member-type 'array-class-redefinition-member-b)))

      ;; The member basket must be invalidated without
      ;; accessing the selector or aggregate.

      (5am:is
       (not (slot-boundp member-basket 'adhoc::value)))

      (5am:is
       (not (slot-boundp result-basket 'adhoc::value)))

      (5am:is (= 20 (send instance result)))

      (let ((new-member (funcall aggregate 1)))

        (5am:is
         (typep new-member
                'array-class-redefinition-member-b))

        (5am:is
         (not (eq original-member new-member)))

        (5am:is
         (eq new-member (funcall aggregate 1))))

      ;; Verify that the class dependency was registered again.

      (defobject array-class-redefinition-selector ()
        :attributes
        ((member-type 'array-class-redefinition-member-a)))

      (5am:is
       (not (slot-boundp member-basket 'adhoc::value)))

      (5am:is
       (not (slot-boundp result-basket 'adhoc::value)))

      (5am:is (= 10 (send instance result)))

      (5am:is
       (typep (funcall aggregate 1)
              'array-class-redefinition-member-a)))))

(5am:test table-aggregate-class-redefinition-1
  ()

  (defobject table-class-redefinition-member-a ()
    :attributes
    ((marker 10)))

  (defobject table-class-redefinition-member-b ()
    :attributes
    ((marker 20)))

  (defobject table-class-redefinition-selector ()
    :attributes
    ((member-type 'table-class-redefinition-member-a)))

  (defobject table-class-redefinition-container ()
    :components
    ((selector :type 'table-class-redefinition-selector)
     (members :type (the selector member-type)
              :aggregate (:indices '((1) (2) (3)))))
    :attributes
    ((result
      (send (funcall (the members) 1) marker))))

  (let ((instance
          (make-instance 'table-class-redefinition-container)))

    (5am:is (= 10 (send instance result)))

    (let* ((aggregate (send instance members))
           (original-member (funcall aggregate 1))
           (member-basket
             (adhoc::get-aggregate-member-basket
              aggregate 'members '(1)))
           (result-basket
             (adhoc::slot-basket instance 'result)))

      (5am:is
       (typep original-member
              'table-class-redefinition-member-a))

      (defobject table-class-redefinition-selector ()
        :attributes
        ((member-type 'table-class-redefinition-member-b)))

      (5am:is
       (not (slot-boundp member-basket 'adhoc::value)))

      (5am:is
       (not (slot-boundp result-basket 'adhoc::value)))

      (5am:is (= 20 (send instance result)))

      ;; Verify preservation of the member basket during
      ;; recomputation and lazy instance updating.

      (5am:is
       (eq member-basket
           (adhoc::get-aggregate-member-basket
            aggregate 'members '(1))))

      (let ((new-member (funcall aggregate 1)))

        (5am:is
         (typep new-member
                'table-class-redefinition-member-b))

        (5am:is
         (not (eq original-member new-member)))

        (5am:is
         (eq new-member (funcall aggregate 1)))

        (5am:is
         (eq new-member
             (adhoc::basket-value member-basket))))

      ;; Repeat the class redefinition.

      (defobject table-class-redefinition-selector ()
        :attributes
        ((member-type 'table-class-redefinition-member-a)))

      (5am:is
       (not (slot-boundp member-basket 'adhoc::value)))

      (5am:is
       (not (slot-boundp result-basket 'adhoc::value)))

      (5am:is (= 10 (send instance result)))

      (5am:is
       (eq member-basket
           (adhoc::get-aggregate-member-basket
            aggregate 'members '(1))))

      (5am:is
       (typep (funcall aggregate 1)
              'table-class-redefinition-member-a)))))

(5am:test multiple-root-class-redefinition-1
  ()

  (defobject multiple-root-subordinate ()
    :inputs
    ((x 10))
    :attributes
    ((product (* (the x) 2))))

  (defobject multiple-root-container ()
    :components
    ((subordinate :type 'multiple-root-subordinate))
    :attributes
    ((result (+ (the subordinate product) 1))))

  (let ((instances
          (loop repeat 10
                collect
                (make-instance 'multiple-root-container))))

    ;; Confirm that these really are independent roots.

    (5am:is
     (= 10
        (length
         (remove-duplicates
          (mapcar
           (lambda (instance)
             (slot-value instance 'adhoc::root-lock))
           instances)
          :test #'eq))))

    (loop for instance in instances
          for i from 1
          do
             (setf (slot-value
                    (send instance subordinate) 'x)
                   i)

             (assert
              (= (1+ (* i 2))
                 (send instance result))))

    (let ((baskets
            (mapcar
             (lambda (instance)
               (adhoc::slot-basket instance 'result))
             instances)))

      (defobject multiple-root-subordinate ()
        :inputs
        ((x 10))
        :attributes
        ((product (* (the x) 3))))

      ;; Every root must have been processed.

      (5am:is
       (every
        (lambda (basket)
          (not (slot-boundp basket 'adhoc::value)))
        baskets))

      ;; Recompute in reverse order to avoid relying on
      ;; registry traversal order.

      (loop for instance in (reverse instances)
            for i downfrom 10
            do
               (assert
                (= (1+ (* i 3))
                   (send instance result))))

      ;; Verify subsequent class redefinition.

      (defobject multiple-root-subordinate ()
        :inputs
        ((x 10))
        :attributes
        ((product (* (the x) 4))))

      (5am:is
       (every
        (lambda (basket)
          (not (slot-boundp basket 'adhoc::value)))
        baskets))

      (loop for instance in instances
            for i from 1
            do
               (assert
                (= (1+ (* i 4))
                   (send instance result)))

               (assert
                (= i (send instance subordinate x))))

      (5am:is (or t)))))

#+(and sbcl sb-thread)
(5am:test concurrent-class-dependent-registration-1
  ()

  (defobject concurrent-class-dependent-subordinate ()
    :attributes
    ((product 10)))

  (defobject concurrent-class-dependent-container ()
    :components
    ((subordinate :type 'concurrent-class-dependent-subordinate))
    :attributes
    ((result (+ (the subordinate product)
                (the subordinate product)))))

  (let* ((thread-count 16)
         (instances-per-thread 8)
         (ready (sb-thread:make-semaphore))
         (start (sb-thread:make-semaphore))

         (instance-groups
           (loop repeat thread-count
                 collect
                 (loop repeat instances-per-thread
                       collect
                       (make-instance
                        'concurrent-class-dependent-container))))

         (instances
           (apply #'append instance-groups))

         (class
           (find-class
            'concurrent-class-dependent-subordinate)))

    (let* ((threads
             (loop for group in instance-groups
                   collect
                   (let ((instances group))
                     (sb-thread:make-thread
                      (lambda ()

                        (sb-thread:signal-semaphore ready)

                        (sb-thread:wait-on-semaphore start)

                        (handler-case
                            (progn
                              (dolist (instance instances)
                                (assert
                                 (= 20
                                    (send instance result))))
                              t)
                          (error (condition)
                            condition)))))))

           (ready-p
             (unwind-protect
                  (sb-thread:wait-on-semaphore
                   ready :n thread-count :timeout 10)

               (sb-thread:signal-semaphore
                start thread-count)))

           (results
             (loop for thread in threads
                   collect
                   (sb-thread:join-thread
                    thread :timeout 10))))

      (assert ready-p)

      (dolist (result results)
        (when (typep result 'error)
          (error result))
        (assert (eq result t))))

    ;; Verify registration and deduplication.

    (bt:with-lock-held
        ((adhoc::class-dependents-lock class))

      (let ((table (adhoc::class-dependents class)))

        (5am:is
         (= (* thread-count instances-per-thread)
            (hash-table-count table)))

        (dolist (instance instances)

          (assert
           (equal '((result nil))
                  (gethash instance table))))))

    ;; Redefinition occurs after all registration threads
    ;; have completed.

    (defobject concurrent-class-dependent-subordinate ()
      :attributes
      ((product 20)))

    ;; Verify that no registrations were lost.

    (dolist (instance instances)

      (assert
       (not
        (slot-boundp
         (adhoc::slot-basket instance 'result)
         'adhoc::value))))

    ;; Verify that the registry was drained.

    (bt:with-lock-held
        ((adhoc::class-dependents-lock class))

      (5am:is
       (zerop
        (hash-table-count
         (adhoc::class-dependents class)))))

    ;; Recompute all results.

    (dolist (instance instances)
      (assert (= 40 (send instance result))))

    ;; Verify that all dependencies were registered again.

    (bt:with-lock-held
        ((adhoc::class-dependents-lock class))

      (let ((table (adhoc::class-dependents class)))

        (5am:is
         (= (* thread-count instances-per-thread)
            (hash-table-count table)))

        (dolist (instance instances)
          (assert
           (equal '((result nil))
                  (gethash instance table))))))

  (5am:is (or t))))

#+(and sbcl sb-thread)
(defun make-class-dependent-gc-test-pointers ()
  (let* ((instance
           (make-instance 'class-dependent-gc-container))
         (subordinate
           (send instance subordinate))
         (class
           (class-of subordinate)))

    (assert (= 20 (send instance result)))

    ;; Verify that the registration actually exists before
    ;; releasing all strong references to the tree.

    (bt:with-lock-held
        ((adhoc::class-dependents-lock class))

      (assert
       (equal '((result nil))
              (gethash
               instance
               (adhoc::class-dependents class)))))

    (list
     (sb-ext:make-weak-pointer instance)
     (sb-ext:make-weak-pointer subordinate))))

#+(and sbcl sb-thread)
(5am:test class-dependents-weak-key-gc-1
  ()

  (defobject class-dependent-gc-subordinate ()
    :attributes
    ((product 10)))

  (defobject class-dependent-gc-container ()
    :components
    ((subordinate :type 'class-dependent-gc-subordinate))
    :attributes
    ((result (* 2 (the subordinate product)))))

  (let* ((class
           (find-class 'class-dependent-gc-subordinate))

         (pointers
           (sb-thread:join-thread
            (sb-thread:make-thread
             #'make-class-dependent-gc-test-pointers)
            :timeout 10)))

    ;; No application-owned strong references to either
    ;; generative object should remain.

    (loop repeat 5
          do (sb-ext:gc :full t)
          until
          (every
           (lambda (pointer)
             (null (sb-ext:weak-pointer-value pointer)))
           pointers))

    ;; Both the root and its subordinate must be collectible.

    (5am:is
     (null
      (sb-ext:weak-pointer-value
       (first pointers))))

    (5am:is
     (null
      (sb-ext:weak-pointer-value
       (second pointers))))

    ;; The weak-keyed registry must no longer contain
    ;; the dependent object.

    (bt:with-lock-held
        ((adhoc::class-dependents-lock class))

      (5am:is
       (zerop
        (hash-table-count
         (adhoc::class-dependents class)))))))

(defvar *class-dependent-product-evaluation-count* 0)

(defvar *class-dependent-result-evaluation-count* 0)

(5am:test repeated-class-dependent-invalidation-1
  ()

  (defobject repeated-class-dependent-subordinate ()
    :attributes
    ((product
      (progn
        (incf *class-dependent-product-evaluation-count*)
        10))))

  (defobject repeated-class-dependent-container ()
    :components
    ((subordinate :type 'repeated-class-dependent-subordinate))
    :attributes
    ((result
      (progn
        (incf *class-dependent-result-evaluation-count*)
        (+ (the subordinate product) 1)))))

  (let ((*class-dependent-product-evaluation-count* 0)
        (*class-dependent-result-evaluation-count* 0)

        (instance
          (make-instance
           'repeated-class-dependent-container)))

    ;; Initial evaluation.

    (dotimes (i 10)
      (assert (= 11 (send instance result))))

    (5am:is
     (= 1 *class-dependent-product-evaluation-count*))

    (5am:is
     (= 1 *class-dependent-result-evaluation-count*))

    (let ((result-basket
            (adhoc::slot-basket instance 'result))
          (class
            (find-class
             'repeated-class-dependent-subordinate)))

      ;; First redefinition.

      (defobject repeated-class-dependent-subordinate ()
        :attributes
        ((product
          (progn
            (incf *class-dependent-product-evaluation-count*)
            20))))

      ;; Redefinition must invalidate, not evaluate.

      (5am:is
       (= 1 *class-dependent-product-evaluation-count*))

      (5am:is
       (= 1 *class-dependent-result-evaluation-count*))

      (5am:is
       (not (slot-boundp result-basket 'adhoc::value)))

      (dotimes (i 10)
        (assert (= 21 (send instance result))))

      (5am:is
       (= 2 *class-dependent-product-evaluation-count*))

      (5am:is
       (= 2 *class-dependent-result-evaluation-count*))

      (5am:is
       (eq result-basket
           (adhoc::slot-basket instance 'result)))

      ;; Second redefinition.

      (defobject repeated-class-dependent-subordinate ()
        :attributes
        ((product
          (progn
            (incf *class-dependent-product-evaluation-count*)
            30))))

      (5am:is
       (= 2 *class-dependent-product-evaluation-count*))

      (5am:is
       (= 2 *class-dependent-result-evaluation-count*))

      (5am:is
       (not (slot-boundp result-basket 'adhoc::value)))

      (dotimes (i 10)
        (assert (= 31 (send instance result))))

      (5am:is
       (= 3 *class-dependent-product-evaluation-count*))

      (5am:is
       (= 3 *class-dependent-result-evaluation-count*))

      (5am:is
       (eq result-basket
           (adhoc::slot-basket instance 'result)))

      ;; Two consecutive class redefinitions without an
      ;; intervening access to either instance.

      (defobject repeated-class-dependent-subordinate ()
        :attributes
        ((product
          (progn
            (incf *class-dependent-product-evaluation-count*)
            40))))

      (defobject repeated-class-dependent-subordinate ()
        :attributes
        ((product
          (progn
            (incf *class-dependent-product-evaluation-count*)
            50))))

      (5am:is
       (= 3 *class-dependent-product-evaluation-count*))

      (5am:is
       (= 3 *class-dependent-result-evaluation-count*))

      (dotimes (i 10)
        (assert (= 51 (send instance result))))

      (5am:is
       (= 4 *class-dependent-product-evaluation-count*))

      (5am:is
       (= 4 *class-dependent-result-evaluation-count*))

      (5am:is
       (eq result-basket
           (adhoc::slot-basket instance 'result)))

      ;; Verify that exactly one class dependency remains
      ;; registered for RESULT.

      (bt:with-lock-held
          ((adhoc::class-dependents-lock class))

        (5am:is
         (equal '((result nil))
                (gethash
                 instance
                 (adhoc::class-dependents class))))))))

(defvar *children-layout-update-count* 0)

#+sbcl
(5am:test empty-children-instance-update-1
  ()

  (defobject empty-children-instance-update-example ())

  (let ((instance
          (make-instance
           'empty-children-instance-update-example))

        (*children-layout-update-count* 0))

    (defobject empty-children-instance-update-example ()
      :slots
      ((added-slot
        :initform
        (incf *children-layout-update-count*))))

    (5am:is
     (= 0 *children-layout-update-count*))

    ;; There are no components to access, but enumeration
    ;; must nevertheless update the instance.

    (5am:is
     (null (get-object-children instance)))

    (5am:is
     (= 1 *children-layout-update-count*))

    ;; Repeat the experiment for hidden children.

    (defobject empty-children-instance-update-example ()
      :slots
      ((added-slot
        :initform
        (incf *children-layout-update-count*))
       (another-added-slot
        :initform
        (incf *children-layout-update-count*))))

    (5am:is
     (= 1 *children-layout-update-count*))

    (5am:is
     (null (adhoc::get-hidden-children instance)))

    (5am:is
     (= 2 *children-layout-update-count*))))

(5am:test array-aggregate-storage-reinitialization-1
  ()

  (defobject array-storage-reinitialization-leaf ())

  (defobject array-storage-reinitialization-example ()
    :inputs
    ((member-count 2))
    :components
    ((members
      :type 'array-storage-reinitialization-leaf
      :aggregate (:size (the member-count)))))

  (let* ((instance
           (make-instance
            'array-storage-reinitialization-example))

         (aggregate
           (send instance members)))

    (5am:is
     (= 2 (length (send aggregate list-elements))))

    (setf (slot-value instance 'member-count) 4)

    ;; Aggregate storage has been invalidated.

    (5am:is
     (not (slot-boundp aggregate 'adhoc::value)))

    ;; Access LIST-ELEMENTS without first accessing
    ;; the aggregate through its superior.

    (5am:is
     (= 4 (length (send aggregate list-elements))))

    (5am:is
     (eq aggregate (send instance members)))

    (5am:is
     (equal '(4)
            (array-dimensions
             (adhoc::basket-value aggregate))))))

(5am:test obsolete-array-aggregate-enumeration-1
  ()

  (defobject obsolete-array-aggregate-leaf ())

  (defobject obsolete-array-aggregate-example ()
    :components
    ((members
      :type 'obsolete-array-aggregate-leaf
      :aggregate (:size 2))))

  (let* ((instance
           (make-instance
            'obsolete-array-aggregate-example))

         (old-aggregate
           (send instance members)))

    ;; Do not evaluate LIST-ELEMENTS yet.

    (defobject obsolete-array-aggregate-example ()
      :inputs
      ((new-input 123))
      :components
      ((members
        :type 'obsolete-array-aggregate-leaf
        :aggregate (:size 4))))

    ;; The old aggregate must not access the superior
    ;; using its obsolete component definition.

    (5am:signals error
      (send old-aggregate list-elements))

    ;; The failed operation must not have allocated
    ;; a replacement aggregate.

    (5am:is
     (null
      (adhoc::find-existing-dependent-basket
       instance 'members nil)))

    (let ((new-aggregate
            (send instance members)))

      (5am:is
       (not (eq old-aggregate new-aggregate)))

      (5am:is
       (= 4
          (length
           (send new-aggregate list-elements)))))))

(5am:test obsolete-table-aggregate-enumeration-1
  ()

  (defobject obsolete-table-aggregate-leaf ())

  (defobject obsolete-table-aggregate-example ()
    :components
    ((members
      :type 'obsolete-table-aggregate-leaf
      :aggregate (:indices '((1) (2))))))

  (let* ((instance
           (make-instance
            'obsolete-table-aggregate-example))

         (old-aggregate
           (send instance members)))

    (defobject obsolete-table-aggregate-example ()
      :inputs
      ((new-input 123))
      :components
      ((members
        :type 'obsolete-table-aggregate-leaf
        :aggregate (:indices '((3) (4) (5))))))

    (5am:signals error
      (send old-aggregate list-elements))

    (5am:is
     (null
      (adhoc::find-existing-dependent-basket
       instance 'members nil)))

    (let ((new-aggregate
            (send instance members)))

      (5am:is
       (not (eq old-aggregate new-aggregate)))

      (5am:is
       (= 3
          (length
           (send new-aggregate list-elements)))))))

(5am:test circular-slot-evaluation-1
    ()

  (defobject circular-evaluation-object-1 ()
    :attributes
    ((a (the a))))

  (let ((self
          (make-instance 'circular-evaluation-object-1)))

    (5am:is
     (equal
      '(a a)

      (handler-case
          (progn
            (the a)
            nil)

        (adhoc::circular-slot-evaluation (condition)
          (mapcar
           #'second
           (adhoc::circular-evaluation-path condition))))))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-2
    ()

  (defobject circular-evaluation-object-2 ()
    :attributes
    ((a (the b))
     (b (the c))
     (c (the a))))

  (let ((self
          (make-instance 'circular-evaluation-object-2)))

    (5am:is
     (equal
      '(a b c a)

      (handler-case
          (progn
            (the a)
            nil)

        (adhoc::circular-slot-evaluation (condition)
          (mapcar
           #'second
           (adhoc::circular-evaluation-path condition))))))))

(5am:test circular-slot-evaluation-3
    ()

  (defobject circular-evaluation-object-3 ()
    :attributes
    ((a
      (without-dependency-capture
        (the b)))
     (b (the a))))

  (let ((self
          (make-instance 'circular-evaluation-object-3)))

    (5am:signals adhoc::circular-slot-evaluation
      (the a))))

(5am:test circular-slot-evaluation-4
    ()

  (defobject circular-evaluation-object-4 ()
    :attributes
    ((a :uncached (the b))
     (b :uncached (the a))))

  (let ((self
          (make-instance 'circular-evaluation-object-4)))

    (5am:signals adhoc::circular-slot-evaluation
      (the a))))

(5am:test circular-slot-evaluation-5
    ()

  (defobject circular-evaluation-object-5 ()
    :parameters
    ((a (the b))
     (b (the a))))

  (let ((self
          (make-instance 'circular-evaluation-object-5)))

    (5am:signals adhoc::circular-slot-evaluation
      (the a))))

(5am:test circular-slot-evaluation-6
    ()

  (defobject circular-evaluation-object-6 ()
    :inputs
    ((x 10))

    :attributes
    ((a (* 2 (the x)))
     (b (+ (the a) (the a)))))

  (let ((self
          (make-instance 'circular-evaluation-object-6)))

    (5am:is (= 40 (the b)))
    (5am:is (= 40 (the b)))
    (5am:is (null adhoc::%evaluation-stack%))

    (setf (the x) 15)

    (5am:is (= 60 (the b)))))

(5am:test circular-slot-evaluation-7
    ()

  (defobject circular-evaluation-child-7 ())

  (defobject circular-evaluation-object-7 ()
    :components
    ((child :type
            (progn
              (the child)
              'circular-evaluation-child-7))))

  (let ((self
          (make-instance 'circular-evaluation-object-7)))

    (5am:signals adhoc::circular-slot-evaluation
      (the child))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-8
    ()

  (defobject circular-evaluation-child-8 ())

  (defobject circular-evaluation-object-8 ()
    :components
    ((members :type 'circular-evaluation-child-8
              :aggregate
              (:size
               (progn
                 (the members)
                 2)))))

  (let ((self
          (make-instance 'circular-evaluation-object-8)))

    (5am:signals adhoc::circular-slot-evaluation
      (the members))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-9
    ()

  (defobject circular-evaluation-child-9 ())

  (defobject circular-evaluation-object-9 ()
    :components
    ((members :aggregate (:size 2)
              :type
              (progn
                (if (zerop (first indices))
                    (the (members 1))
                    (the (members 0)))
                'circular-evaluation-child-9))))

  (let* ((self
           (make-instance 'circular-evaluation-object-9))
         (aggregate (the members)))

    (let ((path
            (handler-case
                (progn
                  (funcall aggregate 0)
                  nil)

              (adhoc::circular-slot-evaluation (condition)
                (adhoc::circular-evaluation-path condition)))))

      (5am:is
       (equal path
              (list
               (list aggregate 'members '(0))
               (list aggregate 'members '(1))
               (list aggregate 'members '(0))))))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-10
    ()

  (defobject circular-evaluation-child-10 ())

  (defobject circular-evaluation-object-10 ()
    :components
    ((members :aggregate (:size 2)
              :type
              (progn
                (when (zerop (first indices))
                  (the (members 1)))
                'circular-evaluation-child-10))))

  (let* ((self
           (make-instance 'circular-evaluation-object-10))
         (member-0 (the (members 0)))
         (member-1 (the (members 1))))

    (5am:is
     (typep member-0 'circular-evaluation-child-10))

    (5am:is
     (typep member-1 'circular-evaluation-child-10))

    (5am:is (not (eq member-0 member-1)))

    (5am:is (eq member-0 (the (members 0))))
    (5am:is (eq member-1 (the (members 1))))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-11
    ()

  (defobject circular-evaluation-child-11 ())

  (defobject circular-evaluation-object-11 ()
    :components
    ((members :aggregate (:indices '(("A")))
              :type
              (progn
                (the (members "a"))
                'circular-evaluation-child-11))))

  (let ((self
          (make-instance 'circular-evaluation-object-11)))

    (5am:signals adhoc::circular-slot-evaluation
      (the (members "A")))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-12
    ()

  (defobject circular-evaluation-child-12 ())

  (defobject circular-evaluation-object-12 ()
    :components
    ((members :type 'circular-evaluation-child-12
              :aggregate
              (:indices
               (progn
                 (the (members 0))
                 '((0)))))))

  (let ((self
          (make-instance 'circular-evaluation-object-12)))

    (5am:signals adhoc::circular-slot-evaluation
      (the members indices))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-13
    ()

  (defobject circular-evaluation-child-13 ())

  (defobject circular-evaluation-object-13 ()
    :components
    ((child :type 'circular-evaluation-child-13
            x (the-part x))))

  (let ((self
          (make-instance 'circular-evaluation-object-13)))

    (5am:signals adhoc::circular-slot-evaluation
      (the child x))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-14
    ()

  (defobject circular-evaluation-child-14 ())

  (defobject circular-evaluation-object-14 ()
    :components
    ((child :type 'circular-evaluation-child-14
            :@ (list 'x (the-part x)))))

  (let ((self
          (make-instance 'circular-evaluation-object-14)))

    (5am:signals adhoc::circular-slot-evaluation
      (the child x))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-15
    ()

  (defobject circular-evaluation-child-15 ()
    :inputs
    (ordinary
     (optional 10)
     (defaulting-ordinary :defaulting)
     (defaulting-optional :defaulting 20)))

  (defobject circular-evaluation-object-15 ()
    :components
    ((child :type 'circular-evaluation-child-15

            ordinary
            (the-part ordinary)

            optional
            (the-part optional)

            defaulting-ordinary
            (the-part defaulting-ordinary)

            defaulting-optional
            (the-part defaulting-optional))))

  (let ((self
          (make-instance 'circular-evaluation-object-15)))

    (5am:signals adhoc::circular-slot-evaluation
      (the child ordinary))

    (5am:signals adhoc::circular-slot-evaluation
      (the child optional))

    (5am:signals adhoc::circular-slot-evaluation
      (the child defaulting-ordinary))

    (5am:signals adhoc::circular-slot-evaluation
      (the child defaulting-optional))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-16
    ()

  (defobject circular-evaluation-object-16 ()
    :slots
    ((a :slot-class :virtual
        :getter ((the b)))

     (b :slot-class :virtual
        :getter ((the a)))))

  (let ((self
          (make-instance 'circular-evaluation-object-16)))

    (5am:signals adhoc::circular-slot-evaluation
      (the a))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-17
    ()

  (defobject circular-evaluation-object-17 ()
    :attributes
    ((a :modifiable (the b))
     (b (the a))))

  (let ((self
          (make-instance 'circular-evaluation-object-17)))

    (5am:signals adhoc::circular-slot-evaluation
      (the a))

    (5am:is (null adhoc::%evaluation-stack%))

    (5am:is
     (not
      (slot-boundp
       (adhoc::slot-basket self 'a)
       'adhoc::value)))

    (setf (the a) 42)

    (5am:is (= 42 (the a)))
    (5am:is (= 42 (the b)))))

(5am:test circular-slot-evaluation-18
    ()

  (defobject circular-evaluation-object-18 ()
    :inputs
    ((other nil))

    :attributes
    ((a
      (if (the other)
          (the other a)
          42))))

  (let* ((instance-1
           (make-instance 'circular-evaluation-object-18))
         (instance-2
           (make-instance 'circular-evaluation-object-18
                          'other instance-1)))

    (5am:is (= 42 (send instance-2 a)))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-19
    ()

  (defobject circular-evaluation-object-19 ()
    :inputs
    ((circular? t))

    :attributes
    ((a
      (if (the circular?)
          (the b)
          42))

     (b (the a))))

  (let ((self
          (make-instance 'circular-evaluation-object-19)))

    (5am:signals adhoc::circular-slot-evaluation
      (the a))

    (5am:is (null adhoc::%evaluation-stack%))
    (5am:is (null adhoc::%dependent%))

    (5am:is
     (not
      (slot-boundp
       (adhoc::slot-basket self 'a)
       'adhoc::value)))

    (5am:is
     (not
      (slot-boundp
       (adhoc::slot-basket self 'b)
       'adhoc::value)))

    (setf (the circular?) nil)

    (5am:is (= 42 (the a)))
    (5am:is (= 42 (the b)))

    (setf (the circular?) t)

    (5am:signals adhoc::circular-slot-evaluation
      (the a))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test circular-slot-evaluation-20
    ()

  (defobject circular-evaluation-object-20 ()
    :inputs
    ((abort? t))

    :attributes
    ((a
      (if (the abort?)
          (throw 'abort-evaluation :aborted)
          42))))

  (let ((self
          (make-instance 'circular-evaluation-object-20)))

    (5am:is
     (eq :aborted
         (catch 'abort-evaluation
           (the a))))

    (5am:is (null adhoc::%evaluation-stack%))
    (5am:is (null adhoc::%dependent%))

    (5am:is
     (not
      (slot-boundp
       (adhoc::slot-basket self 'a)
       'adhoc::value)))

    (setf (the abort?) nil)

    (5am:is (= 42 (the a)))))

(5am:test dependency-capture-journal-1
    ()

  (defobject journal-test-object-1 ()
    :inputs
    ((x 10))

    :attributes
    ((a (+ (the x) (the x)))))

  (let* ((self (make-instance 'journal-test-object-1))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a)))

    (5am:is (= 20 (the a)))

    (5am:is
     (equal (list (list self 'a nil))
            (adhoc::dependents x-basket)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))

    (setf (the x) 15)

    (5am:is
     (not (slot-boundp a-basket 'adhoc::value)))

    (5am:is (= 30 (the a)))

    (5am:is
     (equal (list (list self 'a nil))
            (adhoc::dependents x-basket)))))

(5am:test dependency-capture-journal-2
    ()

  (defobject journal-test-object-2 ()
    :inputs
    ((x 10)
     (y 20))

    :attributes
    ((a
      (the x)
      (the y)
      (the x)
      (error "Intentional evaluation failure."))))

  (let* ((self (make-instance 'journal-test-object-2))
         (x-basket (adhoc::slot-basket self 'x))
         (y-basket (adhoc::slot-basket self 'y))
         (a-basket (adhoc::slot-basket self 'a)))

    (dotimes (i 3)

      (5am:signals simple-error
        (the a))

      (5am:is (null (adhoc::dependents x-basket)))
      (5am:is (null (adhoc::dependents y-basket)))

      (5am:is
       (not (slot-boundp a-basket 'adhoc::value)))

      (5am:is
       (null adhoc::%dependency-capture-journals%))

      (5am:is (null adhoc::%dependent%)))))

(5am:test dependency-capture-journal-3
    ()

  (defobject journal-test-object-3 ()
    :attributes
    ((a (the b))
     (b (the c))
     (c (the a))))

  (let* ((self (make-instance 'journal-test-object-3))
         (a-basket (adhoc::slot-basket self 'a))
         (b-basket (adhoc::slot-basket self 'b))
         (c-basket (adhoc::slot-basket self 'c)))

    (5am:signals adhoc::circular-slot-evaluation
      (the a))

    (dolist (basket (list a-basket b-basket c-basket))

      (5am:is (null (adhoc::dependents basket)))

      (5am:is
       (not (slot-boundp basket 'adhoc::value))))

    (5am:is
     (null adhoc::%dependency-capture-journals%))

    (5am:is (null adhoc::%evaluation-stack%))))

(5am:test dependency-capture-journal-4
    ()

  (defobject journal-test-object-4 ()
    :inputs
    ((x 10))

    :attributes
    ((a
      (the x)
      (throw 'abort-evaluation :aborted))))

  (let* ((self (make-instance 'journal-test-object-4))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a)))

    (5am:is
     (eq :aborted
         (catch 'abort-evaluation
           (the a))))

    (5am:is (null (adhoc::dependents x-basket)))

    (5am:is
     (not (slot-boundp a-basket 'adhoc::value)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-5
    ()

  (defobject journal-test-object-5 ()
    :inputs
    ((x 10))

    :attributes
    ((a
      (the b)
      (error "Intentional outer evaluation failure."))

     (b (* 2 (the x)))))

  (let* ((self (make-instance 'journal-test-object-5))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a))
         (b-basket (adhoc::slot-basket self 'b)))

    (5am:signals simple-error
      (the a))

    (5am:is
     (not (slot-boundp a-basket 'adhoc::value)))

    (5am:is (slot-boundp b-basket 'adhoc::value))

    (5am:is (= 20 (adhoc::basket-value b-basket)))

    (5am:is
     (equal (list (list self 'b nil))
            (adhoc::dependents x-basket)))

    (5am:is (null (adhoc::dependents b-basket)))

    (setf (the x) 15)

    (5am:is
     (not (slot-boundp b-basket 'adhoc::value)))

    (5am:is (= 30 (the b)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-6
    ()

  (defobject journal-test-object-6 ()
    :inputs
    ((x 10))

    :attributes
    ((a
      (handler-case
          (progn
            (the x)
            (error "Intentional handled error."))
        (simple-error ()
          :fallback)))))

  (let* ((self (make-instance 'journal-test-object-6))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a)))

    (5am:is (eq :fallback (the a)))

    (5am:is (slot-boundp a-basket 'adhoc::value))

    (5am:is
     (eq :fallback (adhoc::basket-value a-basket)))

    (5am:is
     (equal (list (list self 'a nil))
            (adhoc::dependents x-basket)))

    (setf (the x) 15)

    (5am:is
     (not (slot-boundp a-basket 'adhoc::value)))

    (5am:is (eq :fallback (the a)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-7
    ()

  (defobject journal-test-object-7 ()
    :inputs
    ((x 0))

    :attributes
    ((a
      (handler-case
          (the b)
        (division-by-zero ()
          :unavailable)))

     (b (/ 1 (the x)))))

  (let* ((self (make-instance 'journal-test-object-7))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a))
         (b-basket (adhoc::slot-basket self 'b)))

    (5am:is (eq :unavailable (the a)))

    (5am:is (slot-boundp a-basket 'adhoc::value))

    (5am:is
     (not (slot-boundp b-basket 'adhoc::value)))

    (5am:is (null (adhoc::dependents x-basket)))

    (5am:is
     (equal (list (list self 'a nil))
            (adhoc::dependents b-basket)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-8
    ()

  (defobject journal-test-object-8 ()
    :inputs
    ((x 10)
     (y 20)
     (fail? nil))

    :attributes
    ((a
      (let ((value (the x)))
        (when (the fail?)
          (the y)
          (error "Intentional reevaluation failure."))
        value))))

  (let* ((self (make-instance 'journal-test-object-8))
         (x-basket (adhoc::slot-basket self 'x))
         (y-basket (adhoc::slot-basket self 'y))
         (fail-basket (adhoc::slot-basket self 'fail?))
         (a-basket (adhoc::slot-basket self 'a)))

    (5am:is (= 10 (the a)))

    (let ((original-record
            (first (adhoc::dependents x-basket))))

      (5am:is (not (null original-record)))

      ;; Invalidate A without removing its dependency on X.

      (setf (the fail?) t)

      (5am:is
       (not (slot-boundp a-basket 'adhoc::value)))

      (5am:signals simple-error
        (the a))

      ;; The existing record must survive.

      (5am:is
       (eq original-record
           (first (adhoc::dependents x-basket))))

      (5am:is
       (= 1 (length (adhoc::dependents x-basket))))

      ;; Newly introduced records must not survive.

      (5am:is (null (adhoc::dependents y-basket)))
      (5am:is (null (adhoc::dependents fail-basket))))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-9
    ()

  (defobject journal-test-object-9 ()
    :inputs
    ((x -10))

    :attributes
    ((a :modifiable
        (:validator
         (if (minusp value)
             (error "Negative value.")
             value))
        (the x))))

  (let* ((self (make-instance 'journal-test-object-9))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a)))

    (5am:signals simple-error
      (the a))

    (5am:is (null (adhoc::dependents x-basket)))

    (5am:is
     (not (slot-boundp a-basket 'adhoc::value)))

    (setf (the x) 10)

    (5am:is (= 10 (the a)))

    (5am:is
     (equal (list (list self 'a nil))
            (adhoc::dependents x-basket)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-10
    ()

  (defobject journal-test-child-10 ())

  (defobject journal-test-object-10 ()
    :inputs
    ((child-type 42))

    :components
    ((child :type (the child-type))))

  (let* ((self (make-instance 'journal-test-object-10))
         (type-basket (adhoc::slot-basket self 'child-type))
         (child-basket (adhoc::slot-basket self 'child)))

    (5am:signals error
      (the child))

    (5am:is (null (adhoc::dependents type-basket)))

    (5am:is
     (not (slot-boundp child-basket 'adhoc::value)))

    (setf (the child-type) 'journal-test-child-10)

    (5am:is
     (typep (the child) 'journal-test-child-10))

    (5am:is
     (equal (list (list self 'child nil))
            (adhoc::dependents type-basket)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-11
    ()

  (defobject journal-test-child-11 ())

  (defobject journal-test-object-11 ()
    :inputs
    ((member-count -1))

    :components
    ((members :type 'journal-test-child-11
              :aggregate (:size (the member-count)))))

  (let* ((self (make-instance 'journal-test-object-11))
         (count-basket
           (adhoc::slot-basket self 'member-count))
         (aggregate
           (adhoc::slot-basket self 'members)))

    (5am:signals error
      (the members))

    (5am:is (null (adhoc::dependents count-basket)))

    (5am:is
     (not (slot-boundp aggregate 'adhoc::value)))

    (setf (the member-count) 3)

    (5am:is (eq aggregate (the members)))

    (5am:is
     (= 3
        (length (adhoc::basket-value aggregate))))

    (5am:is
     (equal (list (list self 'members nil))
            (adhoc::dependents count-basket)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-12
    ()

  (defobject journal-test-child-12 ()
    :inputs
    ((a 0)))

  (defobject journal-test-object-12 ()
    :inputs
    ((x 10)
     (y 20))

    :components
    ((child :type 'journal-test-child-12

            :@ (progn
                 (the x)
                 nil)

            a (progn
                (the y)
                (error "Intentional input failure.")))))

  (let* ((self (make-instance 'journal-test-object-12))
         (child (the child))
         (x-basket (adhoc::slot-basket self 'x))
         (y-basket (adhoc::slot-basket self 'y))
         (a-basket (adhoc::slot-basket child 'a)))

    (5am:signals simple-error
      (send child a))

    (5am:is (null (adhoc::dependents x-basket)))
    (5am:is (null (adhoc::dependents y-basket)))

    (5am:is
     (not (slot-boundp a-basket 'adhoc::value)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-13
    ()

  (defobject journal-test-child-13 ()
    :attributes
    ((x 10)))

  (defobject journal-test-object-13 ()
    :components
    ((child :type 'journal-test-child-13))

    :attributes
    ((a
      (the child x)
      (error "Intentional class dependency failure."))))

  (let* ((self (make-instance 'journal-test-object-13))
         (child (the child))
         (class (class-of child))
         (child-basket (adhoc::slot-basket self 'child))
         (x-basket (adhoc::slot-basket child 'x)))

    (5am:signals simple-error
      (the a))

    (5am:is (null (adhoc::dependents x-basket)))
    (5am:is (null (adhoc::dependents child-basket)))

    ;; The nested evaluation of X succeeded.

    (5am:is (slot-boundp x-basket 'adhoc::value))

    (bt:with-lock-held
        ((adhoc::class-dependents-lock class))

      ;; The object key itself must have been removed.

      (5am:is
       (not
        (nth-value
         1
         (gethash self
                  (adhoc::class-dependents class))))))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-14
    ()

  (defobject journal-test-child-14 ()
    :attributes
    ((x 10)))

  (defobject journal-test-object-14 ()
    :components
    ((child :type 'journal-test-child-14))

    :attributes
    ((a
      (the child x)
      (the b)
      (error "Intentional outer evaluation failure."))

     (b (* 2 (the child x)))))

  (let* ((self (make-instance 'journal-test-object-14))
         (child (the child))
         (class (class-of child))
         (x-basket (adhoc::slot-basket child 'x))
         (b-basket (adhoc::slot-basket self 'b)))

    (5am:signals simple-error
      (the a))

    (5am:is (= 20 (adhoc::basket-value b-basket)))

    (5am:is
     (equal (list (list self 'b nil))
            (adhoc::dependents x-basket)))

    (bt:with-lock-held
        ((adhoc::class-dependents-lock class))

      (5am:is
       (equal '((b nil))
              (gethash self
                       (adhoc::class-dependents class)))))

    ;; Verify that the surviving class dependency works.

    (defobject journal-test-child-14 ()
      :attributes
      ((x 15)))

    (5am:is
     (not (slot-boundp b-basket 'adhoc::value)))

    (5am:is (= 30 (the b)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-15
    ()

  (defobject journal-test-object-15 ()
    :inputs
    ((x 10)
     (fail? t))

    :attributes
    ((a
      (let ((value (the b)))
        (when (the fail?)
          (error "Intentional evaluation failure."))
        value))

     (b :uncached (* 2 (the x)))))

  (let* ((self (make-instance 'journal-test-object-15))
         (x-basket (adhoc::slot-basket self 'x)))

    (5am:signals simple-error
      (the a))

    (5am:is (null (adhoc::dependents x-basket)))

    (setf (the fail?) nil)

    (5am:is (= 20 (the a)))

    ;; X depends neither on the uncached attribute's
    ;; identity nor on its evaluation stack entry.

    (5am:is
     (equal (list (list self 'a nil))
            (adhoc::dependents x-basket)))

    (setf (the x) 15)

    (5am:is (= 30 (the a)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-16
    ()

  (defobject journal-test-child-16 ())

  (defobject journal-test-object-16 ()
    :inputs
    ((x 10))

    :components
    ((members :aggregate (:size 2)
              :type
              (progn
                (the x)
                (if (zerop (first indices))
                    'journal-test-child-16
                    42)))))

  (let* ((self (make-instance 'journal-test-object-16))
         (aggregate (the members))
         (x-basket (adhoc::slot-basket self 'x))
         (member-0 (funcall aggregate 0)))

    (5am:is (typep member-0 'journal-test-child-16))

    (5am:signals error
      (funcall aggregate 1))

    (5am:is
     (equal (list (list aggregate 'members '(0)))
            (adhoc::dependents x-basket)))

    (5am:is (eq member-0 (funcall aggregate 0)))

    (5am:is
     (not
      (slot-boundp
       (adhoc::find-existing-dependent-basket
        aggregate 'members '(1))
       'adhoc::value)))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test dependency-capture-journal-17
    ()

  (defobject journal-test-child-17 ())

  (defobject journal-test-object-17 ()
    :inputs
    ((x 10))

    :components
    ((members :type 'journal-test-child-17
              :aggregate
              (:indices
               (progn
                 (the x)
                 (error "Intentional indices failure."))))))

  (let* ((self (make-instance 'journal-test-object-17))
         (aggregate (the members))
         (x-basket (adhoc::slot-basket self 'x))
         (indices-basket
           (adhoc::slot-basket aggregate 'indices)))

    (5am:signals simple-error
      (send aggregate indices))

    (5am:is (null (adhoc::dependents x-basket)))

    (5am:is
     (not (slot-boundp indices-basket 'adhoc::value)))

    (bt:with-lock-held
        ((adhoc::class-dependents-lock (class-of self)))

      (5am:is
       (not
        (nth-value
         1
         (gethash
          aggregate
          (adhoc::class-dependents (class-of self)))))))

    (5am:is
     (null adhoc::%dependency-capture-journals%))))

(5am:test invalidation-plan-1
    ()

  (defobject invalidation-plan-object-1 ()
    :inputs
    ((x 10))

    :attributes
    ((a (* 2 (the x)))
     (b (* 2 (the a)))))

  (let* ((self (make-instance 'invalidation-plan-object-1))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a))
         (b-basket (adhoc::slot-basket self 'b))
         (baskets (list x-basket a-basket b-basket)))

    (setf (the x) 15)

    (5am:is (= 60 (the b)))

    (bt:with-recursive-lock-held
        ((slot-value self 'adhoc::root-lock))

      (let* ((original-values
               (mapcar #'adhoc::basket-value baskets))

             (original-statuses
               (mapcar #'adhoc::basket-status baskets))

             (original-dependents
               (mapcar #'adhoc::dependents baskets))

             (plan-1
               (adhoc::collect-invalidation-plan x-basket))

             (plan-2
               (adhoc::collect-invalidation-plan x-basket)))

        (5am:is
         (equal (list (list self 'a nil)
                      (list self 'b nil))
                (adhoc::invalidation-plan-dependents plan-1)))

        (5am:is
         (equal baskets
                (adhoc::invalidation-plan-baskets plan-1)))

        (5am:is
         (equal (adhoc::invalidation-plan-dependents plan-1)
                (adhoc::invalidation-plan-dependents plan-2)))

        (5am:is
         (equal (adhoc::invalidation-plan-baskets plan-1)
                (adhoc::invalidation-plan-baskets plan-2)))

        (loop for basket in baskets
              for value in original-values
              for status in original-statuses
              for dependents in original-dependents

              do
                 (5am:is
                  (slot-boundp basket 'adhoc::value))

                 (5am:is
                  (eql value (adhoc::basket-value basket)))

                 (5am:is
                  (eq status (adhoc::basket-status basket)))

                 (5am:is
                  (eq dependents
                      (adhoc::dependents basket))))))))

(5am:test invalidation-plan-2
    ()

  (defobject invalidation-plan-object-2 ()
    :inputs
    ((x 10))

    :attributes
    ((a (* 2 (the x)))
     (b (* 3 (the x)))
     (c (+ (the a) (the b)))
     (d (1+ (the c)))))

  (let* ((self (make-instance 'invalidation-plan-object-2))
         (x-basket (adhoc::slot-basket self 'x)))

    (5am:is (= 51 (the d)))

    (bt:with-recursive-lock-held
        ((slot-value self 'adhoc::root-lock))

      (let* ((plan
               (adhoc::collect-invalidation-plan x-basket))

             (dependents
               (adhoc::invalidation-plan-dependents plan))

             (baskets
               (adhoc::invalidation-plan-baskets plan)))

        (5am:is (= 4 (length dependents)))

        (5am:is (= 5 (length baskets)))

        (dolist (slot-name '(a b c d))

          (5am:is
           (= 1
              (count (list self slot-name nil)
                     dependents
                     :test #'equal))))

        (dolist (slot-name '(x a b c d))

          (5am:is
           (= 1
              (count (adhoc::slot-basket self slot-name)
                     baskets
                     :test #'eq))))))))

(5am:test invalidation-plan-3
    ()

  (defobject invalidation-plan-object-3 ()
    :inputs
    ((x 10)
     (a (* 2 (the x))))

    :attributes
    ((b (* 2 (the a)))
     (c (* 3 (the x)))))

  (let* ((self (make-instance 'invalidation-plan-object-3))
         (x-basket (adhoc::slot-basket self 'x)))

    (5am:is (= 40 (the b)))
    (5am:is (= 30 (the c)))

    (bt:with-recursive-lock-held
        ((slot-value self 'adhoc::root-lock))

      ;; C was registered after A and therefore appears
      ;; first in X's dependency list.

      (5am:is
       (equal (list self 'c nil)
              (first (adhoc::dependents x-basket))))

      (let ((plan
              (adhoc::collect-invalidation-plan x-basket)))

        (5am:is
         (equal (list (list self 'a nil)
                      (list self 'c nil)
                      (list self 'b nil))
                (adhoc::invalidation-plan-dependents
                 plan)))))))

(5am:test invalidation-plan-4
    ()

  (defobject invalidation-plan-object-4 ()
    :inputs
    ((x 10))

    :attributes
    ((a (* 2 (the x)))
     (b (* 2 (the a)))))

  (let* ((self (make-instance 'invalidation-plan-object-4))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a))
         (b-basket (adhoc::slot-basket self 'b)))

    (5am:is (= 40 (the b)))

    (bt:with-recursive-lock-held
        ((slot-value self 'adhoc::root-lock))

      (let ((original-dependents
              (adhoc::dependents b-basket)))

        (unwind-protect

             (progn

               ;; Introduce B -> A, completing a cycle.

               (push (list self 'a nil)
                     (adhoc::dependents b-basket))

               (let* ((cycle-dependents
                        (adhoc::dependents b-basket))

                      (plan
                        (adhoc::collect-invalidation-plan
                         x-basket)))

                 (5am:is
                  (equal (list (list self 'a nil)
                               (list self 'b nil))
                         (adhoc::invalidation-plan-dependents
                          plan)))

                 (5am:is
                  (equal (list x-basket a-basket b-basket)
                         (adhoc::invalidation-plan-baskets
                          plan)))

                 (5am:is
                  (eq cycle-dependents
                      (adhoc::dependents b-basket)))

                 (5am:is
                  (= 40 (adhoc::basket-value b-basket)))))

          (setf (adhoc::dependents b-basket)
                original-dependents))))))

(5am:test invalidation-plan-5
    ()

  (defobject invalidation-plan-object-5 ()
    :inputs
    ((x 10))

    :attributes
    ((a (* 2 (the x)))
     (b (* 2 (the a)))
     (c (* 2 (the b)))))

  (let* ((self (make-instance 'invalidation-plan-object-5))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a))
         (b-basket (adhoc::slot-basket self 'b))
         (c-basket (adhoc::slot-basket self 'c))
         (baskets (list x-basket a-basket b-basket c-basket)))

    (5am:is (= 80 (the c)))

    (let ((original-c-dependents
            (adhoc::dependents c-basket)))

      (unwind-protect

           (progn

             ;; Introduce an invalid four-element record.

             (push (list self 'a nil :invalid)
                   (adhoc::dependents c-basket))

             (let ((original-values
                     (mapcar #'adhoc::basket-value baskets))

                   (original-statuses
                     (mapcar #'adhoc::basket-status baskets))

                   (original-dependents
                     (mapcar #'adhoc::dependents baskets)))

               (5am:signals error
                 (setf (the x) 20))

               (loop for basket in baskets
                     for value in original-values
                     for status in original-statuses
                     for dependents in original-dependents

                     do
                        (5am:is
                         (slot-boundp basket 'adhoc::value))

                        (5am:is
                         (eql value
                              (adhoc::basket-value basket)))

                        (5am:is
                         (eq status
                             (adhoc::basket-status basket)))

                        (5am:is
                         (eq dependents
                             (adhoc::dependents basket))))))

        (setf (adhoc::dependents c-basket)
              original-c-dependents)))

    ;; Verify recovery after removing the malformed record.

    (setf (the x) 20)

    (5am:is (= 160 (the c)))))

(5am:test invalidation-plan-6
    ()

  (defobject invalidation-plan-object-6 ()
    :inputs
    ((x 10))

    :attributes
    ((a (* 2 (the x)))
     (b (* 2 (the a)))))

  (let* ((self (make-instance 'invalidation-plan-object-6))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a))
         (b-basket (adhoc::slot-basket self 'b))
         (baskets (list x-basket a-basket b-basket)))

    (5am:is (= 40 (the b)))

    (let ((original-b-dependents
            (adhoc::dependents b-basket)))

      (unwind-protect

           (progn

             (push (list self 'a nil :invalid)
                   (adhoc::dependents b-basket))

             (let ((original-values
                     (mapcar #'adhoc::basket-value baskets))

                   (original-statuses
                     (mapcar #'adhoc::basket-status baskets))

                   (original-dependents
                     (mapcar #'adhoc::dependents baskets)))

               (5am:signals error
                 (slot-makunbound self 'x))

               (loop for basket in baskets
                     for value in original-values
                     for status in original-statuses
                     for dependents in original-dependents

                     do
                        (5am:is
                         (slot-boundp basket 'adhoc::value))

                        (5am:is
                         (eql value
                              (adhoc::basket-value basket)))

                        (5am:is
                         (eq status
                             (adhoc::basket-status basket)))

                        (5am:is
                         (eq dependents
                             (adhoc::dependents basket))))))

        (setf (adhoc::dependents b-basket)
              original-b-dependents)))

    ;; A subsequent successful operation must invalidate
    ;; the complete dependent closure.

    (slot-makunbound self 'x)

    (dolist (basket baskets)

      (5am:is
       (not (slot-boundp basket 'adhoc::value)))

      (5am:is
       (null (adhoc::dependents basket))))

    (5am:is (= 40 (the b)))))

(5am:test invalidation-plan-7
    ()

  (defobject invalidation-plan-object-7 ()
    :inputs
    ((x 10)
     (y 20))

    :attributes
    ((a (* 2 (the x)))
     (b (* 2 (the a)))
     (c (* 2 (the y)))))

  (let* ((self (make-instance 'invalidation-plan-object-7))
         (x-basket (adhoc::slot-basket self 'x))
         (y-basket (adhoc::slot-basket self 'y))
         (a-basket (adhoc::slot-basket self 'a))
         (b-basket (adhoc::slot-basket self 'b))
         (c-basket (adhoc::slot-basket self 'c)))

    (5am:is (= 40 (the b)))
    (5am:is (= 40 (the c)))

    (let ((original-y-dependents
            (adhoc::dependents y-basket)))

      (setf (the x) 15)

      (5am:is (= 15 (adhoc::basket-value x-basket)))

      (5am:is
       (eq :set (adhoc::basket-status x-basket)))

      (5am:is
       (not (slot-boundp a-basket 'adhoc::value)))

      (5am:is
       (not (slot-boundp b-basket 'adhoc::value)))

      (dolist (basket (list x-basket a-basket b-basket))

        (5am:is
         (null (adhoc::dependents basket))))

      ;; The independent portion of the graph survives.

      (5am:is (slot-boundp c-basket 'adhoc::value))

      (5am:is (= 40 (adhoc::basket-value c-basket)))

      (5am:is
       (eq original-y-dependents
           (adhoc::dependents y-basket))))

    ;; Reevaluation must establish fresh dependency records.

    (5am:is (= 60 (the b)))

    (5am:is
     (equal (list (list self 'a nil))
            (adhoc::dependents x-basket)))

    (5am:is
     (equal (list (list self 'b nil))
            (adhoc::dependents a-basket)))))

(5am:test invalidation-plan-8
    ()

  (defobject invalidation-plan-object-8 ()
    :inputs
    ((x 10))

    :attributes
    ((a (* 2 (the x)))
     (b (* 3 (the x)))))

  (let* ((self (make-instance 'invalidation-plan-object-8))
         (x-basket (adhoc::slot-basket self 'x))
         (a-basket (adhoc::slot-basket self 'a)))

    (5am:is (= 20 (the a)))

    (bt:with-recursive-lock-held
        ((slot-value self 'adhoc::root-lock))

      (5am:is
       (null
        (adhoc::find-existing-dependent-basket
         self 'b nil)))

      (let ((original-dependents
              (adhoc::dependents x-basket)))

        (unwind-protect

             (progn

               (push (list self 'b nil)
                     (adhoc::dependents x-basket))

               (push (list self 'nonexistent-slot nil)
                     (adhoc::dependents x-basket))

               (let* ((augmented-dependents
                        (adhoc::dependents x-basket))

                      (plan
                        (adhoc::collect-invalidation-plan
                         x-basket)))

                 (5am:is
                  (equal (list (list self 'a nil))
                         (adhoc::invalidation-plan-dependents
                          plan)))

                 (5am:is
                  (equal (list x-basket a-basket)
                         (adhoc::invalidation-plan-baskets
                          plan)))

                 (5am:is
                  (eq augmented-dependents
                      (adhoc::dependents x-basket)))

                 (5am:is
                  (null
                   (adhoc::find-existing-dependent-basket
                    self 'b nil)))))

          (setf (adhoc::dependents x-basket)
                original-dependents))))))

(5am:test invalidation-plan-9
    ()

  (defobject invalidation-plan-child-9 ())

  (defobject invalidation-plan-object-9 ()
    :inputs
    ((x 10))

    :components
    ((members
      :aggregate (:size 3)
      :type
      (progn
        (the x)
        'invalidation-plan-child-9))))

  (let* ((self (make-instance 'invalidation-plan-object-9))
         (aggregate (the members))
         (x-basket (adhoc::slot-basket self 'x))
         (member-0 (funcall aggregate 0))
         (member-1 (funcall aggregate 1))

         (basket-0
           (adhoc::find-existing-dependent-basket
            aggregate 'members '(0)))

         (basket-1
           (adhoc::find-existing-dependent-basket
            aggregate 'members '(1))))

    (bt:with-recursive-lock-held
        ((slot-value self 'adhoc::root-lock))

      (let* ((original-dependents
               (adhoc::dependents x-basket))

             (plan
               (adhoc::collect-invalidation-plan x-basket))

             (dependents
               (adhoc::invalidation-plan-dependents plan))

             (baskets
               (adhoc::invalidation-plan-baskets plan)))

        (5am:is (= 2 (length dependents)))
        (5am:is (= 3 (length baskets)))

        (5am:is
         (member (list aggregate 'members '(0))
                 dependents
                 :test #'equal))

        (5am:is
         (member (list aggregate 'members '(1))
                 dependents
                 :test #'equal))

        (5am:is
         (member basket-0 baskets :test #'eq))

        (5am:is
         (member basket-1 baskets :test #'eq))

        (5am:is
         (eq original-dependents
             (adhoc::dependents x-basket)))

        (5am:is
         (eq member-0 (adhoc::basket-value basket-0)))

        (5am:is
         (eq member-1 (adhoc::basket-value basket-1)))

        ;; Planning must not allocate the third member.

        (5am:is
         (null
          (adhoc::find-existing-dependent-basket
           aggregate 'members '(2))))))

    (setf (the x) 20)

    (5am:is
     (not (slot-boundp basket-0 'adhoc::value)))

    (5am:is
     (not (slot-boundp basket-1 'adhoc::value)))

    (5am:is
     (null (adhoc::dependents x-basket)))

    ;; The aggregate storage itself remains valid.

    (5am:is
     (slot-boundp aggregate 'adhoc::value))

    (5am:is
     (not (eq member-0 (funcall aggregate 0))))

    (5am:is
     (not (eq member-1 (funcall aggregate 1))))))
