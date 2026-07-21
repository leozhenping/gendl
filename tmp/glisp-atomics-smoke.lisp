(in-package :com.genworks.lisp)

(defmacro cas-car (cons old new)
  "Atomic compare-and-swap on (car CONS): if (car CONS) is EQ to OLD,
store NEW and return T, else return NIL.  Arguments are evaluated
once, in the order CONS, OLD, NEW."
  #+sbcl
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (eq ,o (sb-ext:compare-and-swap (car ,c) ,o ,new))))
  #+ccl
  `(ccl::%rplaca-conditional ,cons ,old ,new)
  #+allegro
  (let ((c (gensym "CONS")) (o (gensym "OLD")) (n (gensym "NEW")))
    `(let ((,c ,cons) (,o ,old) (,n ,new))
       (excl:atomic-conditional-setf (car ,c) ,n ,o)))
  #-(or allegro sbcl ccl)
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (when (eq (car ,c) ,o) (setf (car ,c) ,new) t))))

(defmacro cas-cdr (cons old new)
  "Atomic compare-and-swap on (cdr CONS): if (cdr CONS) is EQ to OLD,
store NEW and return T, else return NIL.  Arguments are evaluated
once, in the order CONS, OLD, NEW."
  #+sbcl
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (eq ,o (sb-ext:compare-and-swap (cdr ,c) ,o ,new))))
  #+ccl
  `(ccl::%rplacd-conditional ,cons ,old ,new)
  #+allegro
  (let ((c (gensym "CONS")) (o (gensym "OLD")) (n (gensym "NEW")))
    `(let ((,c ,cons) (,o ,old) (,n ,new))
       (excl:atomic-conditional-setf (cdr ,c) ,n ,o)))
  #-(or allegro sbcl ccl)
  (let ((c (gensym "CONS")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,o ,old))
       (when (eq (cdr ,c) ,o) (setf (cdr ,c) ,new) t))))

(defmacro atomic-exchange-car (cons new)
  "Atomically store NEW into (car CONS), returning the previous value.
Implemented as a CAS retry loop over CAS-CAR."
  (let ((c (gensym "CONS")) (n (gensym "NEW")) (o (gensym "OLD")))
    `(let ((,c ,cons) (,n ,new))
       (loop for ,o = (car ,c)
             when (cas-car ,c ,o ,n) return ,o))))

(defmacro atomic-push-car (item cons)
  "Atomically push ITEM onto the list held in (car CONS), returning the
new list head.  Lock-free CAS retry loop; safe against concurrent
ATOMIC-PUSH-CAR and ATOMIC-EXCHANGE-CAR on the same cell."
  (let ((c (gensym "CONS")) (i (gensym "ITEM")) (o (gensym "OLD")) (n (gensym "NEW")))
    `(let ((,c ,cons) (,i ,item))
       (loop for ,o = (car ,c)
             for ,n = (cons ,i ,o)
             when (cas-car ,c ,o ,n) return ,n))))

(export '(cas-car cas-cdr atomic-exchange-car atomic-push-car) :com.genworks.lisp)
