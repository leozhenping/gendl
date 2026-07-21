;; Auto-extracted from the canonical sources by the session tooling.
;; Loads the structural thread-safety prototype into a live image
;; whose core was built before these forms existed. Single source of
;; truth remains the files under base/; regenerate rather than edit.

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

(defun make-recursive-lock (name)
  "Return a recursive (reentrant) lock object named NAME, native to the
host Lisp.  On unsupported Lisps this degrades to a no-op token."
  #+sbcl (sb-thread:make-mutex :name name)
  #+ccl (ccl:make-lock name)
  #+allegro (mp:make-process-lock :name name)
  #-(or sbcl ccl allegro) name)

(defmacro with-recursive-lock-held ((lock) &body body)
  "Evaluate BODY holding LOCK (made by MAKE-RECURSIVE-LOCK).  Reentrant
in the same thread on all supported Lisps."
  #+sbcl `(sb-thread:with-recursive-lock (,lock) ,@body)
  #+ccl `(ccl:with-lock-grabbed (,lock) ,@body)
  #+allegro `(mp:with-process-lock (,lock) ,@body)
  #-(or sbcl ccl allegro) `(progn ,lock ,@body))

(defun current-thread ()
  "Return an object identifying the current thread (EQ-comparable)."
  #+sbcl sb-thread:*current-thread*
  #+ccl ccl:*current-process*
  #+allegro mp:*current-process*
  #-(or sbcl ccl allegro) nil)

(defun thread-yield ()
  "Politely yield the processor to other runnable threads."
  #+sbcl (sb-thread:thread-yield)
  #+ccl (ccl:process-allow-schedule)
  #+allegro (mp:process-allow-schedule)
  #-(or sbcl ccl allegro) nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
(export '(cas-car cas-cdr atomic-exchange-car atomic-push-car
          make-recursive-lock with-recursive-lock-held current-thread thread-yield)
        :com.genworks.lisp))

(in-package :gendl)

(defvar *compile-structural-thread-safety?* nil
  "Boolean. This is a compile-time switch, mirroring *compile-dependency-tracking?*.
When non-nil at the time dependency-tracked slot accessors are compiled, the
generated demand code uses the structural thread-safety discipline from
tmp/gendl-kb-referencing-thread-safety-design.md: a compute-once placeholder
claimed by CAS so exactly one thread computes a virgin/invalidated slot
(Race A), with dependency edges recorded through the append-only atomic
notify log in ADD-NOTIFY-CONS (Races B/C).  PROTOTYPE -- default NIL, which
compiles the legacy (thread-unsafe, response-lock-guarded) demand code.")

(defvar *run-with-structural-thread-safety?* nil
  "Boolean. Runtime switch, mirroring *run-with-dependency-tracking?*.  When
non-nil, ADD-NOTIFY-CONS records dependency edges by lock-free atomic push
onto the slot's notify list (an append-only log in degenerate-alist form:
one (object message) entry per edge, duplicates tolerated, deduplication
implicit in the idempotence of invalidation) instead of the legacy
non-atomic assoc/pushnew mutation with list-to-hash promotion.  Off by
default; intended to be enabled together with code compiled under
*compile-structural-thread-safety?*.  Flipping it on a live image with
hash-promoted notify structures already in play falls back to the legacy
path for those cells (mixed mode is tolerated but not the tested
configuration).")

(eval-when (:compile-toplevel :load-toplevel :execute)
(export '(*compile-structural-thread-safety?* *run-with-structural-thread-safety?*) :gendl))

(defstruct (%computing-marker% (:constructor %make-computing-marker% (owner)))
  (owner nil :read-only t))

(defparameter *slot-init-lock-count* 64)

(defparameter *slot-init-locks*
  (let ((locks (make-array *slot-init-lock-count*)))
    (dotimes (n *slot-init-lock-count* locks)
      (setf (svref locks n)
	    (glisp:make-recursive-lock (format nil "gdl-slot-init-~a" n))))))

(defun %slot-init-lock (self)
  (svref *slot-init-locks* (mod (sxhash self) *slot-init-lock-count*)))

(defun %demand-value-structurally% (self message reader writer compute need?)
  "Compute-once demand discipline for one slot (Race A) with edge recording
through ADD-NOTIFY-CONS (which, under *run-with-structural-thread-safety?*,
appends to the lock-free notify log -- Races B/C).  READER and WRITER
close over the slot accessor; COMPUTE closes over the rule body with the
usual *notify-cons* rebinding.  Returns the slot's value cell, a cons
whose FIRST is the value.  Publication uses CAS, which doubles as a
memory barrier on all supported implementations."
  (loop
     (let ((cell (funcall reader)))
       (cond
	 ;; Virgin slot: bare symbol, nothing to CAS on.  Box it to the
	 ;; invalidated shape under a striped per-object lock, then retry.
	 ((eq cell 'gdl-rule::%unbound%)
	  (glisp:with-recursive-lock-held ((%slot-init-lock self))
	    (when (eq (funcall reader) 'gdl-rule::%unbound%)
	      (funcall writer (list 'gdl-rule::%unbound%)))))
	 ((not (consp cell))
	  (error "Unexpected slot cell ~s demanding ~s on ~s." cell message self))
	 ;; Unbound box (virgin-boxed or invalidated): try to claim it.
	 ((eq (car cell) 'gdl-rule::%unbound%)
	  (let ((marker (%make-computing-marker% (glisp:current-thread))))
	    (when (glisp:cas-car cell 'gdl-rule::%unbound% marker)
	      ;; Claim won: compute exactly once, publish in place.
	      (let ((new-value (funcall compute)))
		(if (eql new-value 'gdl-rule:%not-handled%)
		    (progn ;; release the claim before dispatching not-handled
		      (glisp:cas-car cell marker 'gdl-rule::%unbound%)
		      (not-handled self message)
		      (return (list 'gdl-rule:%not-handled%)))
		    (progn
		      ;; Rebuild the tail: notify log seeded with our own
		      ;; initial edge.  Truncates any invalidation old-value
		      ;; tail, exactly as the legacy fresh (value notify)
		      ;; write did.  Cell identity is preserved.
		      (setf (cdr cell)
			    (list (when need? (list (copy-list *notify-cons*)))))
		      (glisp:cas-car cell marker new-value)
		      (return cell)))))))
	 ;; Another thread holds the claim: wait for publication.
	 ((typep (car cell) '%computing-marker%)
	  (if (eq (%computing-marker%-owner (car cell)) (glisp:current-thread))
	      (error "Recursive demand of ~s on ~s from within its own computation
\(undetected circular reference?)." message self)
	      (glisp:thread-yield)))
	 ;; Bound: record our dependency edge and return.
	 (t
	  (when need? (add-notify-cons *notify-cons* cell self message))
	  (return cell))))))

(let ((value '+value+ #+nil(gensym)) (need? '+need?+ #+nil (gensym)))
  (defmacro with-dependency-tracking ((message-symbol &optional (self-sym 'self)) &rest body)
    (if *compile-structural-thread-safety?*
	;;
	;; Structural (thread-safe) expansion -- PROTOTYPE.
	;;
	`(let ((,need? (and *run-with-dependency-tracking?* *notify-cons* *root-checking-enabled?*
			    (or (and (find-class 'gdl-remote nil) (typep (first *notify-cons*) 'gdl-remote))
				(same-tree? ,self-sym (first *notify-cons*))))))
	   ,(when *compile-circular-reference-detection?*
	      `(when (and *run-with-circular-reference-detection?*
			  (member (list ,self-sym ',message-symbol) *till-now* :test #'equalp))
		 (error "Circular reference detected")))
	   (first (%demand-value-structurally%
		   ,self-sym ',message-symbol
		   #'(lambda () (,message-symbol ,self-sym))
		   #'(lambda (%new-cell%) (setf (,message-symbol ,self-sym) %new-cell%))
		   #'(lambda ()
		       (let* ,(remove nil
				      (list (when *compile-dependency-tracking?*
					      `(*notify-cons* (when *run-with-dependency-tracking?*
								(list ,self-sym ',message-symbol))))
					    (when *compile-circular-reference-detection?*
					      `(*till-now* (when *run-with-circular-reference-detection?*
							     (cons (list ,self-sym ',message-symbol)
								   *till-now*))))))
			 ,@body))
		   ,need?)))
	;;
	;; Legacy expansion -- unchanged.
	;;
	`(let ((,value (,message-symbol ,self-sym))
	       ;;
	       ;; FLAG - this gets invoked far too often - must analyze this. Also, *root-checking-enabled*
	       ;  should result in need defaulting to t, not nil, and the same-tree check being skipped.
	       ;;
	       (,need? (and *run-with-dependency-tracking?* *notify-cons* *root-checking-enabled?*
			    ;;
			    ;; FLAG -- check that remotes are effectively from same tree as well
			    ;;
			    (or (and (find-class 'gdl-remote nil) (typep (first *notify-cons*) 'gdl-remote))
				(same-tree? ,self-sym (first *notify-cons*))))))


	   ,(when *compile-circular-reference-detection?*
	      `(when (and *run-with-circular-reference-detection?*
			  (member (list ,self-sym ',message-symbol) *till-now* :test #'equalp))
		 (error "Circular reference detected")))

	   (if (eq (first (ensure-list ,value)) 'gdl-rule::%unbound%)
	       (progn (setq ,value (list (let* ,(remove nil
						 (list (when *compile-dependency-tracking?*
							 `(*notify-cons* (when *run-with-dependency-tracking?*
									   (list ,self-sym ',message-symbol))))
						       (when *compile-circular-reference-detection?*
							 `(*till-now* (when *run-with-circular-reference-detection?*
									(cons (list ,self-sym ',message-symbol)
									      *till-now*))))))
					   ,@body)
					 (when ,need? (list (copy-list *notify-cons*)))))
		      (if (not (eql (first ,value) 'gdl-rule:%not-handled%))
			  (setf (,message-symbol ,self-sym) ,value)
			  ;;(without-interrupts (setf (,message-symbol ,self-sym) ,value))

			  (progn (setq ,need? nil)
				 (not-handled ,self-sym ',message-symbol))))
	       (when ,need? (add-notify-cons *notify-cons* ,value ,self-sym ',message-symbol)))

	   (first ,value)))))

(defun add-notify-cons (notify-cons value &optional self message)
  ;;
  ;; FLAG -- this was added as a fix for github Issue #69, but causes
  ;; a regression by polluting the dependency graph with normal objects 
  ;; which may then become unbound spuriously. Retracted until a more
  ;; benign fix for Issue #69 can be determined. 
  ;;
  ;;(declare (ignore self message))
  ;;
  ;; FLAG -- we put back the extra tracking of notify-cons but only if
  ;; the message does not name a GDL object -- we don't want those
  ;; being the target of dependencies or they can be orphaned.
  ;;
  (when (and self message)
    (let ((aggregate  (gdl-acc::%aggregate% (first notify-cons))))
      (when (and (consp aggregate) (first aggregate)
		 (not (consp (gdl-acc::%aggregate% self))))
	(let ((agg (first aggregate)))
	  (if agg
	      (let ((num-value (gdl-acc::number-of-elements agg)))
		(when (and (consp num-value)
			   (let ((value (funcall message self)))
			     (not 
			      (and (consp value) 
				   (typep (first value) 'gdl-basis)))))
		  (add-notify-cons (list self message) num-value)))

	      (let ((error-message (format nil "
!!! 

 Invalid internal Gendl data structure detected. 

  notify-cons = ~s

  aggregate = ~a

  value = ~s

  self = ~a

  message = ~s


!!!
"
					   notify-cons aggregate value self message)))
		(ecase *invalid-aggregate-behavior*
		  (:error (error error-message))
		  (:warn (warn error-message))
		  (nil ))))))))
  (let ((second (second value)))
    (if (and *run-with-structural-thread-safety?* (listp second))
	;;
	;; Structural thread-safety (PROTOTYPE, design doc D2): record the
	;; edge by lock-free atomic push onto the notify position, which is
	;; the CAR of the value cell's second cons.  The notify structure
	;; becomes an append-only log in degenerate-alist form -- each entry
	;; a fresh (object message) pair.  No assoc/pushnew dedup (duplicates
	;; are tolerated; invalidation is idempotent) and no list-to-hash
	;; promotion (Race C is gone by construction).  Cells already
	;; promoted to a hash by the legacy path fall through to the legacy
	;; branch below (mixed mode tolerated, not the tested configuration).
	;;
	(glisp:atomic-push-car (copy-list notify-cons) (cdr value))
	(if (and (listp second) (< (length second) *dep-hash-threshhold*))
	    (let ((matching-sublist (assoc (first notify-cons) (second value))))
	      (if matching-sublist (pushnew (second notify-cons) (rest matching-sublist))
		  (push (copy-list notify-cons) (second value))))
	    (progn
	      (when (listp second) (setf (second value) (alist-to-hash second)))
	      (pushnew (second notify-cons) (gethash (first notify-cons) (second value))))))))
