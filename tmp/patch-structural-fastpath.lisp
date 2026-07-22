;;;; patch-structural-fastpath.lisp -- live-image patch, auto-extracted from
;;;; base/source/utilities.lisp (2026-07-21): marker-escape snapshot fix in
;;;; %demand-value-structurally% + zero-allocation fast path and
;;;; dynamic-extent closures in the structural with-dependency-tracking
;;;; expansion.  Macro change takes effect on RECOMPILE of structural code.

(in-package :gdl)

(defun %demand-value-structurally% (self message reader writer compute need?)
  "Compute-once demand discipline for one slot (Race A) with edge recording
through ADD-NOTIFY-CONS (which, under *run-with-structural-thread-safety?*,
appends to the lock-free notify log -- Races B/C).  READER and WRITER
close over the slot accessor; COMPUTE closes over the rule body with the
usual *notify-cons* rebinding.  Returns a FRESH cons whose FIRST is the validated
value -- never the live cell: the caller's FIRST would otherwise re-read
a car that an invalidator may have re-claimed between our re-validation
and the read (marker-escape TOCTOU, found by the Allegro-SMP throughput
A/B 2026-07-21).  Publication and invalidation both go through
CAS on the cell's car (which doubles as a memory barrier on the supported
implementations): a failed publish means an invalidator stole our claim
mid-compute (our inputs changed under us), so we discard and retry.  The
bound path re-validates the car after recording its edge: if an
invalidation intervened, the edge may have missed the walk, so we retry
rather than return a value that would never be invalidated for us
(Race D, reader side).  The claim is released on ALL exits, including a
signaling rule body -- a leaked marker would strand every future
demander of the slot."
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
	 (t
	  (let ((current (car cell)))
	    (cond
	      ;; Unbound box (virgin-boxed or invalidated): try to claim it.
	      ((eq current 'gdl-rule::%unbound%)
	       (let ((marker (%make-computing-marker% (glisp:current-thread))))
		 (when (glisp:cas-car cell 'gdl-rule::%unbound% marker)
		   ;; Claim won: compute exactly once, publish in place.
		   (let ((resolved? nil))
		     (unwind-protect
			  (let ((new-value (funcall compute)))
			    (if (eql new-value 'gdl-rule:%not-handled%)
				(progn ;; release before dispatching not-handled
				  (glisp:cas-car cell marker 'gdl-rule::%unbound%)
				  (setq resolved? t)
				  (not-handled self message)
				  (return (list 'gdl-rule:%not-handled%)))
				(progn
				  ;; Rebuild the tail: notify log seeded with our
				  ;; own initial edge.  Truncates any invalidation
				  ;; old-value tail, exactly as the legacy fresh
				  ;; (value notify) write did.  Cell identity is
				  ;; preserved.
				  (setf (cdr cell)
					(list (when need? (list (copy-list *notify-cons*)))))
				  ;; Publish; a failed CAS means an invalidator
				  ;; stole the claim -- nothing left to release,
				  ;; fall through and retry.
				  (cond ((glisp:cas-car cell marker new-value)
					 (setq resolved? t)
					 (return (list new-value)))
					(t (setq resolved? t))))))
		       (unless resolved?
			 (glisp:cas-car cell marker 'gdl-rule::%unbound%)))))))
	      ;; Someone else computing (or setting): wait for publication.
	      ((typep current '%computing-marker%)
	       (if (eq (%computing-marker%-owner current) (glisp:current-thread))
		   (error "Recursive demand of ~s on ~s from within its own computation
\(undetected circular reference?)." message self)
		   (glisp:thread-yield)))
	      ;; Bound: record our dependency edge, re-validate, return.
	      (t
	       (when need? (add-notify-cons *notify-cons* cell self message))
	       (when (eq (car cell) current)
		 (return (list current)))))))))))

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
	   (block +wdt-structural+
	     ;;
	     ;; FAST PATH (2026-07-21, CCL GC-storm profiling): an
	     ;; unbound-context read (need? NIL) of an already-bound cell
	     ;; returns a one-time snapshot of the car with ZERO allocation
	     ;; and no out-of-line call.  Semantically the bound branch of
	     ;; %demand-value-structurally% minus edge recording: nothing
	     ;; recorded means nothing to orphan, so no re-validation is
	     ;; required -- same linearization as the legacy template.  The
	     ;; car is read ONCE and never re-read after testing
	     ;; (marker-escape rule from session 4d).
	     ;;
	     (unless ,need?
	       (let ((+cell+ (,message-symbol ,self-sym)))
		 (when (consp +cell+)
		   (let ((+snapshot+ (car +cell+)))
		     (unless (or (eq +snapshot+ 'gdl-rule::%unbound%)
				 (typep +snapshot+ '%computing-marker%))
		       (return-from +wdt-structural+ +snapshot+))))))
	     ;;
	     ;; SLOW PATH: the three closures are DYNAMIC-EXTENT so
	     ;; conforming implementations stack-allocate them (they were
	     ;; measured at ~432 of 448 heap bytes per warm read on CCL,
	     ;; driving ~380 stop-the-world GCs/sec at W=6).  They are only
	     ;; ever funcalled inside %demand-value-structurally%, never
	     ;; stored -- do not change that without removing this
	     ;; declaration.
	     ;;
	     (let ((+reader+ #'(lambda () (,message-symbol ,self-sym)))
		   (+writer+ #'(lambda (%new-cell%) (setf (,message-symbol ,self-sym) %new-cell%)))
		   (+compute+ #'(lambda ()
				  (let* ,(remove nil
						 (list (when *compile-dependency-tracking?*
							 `(*notify-cons* (when *run-with-dependency-tracking?*
									   (list ,self-sym ',message-symbol))))
						       (when *compile-circular-reference-detection?*
							 `(*till-now* (when *run-with-circular-reference-detection?*
									(cons (list ,self-sym ',message-symbol)
									      *till-now*))))))
				    ,@body))))
	       (declare (dynamic-extent +reader+ +writer+ +compute+))
	       (first (%demand-value-structurally%
		       ,self-sym ',message-symbol +reader+ +writer+ +compute+ ,need?)))))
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
