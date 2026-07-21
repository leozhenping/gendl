;; Auto-extracted from the canonical sources by the session tooling.
;; Session-3b fix pass: nil-tail drain guard + marker release on all exits.

(in-package :gendl)

(defun %demand-value-structurally% (self message reader writer compute need?)
  "Compute-once demand discipline for one slot (Race A) with edge recording
through ADD-NOTIFY-CONS (which, under *run-with-structural-thread-safety?*,
appends to the lock-free notify log -- Races B/C).  READER and WRITER
close over the slot accessor; COMPUTE closes over the rule body with the
usual *notify-cons* rebinding.  Returns the slot's value cell, a cons
whose FIRST is the value.  Publication and invalidation both go through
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
					 (return cell))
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
		 (return cell))))))))))

(in-package :gdl)

(defun %drain-and-walk-notify-log% (cell updating?)
  "Repeatedly detach CELL's notify log with an atomic exchange and walk
the detached edges until the log stays empty.  A non-cons tail (an
already-finalized invalidated cell, e.g. (gdl-rule::%unbound%) with nil
cdr) has no log to drain.  Returns T iff any edge was walked."
  (let ((walked-any? nil))
    (loop
       (let ((tail (cdr cell)))
	 (unless (consp tail) (return walked-any?))
	 (let ((edges (glisp:atomic-exchange-car tail nil)))
	   (if edges
	       (progn (setq walked-any? t)
		      (%walk-notify-edges% edges updating?))
	       (return walked-any?)))))))

(defun %unbind-dependent-slots--structural% (object slot &key updating?)
  "Cell-identity-preserving invalidation (Race D, invalidator side).
Runs only under *structural-binding-lock*, so there is exactly one
walker at a time and any marker it meets belongs to a demander (whose
publish will fail and retry after the steal).  The claim is released
on ALL exits -- a leaked marker would strand every future demander."
  (unless (gethash (list object slot) *unbound-slots*)
    (setf (gethash (list object slot) *unbound-slots*) t)
    (if (slot-exists-p object slot)
	(let ((cell (slot-value object slot)))
	  ;; A bare %unbound% symbol is virgin: nothing can depend on it.
	  (when (consp cell)
	    (let ((marker (%make-computing-marker% (glisp:current-thread)))
		  (captured nil)
		  (released? nil))
	      ;; Claim, stealing whatever occupies the car.
	      (loop
		 (setq captured (car cell))
		 (when (glisp:cas-car cell captured marker) (return)))
	      (unwind-protect
		   (let* ((was-unbound? (eq captured 'gdl-rule::%unbound%))
			  (stolen-compute? (%computing-marker%-p captured))
			  (settable? (and (consp (cdr cell)) (third cell)))
			  (walked-any? (%drain-and-walk-notify-log% cell updating?)))
		     (when (and *eager-setting-enabled?* (not walked-any?) (not was-unbound?))
		       (push (list object slot) *leaf-resets*))
		     (cond
		       ;; Settable slots keep their pinned value; legacy just
		       ;; clears the notify list, which the drain already did.
		       ((and settable? (not stolen-compute?) (not was-unbound?))
			(glisp:cas-car cell marker captured)
			(setq released? t))
		       ;; Already-invalidated cells: leave shape and history alone.
		       (was-unbound?
			(glisp:cas-car cell marker 'gdl-rule::%unbound%)
			(setq released? t))
		       ;; Bound (or mid-compute) dependants: invalidate in place,
		       ;; reproducing the legacy invalidated shapes on this cons.
		       (t
			(setf (cdr cell)
			      (if (and (not (the-object object remember-children?))
				       (or updating? (not *remember-previous-slot-values?*)))
				  nil
				  (list nil nil (if stolen-compute? nil captured))))
			(glisp:cas-car cell marker 'gdl-rule::%unbound%)
			(setq released? t))))
		(unless released?
		  (glisp:cas-car cell marker 'gdl-rule::%unbound%))))))
	(when (and (find-class 'gdl-remote nil) (typep object 'gdl-remote))
	  (the-object object (unbind-remote-slot slot))))))

(defun %set-slot-value-in-cell% (self slot cell value)
  (let ((marker (%make-computing-marker% (glisp:current-thread)))
	(released? nil))
    ;; Claim, stealing an in-flight default compute if necessary.
    (loop
       (let ((current (car cell)))
	 (when (glisp:cas-car cell current marker) (return))))
    (unwind-protect
	 (progn
	   (let ((*unbound-slots* (glisp:make-sans-value-equalp-hash-table)))
	     ;; Never revisit the cell we hold.
	     (setf (gethash (list self slot) *unbound-slots*) t)
	     (let ((walked-any? (%drain-and-walk-notify-log% cell nil)))
	       (when (and *eager-setting-enabled?* (not walked-any?))
		 (push (list self slot) *leaf-resets*))))
	   ;; Finalize the settable shape and publish on the same cons.
	   (setf (cdr cell) (list nil t))
	   (glisp:cas-car cell marker value)
	   (setq released? t))
      (unless released?
	(glisp:cas-car cell marker 'gdl-rule::%unbound%)))))
