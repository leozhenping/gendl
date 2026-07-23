;;;; Hot-patch: re-entrant same-thread demand computes through
;;;; (call-next-method slot-default idiom) instead of erroring.
;;;; Extracted verbatim from base/source/utilities.lisp @ devo post-980c122c fix.
;;;; Load into a running flag-T image to fix without accessor recompiles:
;;;; %demand-value-structurally% is only ever called out-of-line.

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
	      ;; Marker present: someone is computing (or invalidating).
	      ((typep current '%computing-marker%)
	       (if (eq (%computing-marker%-owner current) (glisp:current-thread))
		   ;; Re-entrant demand from within our own computation.
		   ;; This is legal GDL: a slot default of
		   ;; (call-next-method) re-enters with-dependency-tracking
		   ;; on the SAME cell via the gdl-acc method chain while
		   ;; the outer claim is computing (e.g. base-html-page's
		   ;; doctype-string / head-class / title over
		   ;; base-ajax-sheet).  Compute through without claiming
		   ;; or publishing -- semantically the legacy expansion's
		   ;; inline recompute; the outer claim publishes the
		   ;; final value.  No dependency edge is recorded here:
		   ;; the demander is the same cell's own computation, so
		   ;; the edge would be a self-edge.  A genuine circular
		   ;; reference degrades to the legacy behavior (unbounded
		   ;; recursion) unless
		   ;; *compile-circular-reference-detection?* is enabled,
		   ;; which remains the supported cycle detector.
		   (let ((new-value (funcall compute)))
		     (if (eql new-value 'gdl-rule:%not-handled%)
			 (progn (not-handled self message)
				(return (list 'gdl-rule:%not-handled%)))
			 (return (list new-value))))
		   ;; Someone else computing (or setting): wait for
		   ;; publication.
		   (glisp:thread-yield)))
	      ;; Bound: record our dependency edge, re-validate, return.
	      (t
	       (when need? (add-notify-cons *notify-cons* cell self message))
	       (when (eq (car cell) current)
		 (return (list current)))))))))))
