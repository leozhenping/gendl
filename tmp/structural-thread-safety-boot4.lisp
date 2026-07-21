;; Auto-extracted from the canonical sources by the session tooling.
;; Session-3b fix pass 2: walker never demands while holding markers.

(in-package :gdl)

(defun %peek-remember-children?% (object)
  "Non-blocking read of OBJECT's remember-children?.  The walker must
never DEMAND a slot while holding claim markers: a demander computing
that slot may be waiting on a marker in the walker's chain, and the
resulting wait cycle deadlocks (observed at 8+ concurrent referencers).
If the slot is not currently bound to a plain value, fall back to NIL
(no history), the common default."
  (let ((cell (and (slot-exists-p object 'gdl-acc::remember-children?)
		   (slot-value object 'gdl-acc::remember-children?))))
    (and (consp cell)
	 (let ((v (car cell)))
	   (and (not (eq v 'gdl-rule::%unbound%))
		(not (%computing-marker%-p v))
		v)))))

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
			      (if (and (not (%peek-remember-children?% object))
				       (or updating? (not *remember-previous-slot-values?*)))
				  nil
				  (list nil nil (if stolen-compute? nil captured))))
			(glisp:cas-car cell marker 'gdl-rule::%unbound%)
			(setq released? t))))
		(unless released?
		  (glisp:cas-car cell marker 'gdl-rule::%unbound%))))))
	(when (and (find-class 'gdl-remote nil) (typep object 'gdl-remote))
	  (the-object object (unbind-remote-slot slot))))))
