;;;; Hot-patch 2: self-steal guard in the structural invalidation walk.
;;;; A set-slot! side effect inside a rule's own computation (gwl
;;;; register-html-section! pattern) must not steal the computing cell's
;;;; own marker -- that livelocks the demand retry loop.  Extracted
;;;; verbatim from base/rest/source/vanilla-mixin.lisp post-fix.
;;;; %unbind-dependent-slots--structural% is only ever called
;;;; out-of-line, so loading this fixes a running flag-T image.

(in-package :gdl)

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
	      	      ;; Claim, stealing whatever occupies the car -- EXCEPT a
	      ;; marker owned by this very thread.  An own-thread marker
	      ;; means this cell is mid-compute somewhere up our own
	      ;; stack: the invalidation was triggered from within the
	      ;; cell's own computation (e.g. a set-slot! side effect
	      ;; during a render, as in gwl's register-html-section! --
	      ;; read-then-set of %html-section-root-paths% from inside
	      ;; main-div).  Stealing it would fail that computation's
	      ;; publish and send it into an infinite recompute /
	      ;; re-invalidate cycle (livelock, found on the
	      ;; krishna-iast flag-T deploy 2026-07-23).  Skipping nets
	      ;; out to the legacy unbind-then-overwrite semantics for
	      ;; self-invalidation: the in-flight computation publishes
	      ;; its value (computed from pre-set reads) and, like
	      ;; legacy, is left valid but unregistered in the set
	      ;; slot's rebuilt log until its next invalidation
	      ;; re-records the edge.  A mid-compute cell's notify
	      ;; position is not yet a log (the tail is rebuilt at
	      ;; publish), so there is nothing to drain on the skipped
	      ;; cell either.  Markers owned by OTHER threads are still
	      ;; stolen -- that is the real Race D case.
	      (loop
		 (setq captured (car cell))
		 (when (and (%computing-marker%-p captured)
			    (eq (%computing-marker%-owner captured)
				(glisp:current-thread)))
		   (return-from %unbind-dependent-slots--structural% nil))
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
