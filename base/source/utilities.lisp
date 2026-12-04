;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(defun plist2pairs (plist)
  (when plist
    (append (list (list (first plist)
                        (second plist)))
            (plist2pairs (rest (rest plist))))))

(defun plist-keys (plist)
  "List of keyword symbols. Returns the keys from a plist.

:arguments (plist \"Plist\")"
  (when plist
    (cons (first plist)
          (plist-keys (rest (rest plist))))))

(defun plist-values (plist)
  "List of Lisp objects. Returns the values from a plist.

:arguments (plist \"Plist\")"
  (when plist
    (cons (second plist)
          (plist-values (rest (rest plist))))))

(defun remove-plist-entry (plist key &key (test #'eql))
  "Plist. Returns a new plist sans any key/value pairs where the plist key is eql to the given key. 
Optionally a different test than #'eql can be specified with the :test keyword argument.

:arguments (plist \"Plist. The source plist.\"
            key \"matching key, typically a keyword symbol. The key to target for removal.\")
:&key ((test #'eql) \"predicate equality function taking two arguments. The function to use for matching.\")

:examples (remove-plist-entry (list :a \"a\" :b :a) :a)

"
  (mapcan #'(lambda (%key% %val%)
	      (unless (funcall test key %key%)
		(list %key% %val%))) 
	  (plist-keys plist) (plist-values plist)))


(defun remove-plist-key (plist key)
  (let (result on-remark?)
    (dolist (element plist (nreverse result))
      (cond ((eql element key)
             (setq on-remark? t))
            (on-remark?
             (setq on-remark? nil))
            (t (push element result))))))

(defun remove-plist-keys (plist keys)
  (when plist
    (if (null keys) plist
	(remove-plist-keys (remove-plist-key plist (first keys)) (rest keys)))))


(defparameter *depth* nil)
(defmacro print-variables (&rest vars)
  "[Macro] Void. Prints the specified variables and current values to standard output.

:arguments (vars \"unquoted symbols (&rest argument)\")"

  `(let (*print-readably*)
     (let ((report (format nil
                           ,(with-output-to-string(ss)
                              (mapcar #'(lambda(var) (format ss "~&~a = ~~s~%" var)) vars)
                              (write-string "~%" ss))
                           ,@vars)))
       (let ((spaces (make-string  (twice (or *depth* 0)) :initial-element #\space)))
         (let ((lines (glisp:split-regexp "\\n" report)))
           (let ((report (with-output-to-string (ss)
                           (format ss "~%")
                           (mapcar #'(lambda(line) (format ss "~a~a~%" spaces line)) lines))))
             (format *trace-output* "~a" report)))))))

(defmacro with-trace ((&key (depth *depth*)) &rest vars)
  `(let ((*depth* ,depth))(print-variables ,@vars)))

(defmacro print-messages (&rest messages)
  "[Macro] Void. Prints the specified GDL object messages (i.e. slots) and their current values to standard output.

:arguments (vars \"unquoted symbols  (&rest argument)\")"
  `(let (,@(mapcar #'(lambda(message)
                       `(,message (the ,message))) messages))
     (print-variables ,@messages)))

(defun string-append (&rest args)
  "String. Returns a new string made up of concatenating the arguments.
:arguments 
 (:&rest (args \"strings\"))
"
  
  (apply #'concatenate 'string args))


(defun ensure-keyword (&rest strings)
  (if (and (= (length strings) 1) (keywordp (first strings)))
      (first strings)
      (apply #'make-keyword strings)))


;;
;; FLAG - consider exporting.
;; Notify CBI, as they have this in their codebase now. 
;;

(defparameter *keyword-package* (find-package :keyword))

(defun make-key (item)
  (intern (if (numberp item)
	      (with-output-to-string (str) (princ item str))
	      item) *keyword-package*))

;;
;;
;;




(defvar *symbol-keyword-memo* (make-hash-table :test #'eq)
  "Symbol -> the keyword `make-keyword' makes of it.  Filled on demand under
`*symbol-keyword-memo-lock*'; a symbol's name never changes, so an entry
is never stale.")

(defvar *symbol-keyword-memo-lock* (glisp:make-recursive-lock "gdl symbol keywords"))

(defun keyword-of-one (item)
  "The keyword `make-keyword' makes of the single argument ITEM: what the
general path gives, which upcases ITEM's name, drops one leading colon,
and drops a second if the first left one."
  (let ((keyword (%make-keyword item)))
    (let ((name (symbol-name keyword)))
      (if (and (plusp (length name)) (eql (char name 0) #\:))
          (%make-keyword name)
          keyword))))

(defun symbol-keyword (symbol)
  "The keyword `make-keyword' makes of SYMBOL, remembered per symbol.  The
hot callers -- message-list, the trickle-down chase -- call this directly;
anything that is not a symbol goes the single-argument way."
  (if (symbolp symbol)
      (or (glisp:with-recursive-lock-held (*symbol-keyword-memo-lock*)
            (gethash symbol *symbol-keyword-memo*))
          (let ((keyword (keyword-of-one symbol)))
            (glisp:with-recursive-lock-held (*symbol-keyword-memo-lock*)
              (setf (gethash symbol *symbol-keyword-memo*) keyword))))
      (keyword-of-one symbol)))

(defun make-keyword (&rest strings)
  "Keyword symbol. Converts given strings to a keyword.
If any of the given arguments is not a string, it will be converted to one with 
 (format nil \"~a\" string).

:arguments (strings \"&rest Strings\")"
  ;; One symbol is the common call, thousands of times a page: every
  ;; message-list turns a class's message symbols into keywords, and every
  ;; trickle-down chase its slot symbol.  A symbol's keyword never changes,
  ;; so it is made once and remembered.  One string is next, and skips the
  ;; general path's list, apply and concatenation.
  (cond ((and strings (null (cdr strings)) (symbolp (first strings)))
         (symbol-keyword (first strings)))
        ((and strings (null (cdr strings)))
         (keyword-of-one (first strings)))
        (t (%make-keyword (apply #'string-append (mapcar #'(lambda(string) (string (%make-keyword string))) strings))))))


(defun make-keyword-sensitive (string) (glisp:intern string :keyword))


(defun %make-keyword (string)

  (when (not (stringp string)) (setq string (format nil "~a" string)))
  
  (when (and (not (zerop (length string)))
             (eql (aref string 0) #\:))
    (setq string (subseq string 1)))
  
  (multiple-value-bind (symbol flag)
      (glisp:intern (glisp:upcase string) :keyword)
    (declare (ignore flag))
    symbol))

(defun ensure-list (possible-list)
  "List. If argument is not list, returns it in a list. If argument is
a list, returns it unchanged.

:arguments (possible-list \"Lisp object\")"
  (if (listp possible-list) 
      possible-list
    (list possible-list)))


(defun all-superclasses (class)
  (let ((direct-supers (glisp:direct-superclasses class)))
    (remove-duplicates
     (append direct-supers
             (mapcan #'(lambda(class)
                         (all-superclasses class)) direct-supers)))))

(defun compare-items (new-cons old-cons)
  (destructuring-bind (node1 . message1) new-cons
    (destructuring-bind (node2 . message2) old-cons
      (and (eq node1 node2) (eq message1 message2)))))


(defparameter *dependency-hash* (glisp:make-weak-hash-table))


(defparameter *run-with-dependency-recording?* nil)
(defparameter *compile-with-dependency-recording?* t)


(defun find-messages-used-by (instance message-key)
  "List of pairs of instance/keyword. This returns the list of direct dependants of a given 
message in a given instance. Note that this is not recursive; if you want to generate a tree, 
then you have to call this recursively yourself.

If you want an easy way to remember the meaning of dependant and dependency:

You have a dependency on caffeine. Your children are your dependants.

"
  (let ((message-hash (gethash instance *dependency-hash*)))
    (when message-hash (reverse (gethash message-key message-hash)))))

(defun find-dependants (instance message-key)
  "List of pairs of instance/keyword. Synonymous with find-messages-used-by."
  (find-messages-used-by instance message-key))

(defun find-messages-which-use (instance message-key)
  "List of pairs of instance/keyword. This returns the list of direct dependencies of a given 
message in a given instance. Note that this is not recursive; if you want to generate a tree, 
then you have to call this recursively yourself.

If you want an easy way to remember the meaning of dependant and dependency:

You have a dependency on caffeine. Your children are your dependants.

"
  (let ((notify-cons (second (slot-value instance (glisp:intern (string message-key) :gdl-acc)))))
    ;;
    ;; FLAG -- might have to normalize this into instance/message
    ;; pairs if messages are grouped on single instance
    ;;
    (let (result)
      (dolist (group notify-cons (nreverse result))
        (let ((instance (first group)))
          (dolist (message (rest group)) 
            (push (list instance (make-keyword (string message))) result)))))))

(defun find-dependencies (instance message-key)
  "List of pairs of instance/keyword. Synonymous with find-messages-which-use."
  (find-messages-which-use instance message-key))




;;
;; Structural thread-safety machinery -- PROTOTYPE.
;;
;; See tmp/gendl-kb-referencing-thread-safety-design.md (sections 5/6 and
;; the Addendum).  Compiled-in only when *compile-structural-thread-safety?*
;; is non-nil at macroexpansion time of dependency-tracked accessors; the
;; support definitions below are always present but inert otherwise.
;;
;; Portable CAS targets cons cells, not CLOS slots, so the compute-once
;; coordination point is the slot's value cons itself: virgin slots (bare
;; gdl-rule::%unbound% symbol) are first boxed to the invalidated shape
;; (gdl-rule::%unbound%) under a striped lock (once per slot lifetime),
;; after which all claiming, publication, and edge recording happen by CAS
;; on that cons, preserving cell identity so waiters converge.
;;

(defstruct (%computing-marker% (:constructor %make-computing-marker% (owner)))
  (owner nil :read-only t))

;;
;; Circular references (2026-12-04).
;;
;; A thread that demands a slot it is itself still computing computes it
;; through, as before: that is how a slot's body reaches its inherited
;; default with call-next-method, and how two slots that default from
;; each other settle (base-view's center and corner, where a special
;; variable makes the second pass take the other branch).  A circular
;; reference arrives the same way, and until this date recursed until the
;; stack ran out.  What tells them apart is how long it goes on: once a
;; circular reference has been round once, every slot it asks for is one
;; this thread is already computing, without end, where the legal cases
;; come to a value, or to a slot nobody has begun, after a step or a few.
;; So %compute-reentrantly% counts the re-entrant demands that come one
;; directly inside the other, with no other slot's computation begun
;; between them (*notify-cons* names the computation that asks, which is
;; how it is known), and past *slot-reentry-limit* signals
;; gdl:circular-reference.  The slots of that run, in order, are the way
;; round, so the error names every one of them.  The stack used is one
;; turn of the circle and the limit, however long the circle is.
;;
;; Nothing is added to an ordinary demand.  The run is kept only where a
;; slot is entered again, in conses on the stack.
;;
;; *compile-circular-reference-detection?* with
;; *run-with-circular-reference-detection?* adds the functions on the way
;; round (they are in *till-now*), and gives the same error in
;; definitions compiled without structural thread safety, which have no
;; claim to come back to (%check-till-now%).
;;

(defvar *slot-reentry-limit* 64
  "Integer or NIL. How many demands for slots that a thread is already computing may come one
directly inside the other, with no other slot's computation begun between them, before the
references are taken to be circular and <tt>gdl:circular-reference</tt> is signalled. A demand
of that kind is legal and is computed through: a call-next-method in a slot's body makes one for
each class it passes, and two slots that default from each other make one. A circular reference
makes nothing else once it has been round. A slot of a class with more ancestors than this is
allowed one for each of them. The error names every slot on the way round when they are no more
than this, and otherwise the slot and the one that asked for it. NIL turns the check off, and a
circular reference then recurses until the stack runs out. Defaults to 64.")

(defvar *slot-reentries* nil
  "For this thread, the slots now being computed again inside their own computation, the
innermost first: each (object message . run), where RUN is how many such demands had come one
directly inside the other when that one was made. Bound only while such a computation runs, to
conses on the stack.")

(define-condition circular-reference (error)
  ((chain :initarg :chain :initform nil :reader circular-reference-chain)
   (complete? :initarg :complete? :initform t :reader circular-reference-complete?)
   (hint :initarg :hint :initform nil :reader circular-reference-hint))
  (:documentation "A slot was demanded while its own value was still being worked out.
<tt>circular-reference-chain</tt> is a list of (object message-keyword) entries: the first is
the slot that was demanded again and the last is the one whose computation demanded it. When
<tt>circular-reference-complete?</tt> is true every slot on the way round is there, each needing
the value of the next; when it is NIL the ones between the first and the last are left out.")
  (:report (lambda (condition stream) (report-circular-reference condition stream))))

(defgeneric circular-reference-place (object)
  (:documentation "The name OBJECT has as a child and its index in a sequence, as two values, each
NIL when there is none or it is not known yet.  Called while a circular reference is being
reported: a method must demand nothing of OBJECT."))

(defmethod circular-reference-place ((object t))
  ;; An object of the classic kernel keeps both in slots whose value, once
  ;; given, is a list with the value first.
  (flet ((peek (slot)
	   (ignore-errors
	     (let ((cell (slot-value object slot)))
	       (when (and (consp cell)
			  (or (and (symbolp (car cell)) (car cell)
				   (not (eq (car cell) 'gdl-rule::%unbound%)))
			      (integerp (car cell))))
		 (car cell))))))
    (values (peek (glisp:intern '#:%name% :gdl-acc))
	    (peek (glisp:intern '#:%index% :gdl-acc)))))

(defun circular-reference-label (object message)
  "String naming MESSAGE of OBJECT for a circular-reference report, without demanding anything
of OBJECT: the message, the object's type and, where it is already known, its name as a child."
  (let ((type (or (ignore-errors (class-name (class-of object))) (type-of object))))
    (multiple-value-bind (name index) (ignore-errors (circular-reference-place object))
      (format nil "~s of ~a~@[ (child ~a~@[ ~a~])~]" message type name index))))

(defun report-circular-reference (condition stream)
  (let* ((chain (circular-reference-chain condition))
	 (labels (mapcar #'(lambda (entry) (circular-reference-label (first entry) (second entry)))
			 chain)))
    (if (circular-reference-complete? condition)
	(format stream "Circular reference detected: ~{~a -> ~}~a (each needs the value of the next)."
		labels (first labels))
	(format stream "Circular reference detected: ~a was asked for again while its own value was ~
                        being worked out~@[, by ~{~a~^, which was asked for by ~}~]~@[ (~a)~]."
		(first labels) (reverse (rest labels))
		(circular-reference-hint condition)))))

(defun %circular-entry% (self message)
  (list self (if (symbolp message) (glisp:intern (symbol-name message) :keyword) message)))

(defun %reentry-limit-passed?% (self count)
  "True when COUNT re-entrant demands, the last of them for a slot of SELF, are more than
*slot-reentry-limit* and more than a call-next-method could make, one for each class SELF's
class has above it."
  (let ((limit *slot-reentry-limit*))
    (and limit
	 (> count limit)
	 (> count (+ 2 (length (ignore-errors (glisp:class-precedence-list (class-of self)))))))))

(defun %way-from% (way lead)
  "WAY, a list that stands for a circle, turned so that LEAD (found with EQUAL) comes first."
  (let ((position (position lead way :test #'equal)))
    (if position
	(append (nthcdr position way) (subseq way 0 position))
	way)))

(defun %reentrant-way% (self message run)
  "The slots on the way round a circular reference, read from *slot-reentries* when the slot
MESSAGE of SELF has just been demanded as number RUN of a run of re-entrant demands: MESSAGE of
SELF, then each slot the one before it asked for, the last being the one that has now asked for
MESSAGE of SELF again; turned so that the slot the run came to first leads.  Each is a list
(object message).  NIL when the run has not yet been all the way round."
  (let ((lap nil) (whole-run nil) (expected (1- run)) (found? nil))
    ;; Innermost first: the entries of this run count down from RUN - 1.
    (dolist (entry *slot-reentries*)
      (unless (eql (cddr entry) expected) (return))
      (decf expected)
      (let ((slot (list (car entry) (cadr entry))))
	(push slot whole-run)
	(unless found?
	  (if (and (eq (car entry) self) (eq (cadr entry) message))
	      (setq found? t)
	      (push slot lap)))))
    (when found?
      (let ((way (cons (list self message) lap)))
	(%way-from% way (find-if #'(lambda (slot) (member slot way :test #'equal)) whole-run))))))

(defun %till-now-way% (self message)
  "The computations in progress on this thread since the slot MESSAGE of SELF was last begun,
as *till-now* has them (the slots and functions of definitions compiled with
*compile-circular-reference-detection?*), that slot first and the innermost last, each a list
(object message); NIL when that slot is not among them.  One that is there twice running, as
with call-next-method, is given once."
  (let ((way nil))
    (dolist (entry *till-now* nil)
      (cond ((and (eq (first entry) self) (eq (second entry) message))
	     (return (cons (list self message) way)))
	    ((and way
		  (eq (first entry) (first (first way)))
		  (eq (second entry) (second (first way)))))
	    (t (push (list (first entry) (second entry)) way))))))

(defun %circular-chain% (way)
  (mapcar #'(lambda (slot) (%circular-entry% (first slot) (second slot))) way))

(defun %signal-circular-reference% (self message inner run)
  "Signals circular-reference for the slot MESSAGE of SELF, demanded by the computation INNER
(a *notify-cons*, or NIL) while this thread is still computing it, as number RUN of a run of
re-entrant demands.  The way round is read from that run; where *till-now* is kept and has
every slot of it, from *till-now*, which has the functions on the way as well."
  (let* ((way (and inner (%reentrant-way% self message run)))
	 (noted (and way *till-now* (%till-now-way% self message))))
    (when (and noted (every #'(lambda (slot) (member slot noted :test #'equal)) way))
      (setq way (%way-from% noted (first way))))
    (if way
	(error 'circular-reference :chain (%circular-chain% way))
	(error 'circular-reference
	       :chain (%circular-chain%
		       (cons (list self message)
			     (when (and inner
					(not (and (eq (first inner) self) (eq (second inner) message))))
			       (list inner))))
	       :complete? nil
	       :hint (when inner
		       (format nil "there are more than ~a slots on the way round: with ~
                                    gdl:*slot-reentry-limit* greater than their number all are named"
			       *slot-reentry-limit*))))))

(defun %compute-reentrantly% (self message compute)
  "Runs COMPUTE for the slot MESSAGE of SELF, which this thread is already computing, as the
legal re-entrant demand it nearly always is; unless it makes a run of such demands longer than
*slot-reentry-limit*, each asked for by the computation of the one before with no other slot's
computation begun between: then the references are circular.  Without dependency tracking
nothing says who asks, and what is counted is the times this one slot has been entered again."
  (let* ((inner *notify-cons*)
	 (reentries *slot-reentries*)
	 (innermost (first reentries))
	 (run (cond ((null inner)
		     (let ((count 1))
		       (dolist (entry reentries count)
			 (when (and (eq (car entry) self) (eq (cadr entry) message))
			   (incf count)))))
		    ((and innermost
			  (eq (car innermost) (first inner))
			  (eq (cadr innermost) (second inner)))
		     (1+ (cddr innermost)))
		    (t 1))))
    (when (%reentry-limit-passed?% self run)
      (%signal-circular-reference% self message inner run))
    (let* ((entry (list* self message run))
	   (reentries (cons entry reentries)))
      (declare (dynamic-extent entry reentries))
      (let ((*slot-reentries* reentries))
	(funcall compute)))))

(defun %check-till-now% (self message)
  "The check of *run-with-circular-reference-detection?* in a definition compiled with
*compile-circular-reference-detection?* and without structural thread safety: signals
circular-reference when the slot MESSAGE of SELF is among the computations in progress on this
thread (*till-now*) more times than *slot-reentry-limit* allows.  Fewer is a slot reaching
itself legally, as with call-next-method."
  (let ((count 0))
    (dolist (entry *till-now*)
      (when (and (eq (first entry) self) (eq (second entry) message))
	(incf count)))
    (when (%reentry-limit-passed?% self count)
      (error 'circular-reference :chain (%circular-chain% (%till-now-way% self message))))))

(defparameter *slot-init-lock-count* 64)

(defparameter *slot-init-locks*
  (let ((locks (make-array *slot-init-lock-count*)))
    (dotimes (n *slot-init-lock-count* locks)
      (setf (svref locks n)
	    (glisp:make-recursive-lock (format nil "gdl-slot-init-~a" n))))))

(defun %slot-init-lock (self)
  (svref *slot-init-locks* (mod (sxhash self) *slot-init-lock-count*)))

(defun %install-published-tail% (cell marker new-tail)
  "Makes NEW-TAIL the tail of CELL for the computation that claimed CELL
with MARKER and is about to publish its value.  The tail goes in by
compare-and-swap against the tail read while the claim was still seen to
hold.  A claim, once taken away, never comes back (a marker is made for
one claim), and every publication and every set gives the cell a new
cons for a tail; so a computation that has lost its claim since that
look can still store only where the tail is what it was then: on a cell
left invalidated, or being computed again, whose tail nobody is reading.
Until 2026-11-20 the tail was stored outright, and a computation whose
claim had been stolen replaced the log of whatever value another thread
had published meanwhile: the dependants recorded there were never
invalidated again.  Answers true when the tail went in; NIL when the
claim was seen to be lost, and then nothing was written."
  (loop
     (let ((old-tail (cdr cell)))
       (unless (eq (car cell) marker) (return nil))
       (when (glisp:cas-cdr cell old-tail new-tail) (return t)))))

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
demander of the slot.

Two rules were added 2026-11-20.  A computation installs its tail by
compare-and-swap against the tail it read while it still held its claim,
so one that has lost its claim can write only onto a cell that is
invalidated or being computed again, never over the log of a value
another thread has published since (%install-published-tail%).  And the
bound path re-validates the tail as well as the car: a slot invalidated
and published again with the very same value has a new tail, and the
edge just recorded is on the old one."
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
	       (let ((marker (%make-computing-marker% (glisp:current-thread)))
		     (resolved? nil))
		 ;; The claim is made INSIDE the unwind-protect that releases
		 ;; it.  Until 2026-11-20 it was made just before: a thread
		 ;; unwound between the two (a time limit, an interrupt) left
		 ;; its marker in the cell for good, and every later demander
		 ;; of the slot waiting on it.  The release is a CAS against
		 ;; this marker, so it does nothing when the claim was never
		 ;; made, or has been published or stolen.
		 (glisp:with-uninterrupted-cleanup
		      (when (glisp:cas-car cell 'gdl-rule::%unbound% marker)
			;; Claim won: compute exactly once, publish in place.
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
				(%install-published-tail%
				 cell marker
				 (list (when need? (list (copy-list *notify-cons*)))))
				;; Publish; a failed CAS means an invalidator
				;; stole the claim -- nothing left to release,
				;; fall through and retry.
				(cond ((glisp:cas-car cell marker new-value)
				       (setq resolved? t)
				       (return (list new-value)))
				      (t (setq resolved? t)))))))
		   (unless resolved?
		     (glisp:cas-car cell marker 'gdl-rule::%unbound%)))))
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
		   ;; the edge would be a self-edge.  A circular reference
		   ;; comes back here without end: %compute-reentrantly%
		   ;; counts the run of such demands and signals it past
		   ;; *slot-reentry-limit* since 2026-12-04; until then it
		   ;; recursed until the stack ran out.
		   (let ((new-value (%compute-reentrantly% self message compute)))
		     (if (eql new-value 'gdl-rule:%not-handled%)
			 (progn (not-handled self message)
				(return (list 'gdl-rule:%not-handled%)))
			 (return (list new-value))))
		   ;; Someone else computing (or setting): wait for
		   ;; publication.
		   (glisp:thread-yield)))
	      ;; Bound: record our dependency edge, re-validate, return.
	      ;; The tail is read before the edge goes in and compared
	      ;; after: every publication makes a new tail, so the same
	      ;; tail and the same car mean the edge is in the log of the
	      ;; value being returned.
	      (t
	       (let ((tail (cdr cell)))
		 (when need? (add-notify-cons *notify-cons* cell self message))
		 (when (and (eq (car cell) current)
			    (eq (cdr cell) tail))
		   (return (list current))))))))))))



(let ((value '+value+ #+nil(gensym)) (need? '+need?+ #+nil (gensym)))
  (defmacro with-dependency-tracking ((message-symbol &optional (self-sym 'self)) &rest body)
    (if *compile-structural-thread-safety?*
	;;
	;; Structural (thread-safe) expansion -- PROTOTYPE.
	;;
	`(let ((,need? (and *run-with-dependency-tracking?* *notify-cons* *root-checking-enabled?*
			    (or (and (find-class 'gdl-remote nil) (typep (first *notify-cons*) 'gdl-remote))
				(same-tree? ,self-sym (first *notify-cons*))))))
	   ;; No check of *till-now* here, as the legacy expansion below has
	   ;; (2026-12-04): a circular reference comes back to a claim this
	   ;; thread holds, and is counted there (%compute-reentrantly%).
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
	      `(when *run-with-circular-reference-detection?*
		 (%check-till-now% ,self-sym ',message-symbol)))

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




;;
;; FLAG -- merge the following two back in when we have adaptive Abstract Associative Map. 
;;
#+nil
(let ((value (gensym)) (need? (gensym)))
  (defmacro with-dependency-tracking ((message-symbol &optional (self-sym 'self)) &rest body)
    `(let ((,value (,message-symbol ,self-sym))
           (,need? (and *run-with-dependency-tracking?* 
                        *notify-cons* *root-checking-enabled?*)))
       ,(when *compile-circular-reference-detection?*
          `(when (and *run-with-circular-reference-detection?*
                  (member (list ,self-sym ',message-symbol) *till-now* :test #'equalp))
             (error "Circular reference detected")))

       ,(when *compile-with-dependency-recording?*
          `(when (and ,*run-with-dependency-recording?*
                      *notify-cons*)
             (let ((current-hash (gethash (first *notify-cons*) *dependency-hash*)))
               (unless current-hash 
                 (setf (gethash (first *notify-cons*) *dependency-hash*)
                   (make-hash-table)))
               (pushnew (list ,self-sym ,(make-keyword message-symbol))
                        (gethash (make-keyword (second *notify-cons*))
                                 (gethash (first *notify-cons*) *dependency-hash*))
                        :test #'equalp))))
       
       (when (eq (first (ensure-list ,value)) 'gdl-rule::%unbound%)
         (progn (setq ,value (list (let* ,(remove nil
                                           (list (when *compile-dependency-tracking?*
                                                   `(*notify-cons* (when *run-with-dependency-tracking?* 
                                                                     (list ,self-sym ',message-symbol))))
                                                 (when *compile-circular-reference-detection?*
                                                   `(*till-now* (when *run-with-circular-reference-detection?*
                                                                  (cons (list ,self-sym ',message-symbol) 
                                                                        *till-now*))))))
                                       
                                     ,@body)
                                   nil))
                (if (not (eql (first ,value) 'gdl-rule:%not-handled%)) 
                    (setf (,message-symbol ,self-sym) ,value)
                  (progn (setq ,need? nil)
                         (not-handled ,self-sym ',message-symbol)))))
       
       (when ,need? (add-notify-key *notify-cons* ,value))
       
       (first ,value))))




(defun same-tree? (obj1 obj2)
  "Boolean. True when OBJ1 and OBJ2 share a root, or either root names the
other among its god-parents (add-godparent): the trees whose slots record
dependencies on each other.  Until 2026-10-01 the first god-parent test
was computed and dropped (two forms in a let body), so a link counted in
one direction only."
  (let ((root-1 (gdl-acc::%root% obj1)) (root-2 (gdl-acc::%root% obj2)))
    (or (eql root-1 root-2)
        (and (member root-1 (gdl-acc::%god-parents% root-2)) t)
        (and (member root-2 (gdl-acc::%god-parents% root-1)) t))))

(defun add-godparent (target new)
     (pushnew new (gdl-acc::%god-parents% target)))


(defun merge-common-keys (plist)

  ;; FLAG - call recursively until no more non-standard keywords remain.
  (setq plist (expand-define-object-macros-toplevel plist))

  (let ((ht (make-hash-table)) result)
    (mapc #'(lambda(key value) (let ((current (gethash key ht)))
				 ;; FLAG consider nconc here. 
                                 (setf (gethash key ht) (if current (append current value) value))))
          (plist-keys plist) (plist-values plist))
    (maphash #'(lambda(key value) (push key result) (push value result)) ht) (nreverse result)))

(defun expand-define-object-macros-toplevel (plist)
  (let (standards expansions)
    (mapc #'(lambda(keyword contents)
	      (if (member keyword *allowed-define-object-toplevel-keywords*)
		  (let ((current (list keyword contents)))
		    (if standards (nconc standards current) (setq standards current)))
		  (let ((expansion (expand-object-macro-toplevel keyword contents)))
		    (if expansions (nconc expansions expansion) (setq expansions expansion)))))
	  (plist-keys plist)(plist-values plist))
    (append standards expansions)))


(defmacro define-object-macro-toplevel (keyword (specs) &body body)
  `(defmethod expand-object-macro-toplevel ((keyword (eql ,keyword)) ,specs)
     ,@body))

(defgeneric expand-object-macro-toplevel (keyword specs))

(defmethod expand-object-macro-toplevel ((keyword t) specs)
  (declare (ignore specs))
  (error "~&~%~%No such toplevel define-object keyword exists as ~s.~%~%" keyword))


(defclass gdl-basis () () (:metaclass gdl-class))
(defclass gdl-remote () () (:metaclass gdl-class))

(defun to-double-float (num) (coerce num 'double-float))
(defun to-single-float (num) (coerce num 'single-float))


(defvar *patch-fasls* nil)

(defun load-quicklisp (&key (path *quicklisp-home*))
  "Void. This is intended for pre-built Gendl or GDL images. If the
preconfigured quicklisp load file exists, load it. You can customize
quicklisp location by setting global *quicklisp-home* or passing :path
keyword argument to this function. 

:&key ((path *quicklisp-home*) \"Pathname or string. Quicklisp location.\")
"
  (let ((ql-loader (or (probe-file (merge-pathnames "program/load-ql.lisp" glisp:*gendl-home*)) ;; linux, windows prebuilt image
		       (probe-file (merge-pathnames "load-ql.lisp" glisp:*gendl-home*)) ;; Mac prebuilt image
		       (probe-file (merge-pathnames "../load-ql.lisp" *quicklisp-home*))))) ;; loading from source
    (if (and ql-loader (probe-file ql-loader))
	(let ((*quicklisp-home* path)) (load ql-loader))
	(warn "load-ql.lisp was not found in ~a.~%" ql-loader))))


(defun load-glime ()
  "Void.  If the Glime (Slime Gendl auto-completion extensions) file exists, load it. 
Path is currently hardcoded to `(merge-pathnames \"emacs/glime.lisp\" glisp:*gendl-home*)`
or `~/genworks/gendl/emacs/glime.lisp`.

"
  (let* ((candidates (list (merge-pathnames "emacs/glime.lisp" glisp:*gendl-home*)
			   (merge-pathnames "genworks/gendl/emacs/glime.lisp" (user-homedir-pathname))))
	 (glime-source (some #'probe-file candidates)))
    (if glime-source
	(load (compile-file glime-source :output-file (make-pathname :defaults (glisp:temporary-file) :type glisp:*fasl-extension*)))
	(warn "Glime source not found at ~{~s~^ or ~}.~%" candidates))))


(defun keywordize-plist (plist)
  (mapcan #'(lambda (key val)
	      (list (make-keyword key)
		    (if (atom val) val (keywordize-plist val))))
	  (plist-keys plist) (plist-values plist)))


(defun one-line (string)
  (glisp:replace-regexp (glisp:replace-regexp string (format nil "~%") " ") "'" "\\'" ))

(defun inverted-readtable ()
  (let ((readtable (copy-readtable)))
    (setf (readtable-case readtable) :invert)
    readtable))

(defun clear-metaclass-caches ()
  "Clear the message caches of every class of metaclass gdl-class.  Until
2026-10-21 this visited every symbol of every package with find-class on
each; now it walks *gdl-classes*, which gdl-class's initialize-instance
fills.  On a native Lisp the old walk looked instantaneous; on EGCL it was
23,807 clear-caches calls and most of a geom-base load."
  ;; A new generation first: whatever is still being worked out from the
  ;; definitions as they were now carries a generation that has passed.
  (setq *metaclass-cache-generation* (list nil))
  (let ((gdl-class (find-class 'gdl-class)))
    (maphash (lambda (class flag)
               (declare (ignore flag))
               (when (eq (class-of class) gdl-class)
                 (clear-caches class)))
             *gdl-classes*)))

#+nil
(defun evaluate-if-handled (object message &rest args)
  (let* ((type (the-object object type))
	 (message-hash (or (gethash type *message-list-hashes*)
			   (setf (gethash type *message-list-hashes*)
				 (let* ((messages (the-object object message-list))
					(hash (glisp:make-sans-value-hash-table :size (length messages))))
				   (dolist (message messages hash) (setf (gethash message hash) t)))))))
    (let ((handled? (gethash (gdl::make-key message) message-hash)))
      (cond ((and handled? args) (the-object object ((evaluate message) (:apply args))))
	    (handled? (the-object object (evaluate message)))
	    (t (values nil :not-handled))))))

(defun make-rule-symbol (symbol) (glisp:intern (symbol-name symbol) :gdl-acc))

(defun compose (&rest functions)
  (destructuring-bind (function-1 . rest) (reverse functions)
    #'(lambda(&rest args)
        (reduce #'(lambda(v f) (funcall f v))
                rest
                :initial-value (apply function-1 args)))))

(defun make-accessible-slots (keys &key inputs?)
  (mapcar #'(lambda(key) `(,key :accessor ,key :initform 'gdl-rule::%unbound%
                                ,@(when inputs? `(:initarg ,(make-keyword key)))))
          keys))

(defun make-standard-slots ()
  `((gdl-acc::%version-tree% :accessor gdl-acc::%version-tree% :initform nil)
    (gdl-acc::%toplevel-inputs% :accessor gdl-acc::%toplevel-inputs% :initform nil :initarg :%toplevel-inputs%)
    (gdl-acc::%root% :accessor gdl-acc::%root% :initform nil :initarg :%root%)
    (gdl-acc::%god-parents% :accessor gdl-acc::%god-parents% :initform nil :initarg :%god-parents%)))


(defun first-symbol (list)
  (first (strip-strings list)))

(defun strip-strings (list)
  (if (stringp (first list))
      (strip-strings (rest list))
    list))

(defun message-symbol (message-list)
  (first-symbol message-list))

(defun message-source-code (message-list)
  (second (strip-strings message-list)))

(defun message-strings (list &optional (depth 0))
  (cond ((stringp (first list))
         (string-append (first list)
                        (if (stringp (second list)) " " "")
                        (message-strings (rest list) (1+ depth))))
        ((zerop depth) nil)
        (t "")))

(defun group-remark-strings (list)
  (let (result prev)
    (dolist (item list (mapcar #'nreverse (nreverse result)))
      (if (or (null prev) (symbolp prev))
          (push (list item) result)
        (push item (first result)))
      (setq prev item))))
