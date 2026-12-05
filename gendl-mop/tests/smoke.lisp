;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Smoke test of the MOP kernel inside Gendl.  Load it with the kernel
;;;; selected:
;;;;
;;;;     (let ((gdl:*kernel* :mop)) (load "gendl-mop/tests/smoke.lisp"))
;;;;
;;;; It prints each check and a final tally, and signals at the end if
;;;; any failed.  The surface is gdl's own macros -- define-object, the,
;;;; the-object, make-object, with-format, write-the-object, the
;;;; aggregate macros -- expanded under :mop for the definers and under
;;;; the classic spellings for every reference, so every check here also
;;;; exercises the bridge (bridge.lisp); only the run-time surface
;;;; (ensure-object, override-message, slot-status ...) is gendl-mop's.
;;;; The expectations follow the classic kernel's semantics.

(unless (eq gdl:*kernel* :mop)
  (error "Load this file with gdl:*kernel* bound to :mop, e.g. ~
          (let ((gdl:*kernel* :mop)) (load ...)); it is ~s" gdl:*kernel*))

(defpackage #:gendl-mop-test
  (:use #:common-lisp #:gdl #:gendl-mop)
  (:shadowing-import-from #:gdl #:the)
  (:shadowing-import-from #:gendl-mop #:send))

(in-package #:gendl-mop-test)

;; defparameters, so the file can be loaded again in the same image
(defparameter *failures* 0)
(defparameter *checks* 0)

(defmacro check (form expected &key (test '#'equal))
  `(let ((got ,form) (want ,expected))
     (incf *checks*)
     (if (funcall ,test got want)
         (format t "~&  ok   ~s~%" ',form)
         (progn (incf *failures*)
                (format t "~&  FAIL ~s~%       got ~s, wanted ~s~%" ',form got want)))))

(defmacro check-error (form condition)
  `(progn
     (incf *checks*)
     (handler-case (progn ,form
                          (incf *failures*)
                          (format t "~&  FAIL ~s did not signal ~s~%" ',form ',condition))
       (,condition () (format t "~&  ok   ~s signals ~s~%" ',form ',condition)))))

;;; 1. mixins, inputs, computed slots, settables, invalidation

(define-object point ()
  :input-slots ((x 0 :settable) (y 0 :settable))
  :computed-slots ((rho (sqrt (+ (* (the x) (the x)) (* (the y) (the y)))))))

(define-object colored ()
  :input-slots ((color :black)))

(define-object colored-point (colored point)
  :computed-slots ((label (format nil "~a point at rho ~a" (the color) (the rho)))))

(format t "~&--- values, settables, invalidation~%")
(check (typep (find-class 'colored-point) 'gmop-class) t)
(defparameter *p* (make-object 'colored-point :x 3 :y 4 :color :red))
(check (the-object *p* rho) 5 :test #'=)
;; expected strings are built with the same ~a, since Allegro's modern
;; mode prints a keyword in lower case
(check (the-object *p* label) (format nil "~a point at rho ~a" :red (sqrt 25)))
(check (slot-value *p* 'gdl-acc::rho) 5 :test #'=)
(check (slot-status *p* :x) :toplevel)
(check (slot-status *p* :label) :evaluated)
(check (slot-status *p* :nonesuch) :unbound)
(the-object *p* (set-slot! :x 6))
(check (slot-status *p* :x) :set)
(check (slot-status *p* :label) :invalidated)
(check (the-object *p* rho) (sqrt 52) :test #'=)
(check (the-object *p* label) (format nil "~a point at rho ~a" :red (sqrt 52)))
(check (slot-boundp *p* 'gdl-acc::label) t)
(setf (slot-value *p* 'gdl-acc::y) 0)
(check (the-object *p* rho) 6 :test #'=)
(restore-slot-default! *p* :x)          ; back to the supplied 3, not the class's 0
(check (the-object *p* rho) 3 :test #'=)
(restore-slot-default! *p* :rho)        ; not set: left alone, as in the classic kernel
(check (slot-boundp *p* 'gdl-acc::rho) t)
(slot-makunbound *p* 'gdl-acc::rho)     ; the forced spelling
(check (slot-boundp *p* 'gdl-acc::rho) nil)
;; gdl:*override-non-settables?* is the classic switch: nil, the default
;; since 2026-10-29, refuses (not-settable, a gdl:non-settable-slot); t warns and sets
(check-error (set-slot! *p* :rho 1) not-settable)
(check-error (let ((*override-non-settables?* nil)) (set-slot! *p* :rho 1)) not-settable)
;; a name no definition of either kernel ever used has no generic
;; function under the classic spelling: an undefined function, as in
;; the classic kernel; the run-time surface names the condition
(check-error (the-object *p* nonesuch) error)
(check-error (send *p* :nonesuch) no-such-message)
(check (let ((*override-non-settables?* t)) (handler-bind ((warning #'muffle-warning)) (set-slot! *p* :rho 1))) 1)
(restore-slot-default! *p* :rho)
(check (the-object *p* rho) 3 :test #'=)
(check (the-object *p* (evaluate :rho)) 3 :test #'=)
(check (the-object *p* type) 'colored-point)
(check (the-object *p* root?) t)
(check (the-object *p* direct-mixins) '(colored point))
(check (subseq (the-object *p* (mixins :local? nil)) 0 3) '(colored point gmop-object))

;;; 2. call-next-message: the inherited definition as SUPER

(define-object point-2x (point)
  :computed-slots ((rho (* 2 (call-next-message)))))

(format t "~&--- call-next-message~%")
(check (the-object (make-object 'point-2x :x 3 :y 4) rho) 10 :test #'=)

;;; 3. children, sequences, the-child, pseudo-inputs, trickle-down

(define-object segment ()
  :input-slots (start end
                (color :gray :defaulting)   ; a trickle-down from above wins over :gray
                (tint :none))               ; no :defaulting: the default wins
  :computed-slots ((length (abs (- (the end) (the start))))))

(define-object ruler ()
  :input-slots ((span 10 :settable) (divisions 5 :settable) (color :brass) (tint :gold))
  :trickle-down-slots (color tint)
  :computed-slots
  ((step (/ (the span) (the divisions)))
   (total (sum-elements (the segments) (the-element length))))
  :objects
  ((segments :type 'segment
             :sequence (:size (the divisions))
             :pseudo-inputs (k)
             :k (the-child index)
             :start (* (the-child k) (the step))
             :end (* (1+ (the-child k)) (the step)))
   (whole :type 'segment :start 0 :end (the span))))

(format t "~&--- children~%")
(defparameter *r* (make-object 'ruler))
(check (the-object *r* (segments 2) start) 4)
(check (the-object *r* (segments 2) k) 2)
(check (the-object *r* (segments 2) color) :brass)
(check (the-object *r* (segments 2) tint) :none)
(check (the-object *r* whole length) 10)
(check (the-object *r* whole parent) *r* :test #'eq)
(check (the-object *r* whole root) *r* :test #'eq)
(check (the-object *r* whole name) :whole)
(check (the-object *r* whole root-path) '(:whole))
(check (the-object *r* (segments 2) root-path) '((:segments 2)))
(check (the-object *r* (follow-root-path '((:segments 2)))) (the-object *r* (segments 2)) :test #'eq)
(check (the-object *r* segments number-of-elements) 5)
(check (the-object *r* (segments 2) aggregate) (the-object *r* segments) :test #'eq)
(check (the-object *r* (segments 0) first?) t)
(check (the-object *r* (segments 4) last?) t)
(check (the-object *r* (segments 1) next) (the-object *r* (segments 2)) :test #'eq)
(check (the-object *r* (segments 0) previous) nil)
(check (the-object *r* total) 10)
(check (length (the-object *r* children)) 6)
;; definition order, sequences flattened in place
(check (mapcar (lambda (c) (the-object c name)) (the-object *r* children))
       '(:segments :segments :segments :segments :segments :whole))
(check (the-object *r* leaf?) nil)
(check (length (the-object *r* leaves)) 6)
(check-error (the-object *r* (segments 7)) error)
;; a change of size keeps the aggregate and the elements already made
(defparameter *segment-2* (the-object *r* (segments 2)))
(defparameter *segments* (the-object *r* segments))
(the-object *r* (set-slot! :divisions 10))
(check (the-object *r* segments number-of-elements) 10)
(check (the-object *r* segments) *segments* :test #'eq)
(check (the-object *r* (segments 2)) *segment-2* :test #'eq)
(check (the-object *r* (segments 2) start) 2)
(check (the-object *r* total) 10)
(the-object *r* (set-slot! :span 20))
(check (the-object *r* total) 20)
(check (the-object *r* whole length) 20)
(check-error (the-object (make-object 'segment) length) required-input)
(check (the-object (make-object 'segment :start 1 :end 4) length) 3)
;; a required input is settable without :settable, as in the classic kernel
(check (let ((s (make-object 'segment :start 0 :end 1)))
         (the-object s (set-slot! :start 5))
         (the-object s length))
       4)
;; update!: everything computed here is forgotten, set values kept
(the-object *r* update!)
(check (slot-boundp *r* 'gdl-acc::total) nil)
(check (the-object *r* span) 20)
(check (the-object *r* total) 20)

;;; 3b. default :type, :pass-down, :parameters, object names trickling down

(define-object wheel ()
  :input-slots ((radius 1)))

(define-object cart ()
  :input-slots ((radius 2) (extra 7))
  :objects
  ((wheel :pass-down (radius))
   (spare :type 'wheel :parameters (list :radius (the extra)))))

(define-object peeker ()
  :input-slots (inner)
  :computed-slots ((seen (the-object (the inner) length))))

(define-object nest ()
  :objects
  ((inner :type 'segment :start 0 :end 1)
   (outer :type 'peeker)))

(format t "~&--- clause vocabulary~%")
(defparameter *cart* (make-object 'cart))
(check (the-object *cart* wheel type) 'wheel)
(check (the-object *cart* wheel radius) 2)
(check (the-object *cart* spare radius) 7)
(check (the-object (make-object 'nest) outer seen) 1)

;;; 3c. :indices sequences

(define-object rack ()
  :input-slots ((slots (list :a :b :c)))
  :objects
  ((pegs :type 'segment :sequence (:indices (the slots)) :start 0 :end 1)))

(defparameter *rack* (make-object 'rack))
(check (the-object *rack* (pegs :b) index) :b)
(check (the-object *rack* pegs number-of-elements) 3)
(check (the-object *rack* (pegs :a) first?) t)
(check (the-object *rack* (pegs :b) next) (the-object *rack* (pegs :c)) :test #'eq)
(the-object *rack* pegs (insert! :d))
(check (the-object *rack* pegs number-of-elements) 4)
(check (the-object *rack* (pegs :d) last?) t)
(the-object *rack* pegs (delete! :a))
(check (the-object *rack* pegs number-of-elements) 3)
(check-error (the-object *rack* (pegs :a)) error)
(check (length (the-object *rack* children)) 3)
(the-object *rack* pegs reset!)
(check (the-object *rack* pegs number-of-elements) 3)
(check (the-object *rack* (pegs :a) index) :a)

;;; 3d. documentation strings, :methods, :cached functions

(define-object documented ()
  :input-slots (("The width." width 3)
                "Required, so settable." depth)
  :computed-slots (("Twice the width." twice (* 2 (the width))))
  :methods ((scaled (k) (* k (the twice)))))

(defparameter *calls* 0)

(define-object memo ()
  :input-slots ((base 1 :settable))
  :functions ((f :cached (k) (incf *calls*) (* k (the base)))
              (g :cached-equal (a b) (incf *calls*) (list a b (the base)))))

(format t "~&--- documentation, methods, cached functions~%")
;; the classic flat shape: class, string, class, string ...
(check (message-documentation 'documented :width) '(documented "The width."))
(check (message-documentation 'documented :depth) '(documented "Required, so settable."))
(check (message-documentation 'documented :twice) '(documented "Twice the width."))
(check (the-object (make-object 'documented :depth 1) (scaled 2)) 12)
(check (the-object (make-object 'documented :depth 1) (slot-documentation :twice))
       '(documented "Twice the width."))
(defparameter *m* (make-object 'memo))
(check (the-object *m* (f 3)) 3)
(check (the-object *m* (f 3)) 3)
(check *calls* 1)
(check (the-object *m* (g 1 2)) '(1 2 1))
(check (the-object *m* (g 1 2)) '(1 2 1))
(check *calls* 2)
(the-object *m* (set-slot! :base 10))
(check (the-object *m* (f 3)) 30)
(check *calls* 3)

;;; 4. redefinition at run time, with live instances

(format t "~&--- run-time redefinition~%")
(the-object *p* (set-slot! :x 6))
(the-object *p* (set-slot! :y 4))
(check (the-object *p* label) (format nil "~a point at rho ~a" :red (sqrt 52)))
;; the same clauses again: nothing is disturbed
(ensure-object 'point ()
               '(:input-slots ((x 0 :settable) (y 0 :settable))
                 :computed-slots ((rho (sqrt (+ (* (the x) (the x)) (* (the y) (the y))))))))
(check (slot-boundp *p* 'gdl-acc::label) t)
;; a different rho: label is recomputed, color is kept
(ensure-object 'point ()
               '(:input-slots ((x 0 :settable) (y 0 :settable))
                 :computed-slots ((rho (+ (abs (the x)) (abs (the y)))))))
(check (slot-boundp *p* 'gdl-acc::label) nil)
(check (slot-boundp *p* 'gdl-acc::color) t)
(check (the-object *p* rho) 10)
(check (the-object *p* label) (format nil "~a point at rho 10" :red))
;; the set values survived the redefinition
(check (the-object *p* x) 6)
;; one message at a time
(define-message 'point :computed-slots 'manhattan '(+ (the x) (the y)))
(check (the-object *p* manhattan) 10)
(check (the-object (make-object 'point-2x :x 1 :y 2) rho) 6)
(remove-message 'point 'manhattan)
(check-error (the-object *p* manhattan) no-such-message)
(check (the-object *p* rho) 10)
;; amendment keeps the rest
(define-object-amendment colored () :computed-slots ((shade (list (the color) :light))))
(check (the-object *p* shade) '(:red :light))
(check (the-object *p* label) (format nil "~a point at rho 10" :red))
;; an amendment may change a message's kind, and add a mixin
(define-object-amendment colored () :functions ((shade () (list (the color) :dark))))
(check (the-object *p* (shade)) '(:red :dark))
(check (mapcar #'second (message-source 'colored :shade)) '(:function))
(define-object tagged ()
  :input-slots ((tag :none)))
(define-object-amendment segment (tagged))
(check (the-object (make-object 'segment :start 0 :end 1) tag) :none)
(check (subseq (member 'tagged (the-object *r* whole all-mixins)) 0 2) '(tagged gmop-object))
;; back to Euclid for the rest of the file
(ensure-object 'point ()
               '(:input-slots ((x 0 :settable) (y 0 :settable))
                 :computed-slots ((rho (sqrt (+ (* (the x) (the x)) (* (the y) (the y))))))))
(check (the-object *p* rho) (sqrt 52) :test #'=)

;;; 5. the instance as prototype: a private definition over the class's

(format t "~&--- instance-level overrides~%")
(override-message *p* :computed-slots :rho 42)
(check (the-object *p* rho) 42)
(check (the-object *p* label) (format nil "~a point at rho 42" :red))
(check (the-object (make-object 'colored-point :x 3 :y 4) rho) 5 :test #'=)
(override-message *p* :functions :scaled '(k) '(* k (the rho)))
(check (the-object *p* (scaled 2)) 84)
(check (the-object *p* ((evaluate :scaled) (:apply (list 2)))) 84)
(check (the-object *p* (scaled (:apply (list 3)))) 126)
(check (first (first (first (message-source *p* :rho)))) :instance)
;; the instance's own messages lead the list, as the most specific
(check (first (the-object *p* message-list)) :rho)
(check (and (member :scaled (the-object *p* message-list)) t) t)

;;; 6. composition at run time, no define-object

(format t "~&--- run-time composition~%")
(defparameter *mixed* (mix-objects 'colored 'point))
(check (the-object (make-object *mixed* :x 0 :y 1 :color :blue) rho) 1 :test #'=)
(check (the-object (make-object *mixed* :color :blue) color) :blue)

;;; 7. introspection

(format t "~&--- introspection~%")
(check (subsetp '(:color :label :rho :x :y)
                (message-list 'colored-point :categories '(:input :computed)))
       t)
;; definition order: the type's own messages, then its mixins' (shade is a function by now)
(check (subseq (message-list 'colored-point :categories '(:computed)) 0 2) '(:label :rho))
(check (member :children (message-list 'colored-point)) t :test (lambda (a b) (eq (and a t) b)))
(check (mapcar #'second (message-source 'point-2x :rho)) '(:computed :computed))
(check (mapcar (lambda (s) (first (first s))) (message-source 'point-2x :rho))
       '(point-2x point))
(check (message-body (first (message-spec 'point :rho)))
       '((sqrt (+ (* (the x) (the x)) (* (the y) (the y))))))
;; the classic aggregate macros over a MOP sequence (kernel-aggregate-p)
(check (list-elements (the-object *r* segments) (the-element start) (< (the-element index) 2))
       '(0 2))

;;; 7b. the classic message-list, argument for argument

(format t "~&--- message-list, the classic way~%")
(check (the-object *r* (message-list :category :settable-optional-input-slots)) '(:span :divisions))
(check (the-object *r* (message-list :category :objects)) '(:whole))
(check (the-object *r* (message-list :category :quantified-objects)) '(:segments))
(check (the-object *r* (message-list :category :computed-slots :message-type :local)) '(:step :total))
;; gmop-object's own inputs are optional inputs too: :local or :base-part-type leaves them out
(check (the-object *r* (message-list :category :optional-input-slots :message-type :local)) '(:color :tint))
(check (the-object *r* (message-list :category :optional-input-slots :base-part-type 'gmop-object)) '(:color :tint))
(check (the-object (make-object 'segment :start 0 :end 1) (message-list :category :required-input-slots)) '(:start :end))
(check (the-object (make-object 'segment :start 0 :end 1) (message-list :category :defaulted-input-slots)) '(:color))
(check (the-object (make-object 'documented :depth 1) (message-list :category :methods :message-type :local)) '(:scaled))
(check (the-object *m* (message-list :category :functions :message-type :local :sort-order :by-name)) '(:f :g))
(check (the-object (make-object 'colored-point) (message-list :category :computed-slots :message-type :local :return-category? t))
       '(:label :computed-slots))
;; *p* carries an instance-level :rho (section 5), which :local counts as its own
(check (the-object *p* (message-list :category :computed-slots :message-type :local)) '(:rho :label))
(check (the-object *p* (message-list :filter (lambda (category message)
                                               (declare (ignore message))
                                               (eq category :settable-optional-input-slots))))
       '(:x :y))
;; the sluice's own question, as it asks it
(check (subsetp '(:span :divisions)
                (the-object *r* (message-list :category :settable-optional-input-slots :base-part-type 'base-object)))
       t)
;; the no-argument form is still every message, the instance's own included
(check (and (member :scaled (the-object *p* message-list)) t) t)

;;; 8. formats and lenses: output functions dispatched on (format, object)

(define-format terse-format ()
  :slots ((separator " "))
  :functions ((:sep () (write-string (format-slot separator) *stream*))))

(define-lens (gendl-mop::base-format point) ()
  :output-functions
  ((cad-output () (write-env (:a "point " (the x) " " (the y))))
   (describe () (write-env (:a "a point")))))

(define-lens (gendl-mop::base-format colored-point) ()
  :output-functions
  ((describe () (write-env (:a "a " (the color) " ")) (call-next-message))))

(define-lens (terse-format point) ()
  :output-functions
  ((cad-output () (write-env (:a (the x)) (:sep) (:a (the y))))))

;; a MOP object under the CLASSIC base-format: the lens chain is
;; collected over the classic format's precedence list, and write-env
;; calls the classic format's own :a
(define-lens (base-format point) ()
  :output-functions
  ((cad-output () (write-env (:a "classic " (the x))))))

(format t "~&--- lenses~%")
(defparameter *q* (make-object 'colored-point :x 1 :y 2 :color :blue))
(check (with-output-to-string (s) (with-format (gendl-mop::base-format s) (write-the-object *q* cad-output)))
       "point 1 2")
(check (with-output-to-string (s) (with-format (gendl-mop::base-format s) (write-the-object *q* describe)))
       (format nil "a ~a a point" :blue))
(check (with-output-to-string (s) (with-format (terse-format s :separator ",") (write-the-object *q* cad-output)))
       "1,2")
(check (with-output-to-string (s) (with-format (terse-format s) (write-the-object *q* describe)))
       (format nil "a ~a a point" :blue))
(check (with-output-to-string (s) (with-format (gendl-mop::base-format s) (write-the-object *r* cad-output-tree)))
       "")
(check (with-output-to-string (s) (with-format (base-format s) (write-the-object *q* cad-output)))
       "classic 1")
(check (with-output-to-string (s) (with-format (base-format s) (write-the-object *r* cad-output-tree)))
       "")
(check (mapcar (lambda (spec) (first (message-origin spec))) (output-chain (make-object 'terse-format) *q* :describe))
       '((gendl-mop::base-format colored-point) (gendl-mop::base-format point)))

;;; 9. linearization is a knob: C3 on the classic example

(format t "~&--- C3 linearization~%")
(let ((*linearization* :c3))
  (define-object o ())
  (define-object f (o)) (define-object e (o)) (define-object d (o))
  (define-object c (d f)) (define-object b (d e))
  (define-object a (b c))
  (check (mapcar #'class-name
                 (subseq (gendl-mop::class-precedence-list (find-class 'a)) 0 7))
         '(a b c d e f o)))

;;; 10. the switch and the bridge

(format t "~&--- the kernel switch~%")
;; the bridge: the classic generic function carries a gmop-object method
(check (and (fboundp 'gdl-slots::rho)
            (typep (find-method #'gdl-slots::rho nil (list (find-class 'gmop-object)) nil) 'method))
       t)
;; a :kernel clause wins over *kernel*
(let ((*kernel* :classic))
  (eval '(define-object by-clause () :kernel :mop :computed-slots ((answer 42)))))
(check (typep (find-class 'by-clause) 'gmop-class) t)
(check (the-object (make-object 'by-clause) answer) 42)
;; the classic kernel is still there, and make-object finds it by the metaclass
(let ((*kernel* :classic))
  (eval '(define-object classic-box () :computed-slots ((volume 24)))))
(check (typep (find-class 'classic-box) 'gdl-class) t)
(check (the-object (make-object 'classic-box) volume) 24)
;; a MOP body reaches a classic object through the same generic functions
(define-object holder ()
  :computed-slots ((peek (the-object (make-object 'classic-box) volume))))
(check (the-object (make-object 'holder) peek) 24)
;; and SEND reaches a classic object too
(check (send (make-object 'classic-box) :volume) 24)
;; but a MOP object's children are MOP objects: one tree, one kernel
(define-object bad-parent ()
  :objects ((kid :type 'classic-box)))
(check-error (the-object (make-object 'bad-parent) kid) cross-kernel-child)
;; a type cannot change kernels in place (CLOS refuses to change a
;; class's metaclass): the MOP kernel says so
(check-error (let ((*kernel* :mop))
               (eval '(define-object classic-box () :computed-slots ((volume 25)))))
             error)
(check (the-object (make-object 'classic-box) volume) 24)
;; :dynamic: the expansion reads *kernel* when it is loaded (evaluated)
(let ((form (let ((*kernel* :dynamic))
              (macroexpand-1 '(define-object deferred () :computed-slots ((answer 8)))))))
  (check (first form) 'gdl::define-dynamically)
  (let ((*kernel* :mop)) (eval form))
  (check (typep (find-class 'deferred) 'gmop-class) t)
  (check (the-object (make-object 'deferred) answer) 8))
(let ((form (let ((*kernel* :dynamic))
              (macroexpand-1 '(define-object deferred-classic () :computed-slots ((answer 9)))))))
  (let ((*kernel* :dynamic)) (eval form))   ; :dynamic at load time means :classic
  (check (typep (find-class 'deferred-classic) 'gdl-class) t)
  (check (the-object (make-object 'deferred-classic) answer) 9))

;;; circular references: gdl:circular-reference, naming every message
;;; on the way round, as the classic kernel signals it

(define-object circle-pair ()
  :computed-slots ((a (+ 1 (the b))) (b (+ 1 (the a))) (plain 7)))
(define-object circle-trio ()
  :computed-slots ((a (+ 1 (the kid c))) (b (+ 1 (the a))))
  :objects ((kid :type 'circle-kid :input-b (the b))))
(define-object circle-kid ()
  :input-slots (input-b)
  :computed-slots ((c (+ 1 (the input-b)))))
(define-object circle-self ()
  :computed-slots ((a (+ 1 (the a)))))

(defun circle-of (object message)
  "The messages of the circular reference asking MESSAGE of OBJECT signals,
with whether the chain is complete; or what happened instead."
  (handler-case (list :value (send object message))
    (circular-reference (c)
      (list (mapcar #'second (circular-reference-chain c))
            (circular-reference-complete? c)))))

(check-error (the-object (make-object 'circle-pair) a) circular-message)
(check-error (the-object (make-object 'circle-pair) a) circular-reference)
(let ((pair (make-object 'circle-pair))
      (trio (make-object 'circle-trio)))
  (check (circle-of pair :a) '((:a :b) t))
  ;; nothing is left computing by the failure
  (check (circle-of pair :b) '((:b :a) t))
  (check (the-object pair plain) 7)
  (check (circle-of trio :a) '((:a :c :input-b :b) t))
  (check (handler-case (the-object trio a)
           (circular-reference (c)
             (mapcar #'first (circular-reference-chain c))))
         (list trio (the-object trio kid) (the-object trio kid) trio))
  (check (circle-of (make-object 'circle-self) :a) '((:a) t))
  (check (handler-case (the-object pair a)
           (circular-reference (c)
             (let ((report (princ-to-string c)))
               (subseq report 0 (min 29 (length report))))))
         "Circular reference detected: "))

;; a function on the way round: named when
;; *run-with-circular-reference-detection?* is true.  A cached function's
;; table is not a computation: without the switch the way is known as far
;; as it, and the chain says it is not complete.
(define-object circle-through ()
  :computed-slots ((through (+ 1 (the (twice 2))))
                   (kept (+ 1 (the (thrice 2)))))
  :functions ((twice (n) (* n (the through)))
              (thrice :cached (n) (* n (the kept)))))
(check (circle-of (make-object 'circle-through) :through) '((:through) t))
(check (circle-of (make-object 'circle-through) :kept) '((:kept :thrice) nil))
(let ((*run-with-circular-reference-detection?* t))
  (check (circle-of (make-object 'circle-through) :through) '((:through :twice) t))
  (check (circle-of (make-object 'circle-through) :kept) '((:kept :thrice) t))
  (check (circle-of (make-object 'circle-pair) :a) '((:a :b) t))
  (check (the-object (make-object 'circle-pair) plain) 7))

;; two threads asking for one message: the second waits for the first's
;; value, and it is not a circular reference
(defparameter *slow-started?* nil)
(defparameter *slow-count* 0)
(define-object circle-slow ()
  :computed-slots ((slow (progn (incf *slow-count*)
                                (setq *slow-started?* t)
                                (sleep 0.3)
                                42))))
(let* ((object (make-object 'circle-slow))
       (ask (lambda () (handler-case (the-object object slow)
                         (error (c) (princ-to-string c)))))
       (thread (bt:make-thread ask)))
  (loop repeat 2000 until *slow-started?* do (sleep 0.01))
  (check (list (funcall ask) (bt:join-thread thread) *slow-count*) '(42 42 1)))

;; eight threads asking one new object for one message at the same
;; moment: one of them computes it and the others get its value.  Until
;; 2026-12-05 a thread looked whether the cell was free and then took it,
;; with nothing between, and several could each find it free and compute
;; it; they could also each make a cell of their own for the message.
;; A hundred rounds asking the slot itself, a hundred asking a slot that
;; reads it.
(defparameter *race-count* 0)
(defparameter *race-count-lock* (bt:make-lock "race count"))
(defparameter *race-go?* nil)
(define-object race-thing ()
  :computed-slots ((raced (progn (bt:with-lock-held (*race-count-lock*) (incf *race-count*))
                                 (sleep 0.002)
                                 42))
                   (above (+ 1 (the raced)))))

(defun race-round (threads message)
  "A new race-thing asked MESSAGE by THREADS threads let go together: the
distinct answers, and how many times its slot raced was computed."
  (let ((object (make-object 'race-thing)))
    (setq *race-count* 0 *race-go?* nil)
    (let ((askers (mapcar (lambda (n)
                            (declare (ignore n))
                            (bt:make-thread
                             (lambda ()
                               (loop until *race-go?* do (bt:thread-yield))
                               (handler-case (send object message)
                                 (error (c) (princ-to-string c))))))
                          (make-list threads))))
      (setq *race-go?* t)
      (list (remove-duplicates (mapcar #'bt:join-thread askers) :test #'equal)
            *race-count*))))

(check (remove-duplicates (loop repeat 100 collect (race-round 8 :raced)) :test #'equal)
       '(((42) 1)))
(check (remove-duplicates (loop repeat 100 collect (race-round 8 :above)) :test #'equal)
       '(((43) 1)))

;; a slot set while a thread is computing it: the set stands, and the
;; thread that was computing answers from the value set.  Until 2026-12-05
;; the value it had computed went over the one set.
(defparameter *set-started?* nil)
(define-object race-set ()
  :input-slots ((slow (progn (setq *set-started?* t) (sleep 0.3) :computed) :settable))
  :computed-slots ((above (list (the slow)))))
(let* ((object (make-object 'race-set))
       (thread (bt:make-thread (lambda ()
                                 (handler-case (the-object object above)
                                   (error (c) (princ-to-string c)))))))
  (loop repeat 2000 until *set-started?* do (sleep 0.01))
  (the-object object (set-slot! :slow :set))
  (check (list (bt:join-thread thread) (the-object object slow) (the-object object above))
         '((:set) :set (:set))))

;;; 11. the kernel's tables under eight threads (cells.lisp, "Tables and
;;; threads").  Until 2026-12-05 none of them was guarded.  Each check
;;; below failed before that date on SBCL, on Clozure CL or on both, but
;;; the one of a class's table of instances, which no run made fail.

(defun together (function &optional (threads 8))
  "FUNCTION, of a thread's number, called by THREADS threads let go
together.  Two values: the list of their answers, and how many of them
signaled instead of answering."
  (setq *race-go?* nil)
  (let* ((askers (loop for n below threads
                       collect (let ((n n))
                                 (bt:make-thread
                                  (lambda ()
                                    (loop until *race-go?* do (bt:thread-yield))
                                    (handler-case (funcall function n)
                                      (serious-condition () '%signaled%)))))))
         (answers (progn (setq *race-go?* t) (mapcar #'bt:join-thread askers))))
    (values (remove '%signaled% answers) (count '%signaled% answers))))

(defmacro tally (&body body)
  "The value of BODY, or what it signaled, as text."
  `(handler-case (progn ,@body)
     (serious-condition (c) (princ-to-string c))))

;; A :cached function called by eight threads at once, for keys they all
;; ask and keys of their own: nothing signals, every answer is right, no
;; answer is lost (asking again, alone, runs no body), and the threads
;; that asked for one key were all given the one answer kept.
(define-object race-cached ()
  :input-slots ((base 1 :settable))
  :functions ((f :cached (k)
                 (bt:with-lock-held (*race-count-lock*) (incf *race-count*))
                 (* k (the base)))
              (g :cached-equal (a b)
                 (bt:with-lock-held (*race-count-lock*) (incf *race-count*))
                 (list a b (the base)))))

(check (tally
         (let ((signaled 0) (wrong 0) (lost 0) (split 0) (keys 100))
           (dotimes (round 20)
             (let ((object (make-object 'race-cached)))
               (multiple-value-bind (answers errors)
                   (together (lambda (n)
                               (let ((mine nil) (bad 0))
                                 (dotimes (k keys)
                                   (unless (eql (the-object object (f k)) k) (incf bad))
                                   (push (the-object object (g k 0)) mine))
                                 (dotimes (k keys)
                                   (let ((key (+ 1000 (* 1000 n) k)))
                                     (unless (eql (the-object object (f key)) key) (incf bad))))
                                 (cons bad (nreverse mine)))))
                 (incf signaled errors)
                 (incf wrong (reduce #'+ (mapcar #'car answers)))
                 (setq *race-count* 0)
                 (dotimes (k keys) (the-object object (f k)) (the-object object (g k 0)))
                 (dotimes (n 8) (dotimes (k keys) (the-object object (f (+ 1000 (* 1000 n) k)))))
                 (incf lost *race-count*)
                 (dotimes (k keys)
                   (when (> (length (remove-duplicates (mapcar (lambda (answer) (nth k (cdr answer))) answers)
                                                       :test #'eq))
                            1)
                     (incf split))))))
           (list :signaled signaled :wrong wrong :lost lost :split split)))
       '(:signaled 0 :wrong 0 :lost 0 :split 0))

;; A sequence asked for its elements by eight threads at once: every
;; thread is given the same object for an index, the one the sequence keeps.
(define-object race-part ()
  :input-slots ((n 0)))
(define-object race-holder ()
  :input-slots ((slots (list 0) :settable))
  :objects ((parts :type 'race-part :sequence (:size 64) :n (the-child index))
            (pegs :type 'race-part :sequence (:indices (the slots)) :n 1)))

(check (tally
         (let ((signaled 0) (split 0) (strays 0))
           (dotimes (round 30)
             (let ((holder (make-object 'race-holder)))
               (the-object holder parts number-of-elements)
               (multiple-value-bind (answers errors)
                   (together (lambda (n)
                               (declare (ignore n))
                               (loop for i below 64 collect (the-object holder (parts i)))))
                 (incf signaled errors)
                 (dotimes (i 64)
                   (let ((given (remove-duplicates (mapcar (lambda (answer) (nth i answer)) answers)
                                                   :test #'eq)))
                     (when (> (length given) 1) (incf split))
                     (incf strays (count-if-not (lambda (element) (eq element (the-object holder (parts i))))
                                                given)))))))
           (list :signaled signaled :split split :strays strays)))
       '(:signaled 0 :split 0 :strays 0))

;; Eight threads each insert twenty indices of their own into one variable
;; sequence and ask for each element, then each delete theirs: every insert
;; stands (the list has them all), then every delete does.
(check (tally
         (let* ((holder (make-object 'race-holder))
                (pegs (the-object holder pegs))
                (first-size (the-object pegs number-of-elements)))
           (multiple-value-bind (answers inserts-signaled)
               (together (lambda (n)
                           (dotimes (k 20)
                             (the-object pegs (insert! (+ 1 (* 100 n) k)))
                             (the-object pegs (element (+ 1 (* 100 n) k))))))
             (declare (ignore answers))
             (let ((size (the-object pegs number-of-elements))
                   (made (length (the-object pegs instantiated-indices))))
               (multiple-value-bind (answers deletes-signaled)
                   (together (lambda (n)
                               (dotimes (k 20) (the-object pegs (delete! (+ 1 (* 100 n) k))))))
                 (declare (ignore answers))
                 (list first-size inserts-signaled size made deletes-signaled
                       (the-object pegs number-of-elements)
                       (the-object pegs instantiated-indices)))))))
       '(1 0 161 160 0 1 nil))

;; Instances of one type made by eight threads at once are all in the
;; class's table, where a redefinition looks for them.
(check (tally
         (multiple-value-bind (answers signaled)
             (together (lambda (n) (loop for k below 500 collect (make-object 'race-part :n (+ k (* 1000 n))))))
           (let ((table (gendl-mop::class-instances (find-class 'race-part))))
             (list signaled
                   (count-if-not (lambda (object) (gethash object table)) (apply #'append answers))))))
       '(0 0))

;; Message names met for the first time by eight threads at once, some by
;; one thread and some by all: each has its bridge, and nothing signals.
(check (tally
         (flet ((own (n k) (intern (format nil "RACE-BRIDGE-~d-~d" n k) :keyword))
                (shared (k) (intern (format nil "RACE-SHARED-BRIDGE-~d" k) :keyword)))
           (multiple-value-bind (answers signaled)
               (together (lambda (n)
                           (dotimes (k 20)
                             (gendl-mop::ensure-message-bridge (own n k))
                             (gendl-mop::ensure-message-bridge (shared k)))))
             (declare (ignore answers))
             (let ((object (make-object 'race-part)) (missing 0))
               (flet ((look (key)
                        (let ((generic (find-symbol (symbol-name key) :gdl-slots)))
                          (unless (and generic
                                       (gethash generic gendl-mop::*bridged-generics*)
                                       (fboundp generic)
                                       (compute-applicable-methods (fdefinition generic) (list object)))
                            (incf missing)))))
                 (dotimes (n 8) (dotimes (k 20) (look (own n k))))
                 (dotimes (k 20) (look (shared k))))
               (list signaled missing)))))
       '(0 0))

;; Output functions added to one lens by eight threads at once, each as
;; an amendment: the lens has them all.
(define-object race-lensed ()
  :computed-slots ((zero 0)))
(check (tally
         (let ((pair (gendl-mop::ensure-lens 'gendl-mop::base-format 'race-lensed)))
           (multiple-value-bind (answers signaled)
               (together (lambda (n)
                           (dotimes (k 10)
                             (gendl-mop::ensure-lens 'gendl-mop::base-format 'race-lensed :amend? t
                                                     :output-functions
                                                     (list (list (intern (format nil "RACE-OUT-~d-~d" n k)
                                                                         :gendl-mop-test)
                                                                 () n))))))
             (declare (ignore answers))
             (list signaled (length (gethash pair gendl-mop::*lenses*))))))
       '(0 80))

;; Messages added to one type by eight threads at once: an object of the
;; type answers every one of them.
(define-object race-amended ()
  :computed-slots ((zero 0)))
(check (tally
         (flet ((name (n k) (intern (format nil "RACE-ADDED-~d-~d" n k) :gendl-mop-test)))
           (multiple-value-bind (answers signaled)
               (together (lambda (n)
                           (dotimes (k 4)
                             (define-message 'race-amended :computed-slots (name n k) (+ k (* 100 n))))))
             (declare (ignore answers))
             (let ((object (make-object 'race-amended)) (unanswered 0))
               (dotimes (n 8)
                 (dotimes (k 4)
                   (unless (eql (ignore-errors (send object (name n k))) (+ k (* 100 n)))
                     (incf unanswered))))
               (list signaled unanswered)))))
       '(0 0))

;; Messages given to one object alone by eight threads at once: it has
;; them all.
(check (tally
         (let ((object (make-object 'race-part)))
           (multiple-value-bind (answers signaled)
               (together (lambda (n)
                           (dotimes (k 10)
                             (override-message object :computed-slots
                                               (intern (format nil "RACE-OWN-~d-~d" n k) :gendl-mop-test)
                                               (+ k (* 100 n))))))
             (declare (ignore answers))
             (list signaled (length (gendl-mop::%own-specs object))))))
       '(0 80))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(when (plusp *failures*)
  (error "~d of ~d checks failed" *failures* *checks*))
