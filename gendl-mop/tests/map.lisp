;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Gendl against the Meta-Attribute Protocol (MAP), under either
;;;; kernel.  release-notes/2026-10-26-gendl-and-the-map.org is the
;;;; account this file checks: the MAP is Andrew K. Wolven's proposed
;;;; list of attribute classes (the release note says where to read
;;;; his document); each section below takes one of its
;;;; concepts, says what Gendl does with it, and checks that.
;;;;
;;;; Load it with gdl:*kernel* bound to the kernel under test:
;;;;
;;;;     (let ((gdl:*kernel* :classic)) (load "gendl-mop/tests/map.lisp"))
;;;;     (let ((gdl:*kernel* :mop))     (load "gendl-mop/tests/map.lisp"))
;;;;
;;;; The types are defined in a package named for the kernel, so both
;;;; runs can share an image.  CHECK counts; PROBE prints what the
;;;; kernel does without counting, for the behaviors the release note
;;;; reports rather than asserts.  The run ends with a tally and
;;;; signals if any check failed.

(unless (member gdl:*kernel* '(:classic :mop))
  (error "Load this file with gdl:*kernel* bound to :classic or :mop; it is ~s" gdl:*kernel*))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; package names spelled as this reader spells a symbol, so the
  ;; gendl-map-test-a::span below reads on Allegro's modern mode too
  (defparameter cl-user::*map-test-package*
    (concatenate 'string (symbol-name :gendl-map-test-) (symbol-name gdl:*kernel*)))
  ;; two packages that use neither each other nor gdl, for the
  ;; message-name section: a::span and b::span are distinct symbols
  (dolist (name (list (symbol-name :gendl-map-test-a) (symbol-name :gendl-map-test-b)))
    (unless (find-package name) (make-package name :use nil)))
  (unless (find-package cl-user::*map-test-package*)
    (let ((package (make-package cl-user::*map-test-package* :use (list :common-lisp))))
      (shadowing-import (list 'gdl:the) package)   ; gdl's THE over cl:the, as smoke.lisp has it
      (use-package :gdl package))))

(in-package #.cl-user::*map-test-package*)

(defparameter *failures* 0)
(defparameter *checks* 0)
(defparameter *kernel* gdl:*kernel*)

(defmacro check (form expected &key (test '#'equal))
  `(let ((got ,form) (want ,expected))
     (incf *checks*)
     (if (funcall ,test got want)
         (format t "~&  ok   ~s~%" ',form)
         (progn (incf *failures*)
                (format t "~&  FAIL ~s~%       got ~s, wanted ~s~%" ',form got want)))))

(defmacro check-error (form)
  `(progn
     (incf *checks*)
     (handler-case (progn ,form
                          (incf *failures*)
                          (format t "~&  FAIL ~s did not signal an error~%" ',form))
       (error (e) (format t "~&  ok   ~s signals: ~a~%" ',form
                          (let ((text (princ-to-string e)))
                            (subseq text 0 (min 70 (length text)))))))))

(defmacro probe (form)
  "Print what FORM does under this kernel: its value, or the error it
signals.  Not counted."
  `(handler-case (let ((value (handler-bind ((warning #'muffle-warning)) ,form)))
                   (format t "~&  probe ~s~%        => ~s~%" ',form value))
     (error (e) (format t "~&  probe ~s~%        signals ~a~%" ',form
                        (let ((text (princ-to-string e)))
                          (subseq text 0 (min 90 (length text))))))))

(format t "~&=== Gendl against the MAP, kernel ~s~%" *kernel*)

;;; 1. Message names (the one difference of principle).  A message is
;;;    named by its symbol-name, in any package: a::span, b::span and
;;;    :span are one message.

(define-object a-source ()
  :input-slots ((gendl-map-test-a::span 21)))

(define-object b-reader ()
  :computed-slots ((gendl-map-test-b::doubled (* 2 (the gendl-map-test-b::span)))))

(define-object both (b-reader a-source))

(format t "~&--- 1. message names are package-immune~%")
(check (the-object (make-object 'both) doubled) 42)
(check (the-object (make-object 'both :span 5) doubled) 10)
(check (the-object (make-object 'both) gendl-map-test-a::doubled) 42)
;; and so a subclass's span SHADOWS the superclass's, whatever package
;; spelled either: one message, one slot
(define-object a-shadow (both)
  :computed-slots ((gendl-map-test-b::span 100)))
(check (the-object (make-object 'a-shadow) doubled) 200)
(check (count :span (the-object (make-object 'a-shadow) (message-list))) 1)

;;; 2. Inputs: ordinary (required), optional, defaulting

(define-object inputs ()
  :input-slots (required
                (optional 1)
                (follower (+ 10 (the optional)))))

(format t "~&--- 2. inputs~%")
(check-error (the-object (make-object 'inputs) required))        ; ordinary input, nothing provided
(check (the-object (make-object 'inputs :required 3) required) 3)
(check (the-object (make-object 'inputs) optional) 1)            ; optional input: its form
(check (the-object (make-object 'inputs :optional 2) optional) 2)
(let ((o (make-object 'inputs)))
  (check (the-object o follower) 11)
  (the-object o (set-slot! :optional 5))
  (check (the-object o follower) 15)       ; an input's form re-evaluated when what it read changed
  (the-object o (set-slot! :follower 99))
  (the-object o (set-slot! :optional 6))
  (check (the-object o follower) 99))      ; a set input stays set

;;; 3. Defaulting inputs: answered by the nearest ancestor that passes
;;;    the name down; :trickle-down-slots on the ancestor is the MAP's
;;;    :descending.  The MAP's "defaulting optional input" is Gendl's
;;;    (name default :defaulting); its "defaulting ordinary input" is
;;;    Gendl's required input, a bare symbol, which an ancestor may
;;;    answer and which errors when none does.

(define-object leaf ()
  :input-slots ((color :unpainted :defaulting)
                size))

(define-object painted-assembly ()
  :input-slots ((color :red) (size 5))
  :trickle-down-slots (color size)
  :objects ((part :type 'leaf)))

(define-object bare-assembly ()
  :objects ((part :type 'leaf)))

(format t "~&--- 3. defaulting inputs~%")
(check (the-object (make-object 'painted-assembly) part color) :red)        ; the ancestor answers
(check (the-object (make-object 'painted-assembly) part size) 5)
(check (the-object (make-object 'bare-assembly) part color) :unpainted)     ; no ancestor: own form
(check-error (the-object (make-object 'bare-assembly) part size))           ; no ancestor, no form

;;; 4. Attributes: ordinary (cached), uncached, modifiable (:settable)

(defparameter *evaluations* 0)

(define-object attributes ()
  :input-slots ((a 10))
  :computed-slots ((counted (progn (incf *evaluations*) (1+ (the a))))
                   (fresh (progn (incf *evaluations*) (1+ (the a))) :uncached)
                   (b (1+ (the a)) :settable)
                   (c (1+ (the b)))))

(format t "~&--- 4. attributes~%")
(let ((o (make-object 'attributes)))
  (setq *evaluations* 0)
  (the-object o counted) (the-object o counted)
  (check *evaluations* 1)                                 ; ordinary: computed once
  (setq *evaluations* 0)
  (the-object o fresh) (the-object o fresh)
  (check *evaluations* 2)                                 ; uncached: every read
  (check (the-object o c) 12)                             ; modifiable: its form at first
  (the-object o (set-slot! :b 0))
  (check (the-object o c) 1)
  (the-object o (set-slot! :a 20))
  (check (the-object o c) 1)                              ; a set modifiable stays set
  (the-object o (restore-slot-default! :b))
  (check (the-object o c) 22))                            ; back to its form (not in the MAP)

;;; 5. Components: :type, provided inputs with self the parent and
;;;    the-child the child, superior, root, children, root-path

(define-object wheel ()
  :input-slots ((radius 1) (position nil)))

(define-object cart ()
  :input-slots ((wheel-radius 3))
  :objects ((front :type 'wheel
                   :radius (the wheel-radius)
                   :position (list :front (the-child radius)))
            (rear :type 'wheel :radius (* 2 (the wheel-radius)))))

(format t "~&--- 5. components~%")
(let* ((c (make-object 'cart)) (front (the-object c front)))
  (check (the-object front radius) 3)
  (check (the-object front position) '(:front 3))
  (check (the-object c rear radius) 6)
  (check (eq (the-object front parent) c) t)
  (check (eq (the-object front root) c) t)
  (check (eq (the-object c root) c) t)
  (check (the-object c parent) nil)
  (check (length (the-object c children)) 2)
  (check (eq (the-object c (follow-root-path (the-object front root-path))) front) t)
  (probe (the-object front root-path)))

;;; 6. Aggregates: :sequence (:size n) and (:indices list); list-elements,
;;;    index, aggregate.

(define-object element ()
  :input-slots (index-seen))

(define-object aggregates ()
  :input-slots ((n 3) (keys '(:x :y)))
  :objects ((by-size :type 'element :sequence (:size (the n))
                     :index-seen (the-child index))
            (by-index :type 'element :sequence (:indices (the keys))
                      :index-seen (the-child index))))

(format t "~&--- 6. aggregates~%")
(let ((o (make-object 'aggregates)))
  (check (the-object o by-size number-of-elements) 3)
  (check (list-elements (the-object o by-size) (the-element index-seen)) '(0 1 2))
  (check (list-elements (the-object o by-index) (the-element index-seen)) '(:x :y))
  (check (the-object o (by-size 1) index) 1)
  (check (the-object o (by-index :y) index) :y)
  (check (eq (the-object o (by-size 1) aggregate) (the-object o by-size)) t)
  (check (eq (the-object o (by-size 1) parent) o) t)
  (check (length (the-object o children)) 5)
  (the-object o (set-slot! :n 4))
  (check (the-object o by-size number-of-elements) 4))

;;; 7. Pseudo-inputs: an input the child's type does not declare,
;;;    named in the clause.

(define-object plain ()
  :computed-slots ((twice (* 2 (the given)))))

(define-object giver ()
  :objects ((child :type 'plain :pseudo-inputs (given) :given 21)))

(format t "~&--- 7. pseudo-inputs~%")
(check (the-object (make-object 'giver) child given) 21)
(check (the-object (make-object 'giver) child twice) 42)

;;; 8. Part/whole defaulting: object names always trickle down, so a
;;;    descendant reaches a sibling branch by name (the MAP's
;;;    part-whole-defaulting); and a descendant with no definition of
;;;    a trickled-down name gets the ancestor's value.

(define-object station ()
  :input-slots ((depth 1))
  :computed-slots ((station-id (the depth)))
  :objects ((reader :type 'station-reader)
            (sibling :type 'wheel :radius 99)))

(define-object station-reader ()
  :computed-slots ((sibling-radius (the sibling radius))
                   (seen (the station-id))))

(define-object station-top (station)
  :trickle-down-slots (station-id))

(format t "~&--- 8. part/whole defaulting~%")
(check (the-object (make-object 'station-top) reader sibling-radius) 99)
(check (the-object (make-object 'station-top) reader seen) 1)

;;; 9. Shadowing an input by an attribute in a subclass; setting a
;;;    non-settable.

(define-object open-one ()
  :input-slots ((one 1)))

(define-object closed-one (open-one)
  :computed-slots ((one 2)))

(format t "~&--- 9. shadowing and non-settables~%")
(check (the-object (make-object 'closed-one) one) 2)
(probe (the-object (make-object 'closed-one :one 5) one))     ; a toplevel input for a shadowed name
(let ((o (make-object 'closed-one)))
  (probe (progn (the-object o (set-slot! :one 7)) (the-object o one)))          ; the default: refused, as the MAP's read-only error
  (let ((gdl:*override-non-settables?* t))
    (probe (progn (the-object o (set-slot! :one 8)) (the-object o one)))))     ; bound t: warned and set

;;; 10. :type given a class object, which the MAP allows.

(define-object by-class ()
  :objects ((part :type (find-class 'wheel) :radius 4)))

(format t "~&--- 10. :type as a class object~%")
(probe (the-object (make-object 'by-class) part radius))

;;; 11. The gendl-mop kernel only: a message IS a slot, as the MAP
;;;     describes attributes -- slot-value reads it, (setf slot-value)
;;;     sets it with dependency maintenance, slot-boundp means
;;;     computed; and a definition can lose a message.

(when (eq *kernel* :mop)
  (format t "~&--- 11. gendl-mop: attributes are slots~%")
  (let ((o (make-object 'attributes)))
    (check (slot-boundp o 'gdl-acc::c) nil)
    (check (slot-value o 'gdl-acc::c) 12)                    ; (the c) through slot-value
    (check (slot-boundp o 'gdl-acc::c) t)
    (setf (slot-value o 'gdl-acc::a) 20)                      ; the MAP's own example
    (check (slot-value o 'gdl-acc::c) 22)
    (check (the-object o c) 22))
  (define-object losable ()
    :computed-slots ((keep 1) (lose 2)))
  (check (the-object (make-object 'losable) lose) 2)
  (gendl-mop:remove-message 'losable :lose)
  (check (member :lose (the-object (make-object 'losable) (message-list))) nil)
  (check (the-object (make-object 'losable) keep) 1))

(format t "~&~d checks, ~d failures (kernel ~s)~%" *checks* *failures* *kernel*)
(when (plusp *failures*)
  (error "~d of ~d checks failed under ~s" *failures* *checks* *kernel*))
