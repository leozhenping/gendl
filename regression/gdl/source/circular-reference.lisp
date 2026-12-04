;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; A slot whose value needs itself, directly or through other slots,
;; signals gdl:circular-reference, an error whose chain names the slots
;; on the way round: (object message) entries, each needing the value of
;; the next, under both kernels and with no switch set.  Until 2026-12-04
;; the classic kernel recursed until the stack ran out, unless the code
;; had been compiled with *compile-circular-reference-detection?* and was
;; run with *run-with-circular-reference-detection?*; and with both of
;; those it named no slot and refused two things that are not circular, a
;; slot whose body asks for its inherited default with call-next-method
;; and a function that calls itself.  The MOP kernel signalled an error
;; naming one slot, and signalled it also for a second thread that asked
;; for a slot while the first was computing it.
;;
;; The cases are the same under both kernels (the :classic and :mop
;; groups, each kernel's objects defined with its :kernel clause): two
;; slots that read each other; three, asked at the first and at the
;; second; three across a child and its input; a slot that reads itself;
;; the second slot asked after the first failed (the failure must leave
;; nothing claimed); an ordinary slot of the same object afterwards; a
;; function on the way round, which is not named; things that must not be
;; taken for circular (a function that calls itself, a sequence summed by
;; its parent); and two threads asking for one slot, which is computed
;; once and is not circular.  Each circular case holds the chain's
;; messages, that the chain is complete, that its objects are the ones
;; asked, and the first words of the report.
;;
;; The switches name the functions on the way round as well: the two of
;; them under the classic kernel (:classic-switches, whose objects are
;; defined with the compile-time one on), the run-time one alone under
;; the MOP kernel (:mop-switch).  Neither refuses call-next-method or a
;; recursive function any more.
;;
;; The classic kernel has two more groups.  :inherited-default holds what
;; comes back into a slot legally: call-next-method in a slot's body, one
;; and two classes up, with and without a set in between, and two slots
;; that default from each other.  :long-way holds a circle of 200 slots:
;; it is signalled without the stack running out, naming the slot and the
;; one that asked while gdl:*slot-reentry-limit* is less than their
;; number and every slot when it is more; and a circular reference found
;; with dependency tracking off.
;;

(defvar *cr-slow-started?* nil)
(defvar *cr-slow-count* 0)

(defmacro define-circular-reference-probes (kernel pair itself three trio kid fine through slow)
  `(progn
     (define-object ,pair ()
       :kernel ,kernel
       :computed-slots ((a (+ 1 (the b)))
                        (b (+ 1 (the a)))
                        (plain 7)))
     (define-object ,itself ()
       :kernel ,kernel
       :computed-slots ((a (+ 1 (the a)))))
     (define-object ,three ()
       :kernel ,kernel
       :computed-slots ((a (+ 1 (the b)))
                        (b (+ 1 (the c)))
                        (c (+ 1 (the a)))))
     (define-object ,trio ()
       :kernel ,kernel
       :computed-slots ((a (+ 1 (the kid c)))
                        (b (+ 1 (the a))))
       :objects ((kid :type ',kid :input-b (the b))))
     (define-object ,kid ()
       :kernel ,kernel
       :input-slots (input-b)
       :computed-slots ((c (+ 1 (the input-b)))))
     (define-object ,fine ()
       :kernel ,kernel
       :input-slots ((n 5))
       :computed-slots ((factorial (the (fact (the n))))
                        (total (let ((sum 0))
                                 (dolist (part (list-elements (the parts)) sum)
                                   (incf sum (the-object part c))))))
       :objects ((parts :type ',kid :sequence (:size (the n)) :input-b (the-child index)))
       :functions ((fact (n) (if (<= n 1) 1 (* n (the (fact (1- n))))))))
     (define-object ,through ()
       :kernel ,kernel
       :computed-slots ((through (+ 1 (the (twice 2)))))
       :functions ((twice (n) (* n (the through)))))
     (define-object ,slow ()
       :kernel ,kernel
       :computed-slots ((slow (progn (incf *cr-slow-count*)
                                     (setq *cr-slow-started?* t)
                                     (sleep 0.3)
                                     42))))))

(define-circular-reference-probes :classic
  cr-pair-classic cr-itself-classic cr-three-classic cr-trio-classic cr-kid-classic
  cr-fine-classic cr-through-classic cr-slow-classic)

(define-circular-reference-probes :mop
  cr-pair-mop cr-itself-mop cr-three-mop cr-trio-mop cr-kid-mop
  cr-fine-mop cr-through-mop cr-slow-mop)

(define-object cr-base ()
  :input-slots ((x 1 :settable))
  :computed-slots ((v (* 2 (the x)))))

(define-object cr-derived (cr-base)
  :computed-slots ((v (+ 100 (call-next-method)))))

(define-object cr-derived-again (cr-derived)
  :computed-slots ((v (+ 1000 (call-next-method)))))

;; Two slots that default from each other, as base-view's center and
;; corner do: the second pass through center takes the other branch, so
;; center is entered again once, inside itself, and that is legal.
(defvar *cr-second-pass?* nil)

(define-object cr-either-given ()
  :computed-slots ((center (if *cr-second-pass?* 10 (+ 5 (the corner))))
                   (corner (let ((*cr-second-pass?* t)) (- (the center) 5)))))

;; A circle of 200 slots, s0 needing s1 and so on round to s0.
(defmacro define-cr-ring (name size)
  `(define-object ,name ()
     :computed-slots
     ,(mapcar #'(lambda (n)
                  `(,(read-from-string (format nil "s~d" n))
                    (+ 1 (the ,(read-from-string (format nil "s~d" (mod (1+ n) size)))))))
              (list-of-numbers 0 (1- size)))))

(define-cr-ring cr-ring 200)

;; The compile-time switch is read when a definition is expanded.
(let ((gdl:*compile-circular-reference-detection?* t))
  (eval '(progn
          (define-object cr-watched ()
            :kernel :classic
            :input-slots ((n 5))
            :computed-slots ((a (+ 1 (the b)))
                             (b (+ 1 (the a)))
                             (through (+ 1 (the (twice 2))))
                             (factorial (the (fact (the n))))
                             (v 3))
            :functions ((twice (n) (* n (the through)))
                        (fact (n) (if (<= n 1) 1 (* n (the (fact (1- n))))))))
          (define-object cr-watched-derived (cr-watched)
            :kernel :classic
            :computed-slots ((v (+ 100 (call-next-method))))))))


(defun cr-circular (thunk messages &key objects (complete? t))
  ":ok when THUNK signals gdl:circular-reference whose chain names
MESSAGES in order, on OBJECTS when given, and is complete or not as
COMPLETE? says; else what happened."
  (handler-case (list :value (funcall thunk))
    (gdl:circular-reference (condition)
      (let ((chain (gdl:circular-reference-chain condition))
            (report (princ-to-string condition))
            (opening "Circular reference detected: "))
        (cond ((not (equal (mapcar #'second chain) messages))
               (list :chain (mapcar #'second chain)))
              ((not (eq (and (gdl:circular-reference-complete? condition) t) complete?))
               (list :complete? (gdl:circular-reference-complete? condition)))
              ((and objects (not (every #'eq (mapcar #'first chain) objects)))
               :chain-on-other-objects)
              ((not (and (> (length report) (length opening))
                         (string= opening (subseq report 0 (length opening)))))
               (list :report report))
              (t :ok))))
    (error (condition) (format nil "~a" condition))
    (serious-condition (condition) (list :not-an-error (type-of condition)))))

(defun cr-value (thunk expected)
  (handler-case (let ((value (funcall thunk)))
                  (if (equal value expected) :ok (list :got value)))
    (error (condition) (format nil "~a" condition))
    (serious-condition (condition) (list :not-an-error (type-of condition)))))

(defun cr-two-threads (type)
  "Asks for the slow slot of one object of TYPE from another thread and,
once that thread is computing it, from this one: what each was given and
how many times the slot was computed."
  (setq *cr-slow-started?* nil *cr-slow-count* 0)
  (flet ((ask (object)
           (handler-case (the-object object slow)
             (error (condition) (format nil "~a" condition)))))
    (let* ((object (make-object type))
           (thread (bt2:make-thread #'(lambda () (ask object)))))
      (do ((waited 0 (1+ waited)))
          ((or *cr-slow-started?* (> waited 2000)))
        (sleep 0.01))
      (let ((here (ask object)))
        (list here (bt2:join-thread thread) *cr-slow-count*)))))

(defun cr-kernel-cases (pair itself three trio fine through slow)
  (let ((two (make-object pair))
        (kid-first (make-object trio))
        (across (make-object trio)))
    (list
     :two-slots (cr-circular #'(lambda () (the-object two a)) '(:a :b) :objects (list two two))
     ;; Nothing is left claimed by the failure: b fails in its own right,
     ;; with b first, and a slot off the circle answers.
     :second-slot-asked-next (cr-circular #'(lambda () (the-object two b)) '(:b :a))
     :plain-slot-afterwards (cr-value #'(lambda () (the-object two plain)) 7)
     :three-slots (cr-circular #'(lambda () (the-object (make-object three) a)) '(:a :b :c))
     :three-slots-asked-at-the-second
     (cr-circular #'(lambda () (the-object (make-object three) b)) '(:b :c :a))
     :three-slots-across-a-child
     (cr-circular #'(lambda () (the-object across a)) '(:a :c :input-b :b)
                  :objects (list across (the-object across kid) (the-object across kid) across))
     :asked-from-the-child
     (cr-circular #'(lambda () (the-object kid-first kid c)) '(:c :input-b :b :a))
     :slot-reading-itself
     (cr-circular #'(lambda () (the-object (make-object itself) a)) '(:a))
     :function-on-the-way-not-named
     (cr-circular #'(lambda () (the-object (make-object through) through)) '(:through))
     :recursive-function-is-not-circular
     (cr-value #'(lambda () (the-object (make-object fine) factorial)) 120)
     :sequence-summed-is-not-circular
     (cr-value #'(lambda () (the-object (make-object fine) total)) 15)
     :two-threads-one-slot (cr-value #'(lambda () (cr-two-threads slow)) '(42 42 1)))))

(defun cr-inherited-default-cases ()
  (let ((derived (make-object 'cr-derived)))
    (list
     :one-class-up (cr-value #'(lambda () (the-object derived v)) 102)
     :after-a-set (cr-value #'(lambda ()
                                (the-object derived (set-slot! :x 7))
                                (the-object derived v))
                            114)
     :two-classes-up (cr-value #'(lambda () (the-object (make-object 'cr-derived-again) v))
                               1102)
     :two-slots-defaulting-from-each-other
     (cr-value #'(lambda () (let ((object (make-object 'cr-either-given)))
                              (list (the-object object center) (the-object object corner))))
               '(10 5)))))

(defun cr-long-way-cases ()
  (list
   ;; More slots than the limit: caught after one turn and the limit,
   ;; with the slot that was then asked for and the one that asked.
   :longer-than-the-limit
   (cr-circular #'(lambda () (the-object (make-object 'cr-ring) s0)) '(:s64 :s63)
                :complete? nil)
   :limit-above-its-length
   (let ((gdl:*slot-reentry-limit* 250))
     (cr-circular #'(lambda () (the-object (make-object 'cr-ring) s0))
                  (mapcar #'(lambda (n) (make-keyword (format nil "s~d" n)))
                          (list-of-numbers 0 199))))
   ;; Nothing says who asks: the slot is counted by itself.
   :without-dependency-tracking
   (let ((gdl:*run-with-dependency-tracking?* nil))
     (cr-circular #'(lambda () (the-object (make-object 'cr-pair-classic) a)) '(:a)
                  :complete? nil))))

(defun cr-classic-switches-cases ()
  (let ((gdl:*run-with-circular-reference-detection?* t))
    (list
     :two-slots (cr-circular #'(lambda () (the-object (make-object 'cr-watched) a)) '(:a :b))
     :function-on-the-way-named
     (cr-circular #'(lambda () (the-object (make-object 'cr-watched) through))
                  '(:through :twice))
     ;; A definition compiled without the switch has its slots named.
     :definition-not-compiled-for-it
     (cr-circular #'(lambda () (the-object (make-object 'cr-through-classic) through))
                  '(:through))
     :recursive-function-is-not-circular
     (cr-value #'(lambda () (the-object (make-object 'cr-watched) factorial)) 120)
     :inherited-default-is-not-circular
     (cr-value #'(lambda () (the-object (make-object 'cr-watched-derived) v)) 103))))

(defun cr-mop-switch-cases ()
  (let ((gdl:*run-with-circular-reference-detection?* t))
    (list
     :two-slots (cr-circular #'(lambda () (the-object (make-object 'cr-pair-mop) a)) '(:a :b))
     :function-on-the-way-named
     (cr-circular #'(lambda () (the-object (make-object 'cr-through-mop) through))
                  '(:through :twice))
     :three-slots-across-a-child
     (cr-circular #'(lambda () (the-object (make-object 'cr-trio-mop) a))
                  '(:a :c :input-b :b))
     :recursive-function-is-not-circular
     (cr-value #'(lambda () (the-object (make-object 'cr-fine-mop) factorial)) 120))))

(define-object circular-reference-test ()
  :computed-slots
  ((regression-test-data
    (list :classic (cr-kernel-cases 'cr-pair-classic 'cr-itself-classic 'cr-three-classic
                                    'cr-trio-classic 'cr-fine-classic 'cr-through-classic
                                    'cr-slow-classic)
          :mop (cr-kernel-cases 'cr-pair-mop 'cr-itself-mop 'cr-three-mop
                                'cr-trio-mop 'cr-fine-mop 'cr-through-mop
                                'cr-slow-mop)
          :inherited-default (cr-inherited-default-cases)
          :long-way (cr-long-way-cases)
          :classic-switches (cr-classic-switches-cases)
          :mop-switch (cr-mop-switch-cases)))))

(register-test-definition 'circular-reference-test)
