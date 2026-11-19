;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; A class's child names are kept with the class (class-child-keywords)
;;; and worked out by whichever thread asks first after a define-object
;;; has cleared the caches.  A thread that was working them out from the
;;; old definition while the class was redefined must not leave its list
;;; as the new class's.  Until 2026-11-18 it could: every instance made
;;; afterwards then listed the old children, until the next define-object
;;; of any class.
;;;
;;; The test is exact and uses no threads: a list planted on the class the
;;; way such a thread leaves it, carrying a generation that has passed, is
;;; not believed.
;;;
;;; class-cache-race-soak is NOT part of the test.  It redefines the class
;;; again and again while other threads make instances and ask for their
;;; children, which is how the fault was first looked for.  It cannot tell
;;; a guarded kernel from an unguarded one: redefining a class while
;;; other threads instantiate it fails in ways of its own, with or without
;;; the guard (2026-11-18: instances that signal on CCL, a dead process on
;;; SBCL and on Allegro CL).  It is kept as the way to reproduce that, by
;;; hand, in a Lisp one can afford to lose.

(define-object class-cache-race-leaf ())

(define-object class-cache-race-bystander ())

(define-object class-cache-race-probe ()
  :objects ((a :type 'class-cache-race-leaf)
            (b :type 'class-cache-race-leaf)))


(defparameter *class-cache-race-definitions*
  '((define-object class-cache-race-probe ()
      :objects ((a :type 'class-cache-race-leaf)
                (b :type 'class-cache-race-leaf)))
    (define-object class-cache-race-probe ()
      :objects ((a :type 'class-cache-race-leaf)
                (b :type 'class-cache-race-leaf)
                (c :type 'class-cache-race-leaf))))
  "The probe with two children and with three: the soak goes from one to
the other.")

(defparameter *class-cache-race-bystander-definition*
  '(define-object class-cache-race-bystander ())
  "Another class, defined just before the probe each round, as the form
before it in a file would be: its define-object empties every class's
caches, so the probe's is being filled again when the probe changes.")

(defvar *class-cache-race-conditions* nil
  "What the filling threads of the last soak signalled, for a look by
hand.  An instance asked while its class is half redefined may signal;
the test data do not count these.")


(defun class-cache-race-installer (definition)
  "A compiled function of no arguments that installs DEFINITION, as
loading its compiled file would."
  (let ((*package* (find-package :gdl-lift-tests)))
    (handler-bind ((warning #'muffle-warning))
      (compile nil `(lambda () ,definition)))))

(defun class-cache-race-child-count ()
  "How many children a new instance of the probe lists, or :signalled."
  (handler-case (length (the-object (make-object 'class-cache-race-probe) children))
    (serious-condition () :signalled)))


(defun class-cache-race-planted ()
  "Keyword.  Plants, as the probe class's kept child names, a list that
carries a generation that has passed, then asks a new instance for its
children: :not-believed when it lists the class's own."
  (let ((installer (class-cache-race-installer (first *class-cache-race-definitions*))))
    (handler-bind ((warning #'muffle-warning)) (funcall installer)))
  (let ((class (find-class 'class-cache-race-probe)))
    (class-cache-race-child-count)
    (setf (gdl::objects-cache class) (cons (list nil) (list :a)))
    (let ((count (class-cache-race-child-count)))
      (if (eql count 2) :not-believed (list :believed count)))))


(defun class-cache-race-soak (&key (fillers 4) (rounds 150))
  "Integer.  NOT called by the test, and able to bring the Lisp down: see
the top of this file.  Redefines the probe ROUNDS times, the bystander
just before it each time, while FILLERS threads make instances of the
probe and ask for their children; after each redefinition, and once more
a moment later, counts a new instance's children.  Answers the number of
counts that were not the definition's, a count that signalled among them."
  (setq *class-cache-race-conditions* nil)
  (let* ((installers (mapcar #'class-cache-race-installer *class-cache-race-definitions*))
         (bystander (class-cache-race-installer *class-cache-race-bystander-definition*))
         (expected (list 2 3))
         (stop (list nil))
         (lock (bt2:make-lock :name "class-cache-race"))
         (stale 0)
         (threads
           (loop repeat fillers
                 collect (bt2:make-thread
                          (lambda ()
                            (loop until (car stop)
                                  do (handler-case
                                         (the-object (make-object 'class-cache-race-probe) children)
                                       (serious-condition (condition)
                                         (bt2:with-lock-held (lock)
                                           (push condition *class-cache-race-conditions*))))))))))
    (unwind-protect
         (dotimes (round rounds)
           (let ((which (mod (1+ round) 2)))
             (handler-bind ((warning #'muffle-warning))
               (funcall bystander)
               (funcall (nth which installers)))
             (flet ((check ()
                      (unless (eql (class-cache-race-child-count) (nth which expected))
                        (incf stale))))
               (check)
               (sleep 0.01)
               (check))))
      (setf (car stop) t)
      (mapc #'bt2:join-thread threads))
    stale))


(define-object class-cache-race ()
  :computed-slots
  ((regression-test-data
    (list :planted (class-cache-race-planted)))))

(register-test-definition 'class-cache-race)
