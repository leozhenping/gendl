;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; set-slot!, restore-slot-default! and update! called from inside a
;;; cached computation are counted in gdl:*sets-inside-computations* and
;;; handed to gdl:*set-inside-computation-hook*, whether or not the caller
;;; declined the warning (2026-11-19).  A cached computation is the body
;;; of a computed slot, a child's input, a cached function, or a plain
;;; function one of those calls; a function called from outside any
;;; computation is not one, and nothing is counted for it.  The warning,
;;; gdl:set-inside-computation-warning, comes by default the first time
;;; each distinct case is counted.

(define-object set-inside-computation-probe ()
  :input-slots ((a 1) (b 2 :settable) (c 3 :settable))
  :computed-slots
  (;; Sets B while it is itself being computed, declining the warning.
   (sets-quietly (progn (the (set-slot! :b 20 :warn-on-non-toplevel? nil))
                        (the a)))
   ;; Sets C through a plain function, warning allowed.
   (sets-through-function (progn (the (bash-c! 30)) (the a)))
   (restores (progn (the (restore-slot-default! :b)) (the a)))
   (updates (progn (the kid update!) (the a))))
  :objects
  ((kid :type 'set-inside-computation-kid))
  :functions
  ((bash-c! (value) (the (set-slot! :c value)))))

(define-object set-inside-computation-kid ()
  :computed-slots ((x 1)))


(defun set-inside-computation-count (operation slot computing-slot)
  "How often OPERATION on the probe's SLOT, or on the kid when SLOT is
:kid, was counted from inside the computation of the probe's
COMPUTING-SLOT."
  (or (cdr (assoc (list operation
                        (if (eq slot :kid)
                            'set-inside-computation-kid
                            'set-inside-computation-probe)
                        (if (eq slot :kid) nil slot)
                        'set-inside-computation-probe
                        computing-slot)
                  (gdl:sets-inside-computations)
                  :test #'equal))
      0))

(defun set-inside-computation-cases ()
  "Plist of what was counted, warned of and handed to the hook."
  ;; The suite works a test's data out in a computed slot, so this very
  ;; function runs inside a cached computation.  *notify-cons* is bound to
  ;; NIL here to stand for a caller outside any computation (a request
  ;; handler, the REPL); the probe's own computed slots bind it again
  ;; while they run.  The counts go to a table of the test's own, so the
  ;; image's table keeps what the rest of the suite put in it.
  (let ((probe (make-object 'set-inside-computation-probe))
        (warnings nil)
        (hooked nil)
        (gdl::*notify-cons* nil)
        (gdl:*sets-inside-computations* (make-hash-table :test #'equal)))
    (let ((gdl:*set-inside-computation-warnings* :first)
          (gdl:*set-inside-computation-hook*
            #'(lambda (operation object slot computing-object computing-slot)
                (declare (ignore object computing-object))
                (push (list operation slot computing-slot) hooked))))
      (handler-bind ((gdl:set-inside-computation-warning
                       #'(lambda (warning)
                           (push (list (gdl:set-inside-computation-operation warning)
                                       (gdl:set-inside-computation-slot warning)
                                       (gdl:set-inside-computation-computing-slot warning))
                                 warnings)
                           (muffle-warning warning))))
        ;; From outside any computation: nothing is counted.
        (the-object probe (set-slot! :b 5))
        (the-object probe (restore-slot-default! :b))
        (the-object probe kid update!)
        (the-object probe (bash-c! 7))
        (let ((outside (length (gdl:sets-inside-computations))))
          ;; From inside one.
          (the-object probe sets-quietly)
          (the-object probe sets-through-function)
          (the-object probe restores)
          (the-object probe updates)
          ;; A second time round: counted again, not warned of again.
          (the-object probe (set-slot! :a 2))
          (the-object probe sets-quietly)
          (the-object probe sets-through-function)
          (list :counted-from-outside outside
                :set-declining-the-warning (set-inside-computation-count :set-slot! :b :sets-quietly)
                :set-through-a-function (set-inside-computation-count :set-slot! :c :sets-through-function)
                :restore (set-inside-computation-count :restore-slot-default! :b :restores)
                :update (set-inside-computation-count :update! :kid :updates)
                :warned-of (sort (mapcar #'(lambda (w) (format nil "~(~a ~a ~a~)" (first w) (second w) (third w)))
                                         warnings)
                                 #'string<)
                :handed-to-the-hook (length hooked)
                :values-after (list (the-object probe b) (the-object probe c))))))))


(define-object set-inside-computation ()
  :computed-slots
  ((regression-test-data (set-inside-computation-cases))))

(register-test-definition 'set-inside-computation)
