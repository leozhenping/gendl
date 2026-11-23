;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; A thread that has claimed a slot and computes it may lose its claim
;;; while it computes: a set of something the slot read invalidates it,
;;; and another thread computes and publishes the slot again.  When the
;;; first thread finishes, its publish fails and it goes round again.
;;; Until 2026-11-20 it wrote the slot's notify log BEFORE the
;;; compare-and-swap that told it the claim was gone, so it replaced the
;;; log of the value the other thread had published, and the dependants
;;; recorded there were never invalidated again.  Under contention this
;;; was common: a sum and a report read from it by twelve threads during
;;; 300 sets ended with the report stale in every run on SBCL.
;;;
;;; The test is deterministic, two threads and two flags.  Thread R
;;; computes X and stops inside the computation.  The test sets STATE
;;; (R's claim is stolen), demands D (which recomputes X and records D on
;;; X's log), then lets R finish.  D's entry must still be on X's log,
;;; and after another set of STATE, D must be recomputed.  The control
;;; lets R finish before anyone recomputes X.  Every wait is bounded, so
;;; a kernel that hangs here answers :timed-out instead, and no thread is
;;; left behind.
;;;
;;; Every wait is on one condition variable, with a time limit.  Until
;;; 2026-11-23 the test waited on semaphores with a time limit and polled
;;; for its threads' ends with short sleeps.  On non-SMP Allegro CL a
;;; thread that sleeps a hundredth of a second in a loop keeps the others
;;; from running at all (one such thread, and the listener's own one-second
;;; sleep never came back), so the test timed out there with nothing wrong
;;; in the kernel.

(defvar *publish-claim-gate* nil
  "In thread R only: the gate whose flags stop R inside X once.")

(defstruct (publish-claim-gate (:constructor make-publish-claim-gate ()))
  (lock (bt2:make-lock))
  (changed (bt2:make-condition-variable))
  (flags nil)
  (blocked? nil))

(defparameter *publish-claim-timeout* 10
  "Seconds.  The bound on every wait in the test.")

(defun publish-claim-raise (gate flag)
  "Raises FLAG of GATE (:entered, :release, :r-done, :driver-done) and
wakes whoever waits on it."
  (bt2:with-lock-held ((publish-claim-gate-lock gate))
    (pushnew flag (publish-claim-gate-flags gate))
    (bt2:condition-broadcast (publish-claim-gate-changed gate))))

(defun publish-claim-await (gate flag seconds)
  "True when FLAG of GATE is raised within SECONDS."
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second))))
    (bt2:with-lock-held ((publish-claim-gate-lock gate))
      (loop
        (when (member flag (publish-claim-gate-flags gate)) (return t))
        (let ((left (/ (- deadline (get-internal-real-time))
                       internal-time-units-per-second)))
          (when (<= left 0) (return nil))
          (bt2:condition-wait (publish-claim-gate-changed gate)
                              (publish-claim-gate-lock gate)
                              :timeout left))))))

(define-object publish-claim-probe ()
  :input-slots ((state 1))
  :computed-slots
  ((x (let ((s (the state))
            (gate *publish-claim-gate*))
        ;; Only R's first computation stops: in the control R's stolen
        ;; claim sends it round again and it recomputes X itself.
        (when (and gate (not (publish-claim-gate-blocked? gate)))
          (setf (publish-claim-gate-blocked? gate) t)
          (publish-claim-raise gate :entered)
          (publish-claim-await gate :release *publish-claim-timeout*))
        (* 10 s)))
   (d (+ 1 (the x)))))

(defun publish-claim-log-has-d? (probe)
  "Whether X's notify log holds an entry for PROBE's D."
  (let ((log (second (slot-value probe 'gdl-acc::x))))
    (and (listp log)
         (some #'(lambda (entry)
                   (and (consp entry) (eq (car entry) probe)
                        (consp (cdr entry))
                        (string-equal (symbol-name (cadr entry)) "D")))
               log)
         t)))

(defun publish-claim-run (control?)
  "Plist (:d D :log-kept KEPT), or :timed-out.  The probe (CONTROL? nil)
lets R finish after D has recomputed X; the control before."
  (let* ((probe (make-object 'publish-claim-probe))
         (gate (make-publish-claim-gate))
         (r (bt2:make-thread
             #'(lambda ()
                 (unwind-protect
                      (let ((*publish-claim-gate* gate))
                        (ignore-errors (the-object probe x)))
                   (publish-claim-raise gate :r-done)))
             :name "publish-claim-r"))
         (result :timed-out)
         (driver
           (bt2:make-thread
            #'(lambda ()
                (unwind-protect
                     (when (publish-claim-await gate :entered *publish-claim-timeout*)
                       ;; R is inside X, having read state 1.
                       (the-object probe (set-slot! :state 2))
                       (let ((kept nil))
                         (flet ((recompute () (the-object probe d))
                                (finish-r ()
                                  (publish-claim-raise gate :release)
                                  (publish-claim-await gate :r-done *publish-claim-timeout*)
                                  (setq kept (publish-claim-log-has-d? probe))))
                           (if control?
                               (progn (finish-r) (recompute) (setq kept (publish-claim-log-has-d? probe)))
                               (progn (recompute) (finish-r))))
                         (the-object probe (set-slot! :state 3))
                         (setq result (list :d (the-object probe d) :log-kept kept))))
                  (publish-claim-raise gate :driver-done)))
            :name "publish-claim-driver")))
    (unless (publish-claim-await gate :driver-done (* 3 *publish-claim-timeout*))
      (setq result :timed-out))
    ;; Leave no thread behind: R's and the driver's waits are bounded, so
    ;; both end; one that has not ended by now is destroyed.
    (publish-claim-raise gate :release)
    (loop for (thread flag) in (list (list r :r-done) (list driver :driver-done))
          do (unless (publish-claim-await gate flag *publish-claim-timeout*)
               (ignore-errors (bt2:destroy-thread thread))))
    result))

(defun publish-claim-cases ()
  "Plist: the probe's D after the last set (31 is right), whether D's entry
survived R's finish on X's log, and the control's D."
  (let ((probe (publish-claim-run nil))
        (control (publish-claim-run t)))
    (list :probe (if (listp probe) (getf probe :d) probe)
          :log-kept (if (listp probe) (getf probe :log-kept) probe)
          :control (if (listp control) (getf control :d) control))))

(define-object publish-claim ()
  :computed-slots
  ((regression-test-data (publish-claim-cases))))

(register-test-definition 'publish-claim)
