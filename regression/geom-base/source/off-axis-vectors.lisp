;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; Vector arithmetic off the global axes (geom-base/prereqs/source/
;;; utilities.lisp): unitize-vector, alignment, translate-along-vector and
;;; angle-between-vectors on vectors that are nearly unit, nearly square,
;;; or a very small angle apart.  Until 2026-11-18 unitize-vector returned
;;; any vector between 0.999 and 1.001 long as it was, and
;;; angle-between-vectors answered 0 for any angle under 0.001 radian;
;;; *unit-length-epsilon* (1e-12) and *angle-epsilon* (1e-7) replaced
;;; *zero-epsilon* there.  The rest of the suite works on the global axes
;;; and could not see the difference.  Bound to *zero-epsilon*, the two
;;; variables bring the old answers back, and every case below but the
;;; second then answers what it got instead of :ok.
;;;
;;; The test judges for itself and answers :ok or what it got, as
;;; constrained-arc.lisp does.  It was written while the seed comparison
;;; called two numbers under 100 equal when they were within 11 of each
;;; other, which would have passed every one of these; a keyword was
;;; compared exactly then and is now.  Each case is answerable by hand.

(defun off-axis-close? (got expected &optional (tolerance 1d-9))
  (< (abs (- got expected)) tolerance))

(defun off-axis-rows (matrix)
  (loop for i below 3
        collect (make-vector (aref matrix i 0) (aref matrix i 1) (aref matrix i 2))))

(defun off-axis-orthonormal? (matrix)
  "True when the rows of MATRIX are unit length, square to each other and
right-handed, to 1e-12."
  (destructuring-bind (r0 r1 r2) (off-axis-rows matrix)
    (and (every #'(lambda (row) (off-axis-close? (length-vector row) 1d0 1d-12))
                (list r0 r1 r2))
         (off-axis-close? (dot-vectors r0 r1) 0d0 1d-12)
         (off-axis-close? (dot-vectors r1 r2) 0d0 1d-12)
         (off-axis-close? (dot-vectors r0 r2) 0d0 1d-12)
         (off-axis-close? (dot-vectors (cross-vectors r0 r1) r2) 1d0 1d-12))))

(defun off-axis-radians (degrees) (* (float pi 1d0) (/ degrees 180d0)))

(define-object off-axis-vectors-test ()

  :computed-slots
  (;; (1 0 0.03) is 1.00045 long: within the old 0.001 of unit
   (near-unit (make-vector 1d0 0d0 0.03d0))
   ;; (1 0 0) and a vector 88 degrees from it: the orthogonal component of
   ;; the second is sin(88) = 0.99939 long
   (square-ish (make-vector (cos (off-axis-radians 88)) (sin (off-axis-radians 88)) 0d0))
   ;; a direction tilted 2 degrees off the horizontal, for the one-vector
   ;; form of alignment, whose second vector is then the global :top
   (tilted (make-vector (cos (off-axis-radians 2)) 0d0 (sin (off-axis-radians 2))))
   (tiny-angle 1d-4)

   (regression-test-data
    (let* ((unit (unitize-vector (the near-unit)))
           (two-vector (alignment :right (make-vector 1d0 0d0 0d0) :rear (the square-ish)))
           (one-vector (alignment :rear (the tilted)))
           (moved (translate-along-vector (make-point 0d0 0d0 0d0) (the near-unit) 100d0))
           (small (angle-between-vectors (make-vector 1d0 0d0 0d0)
                                         (make-vector (cos (the tiny-angle)) (sin (the tiny-angle)) 0d0)))
           (small-d (angle-between-vectors-d (make-vector 1d0 0d0 0d0)
                                             (make-vector (cos (the tiny-angle)) (sin (the tiny-angle)) 0d0)))
           ;; two vectors 1.0009 long and 3 degrees apart
           (long-3 (angle-between-vectors-d
                    (scalar*vector 1.0009d0 (make-vector 1d0 0d0 0d0))
                    (scalar*vector 1.0009d0 (make-vector (cos (off-axis-radians 3))
                                                         (sin (off-axis-radians 3)) 0d0)))))
      (list
       :unitize-near-unit
       (if (and (off-axis-close? (length-vector unit) 1d0 1d-12)
                (off-axis-close? (/ (get-z unit) (get-x unit)) 0.03d0 1d-12))
           :ok
           (list :wrong (length-vector unit)))

       ;; a vector already unit comes back as the same object
       :unitize-idempotent
       (if (eq (unitize-vector unit) unit) :ok (list :wrong :copied))

       :alignment-two-vectors-88-degrees
       (if (off-axis-orthonormal? two-vector)
           :ok
           (list :wrong (mapcar #'length-vector (off-axis-rows two-vector))))

       :alignment-one-vector-2-degrees
       (if (off-axis-orthonormal? one-vector)
           :ok
           (list :wrong (mapcar #'length-vector (off-axis-rows one-vector))))

       :translate-along-near-unit
       (if (off-axis-close? (3d-distance moved (make-point 0d0 0d0 0d0)) 100d0)
           :ok
           (list :wrong (3d-distance moved (make-point 0d0 0d0 0d0))))

       :angle-under-a-milliradian
       (if (and (off-axis-close? small (the tiny-angle))
                (off-axis-close? small-d (* (the tiny-angle) (/ 180d0 (float pi 1d0)))))
           :ok
           (list :wrong small small-d))

       :angle-of-long-vectors
       (if (off-axis-close? long-3 3d0) :ok (list :wrong long-3)))))))


(register-test-definition 'off-axis-vectors-test)
