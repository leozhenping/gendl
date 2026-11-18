;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; constrained-arc (geom-base/wire/source/line-and-arc-constraints.lisp)
;;; in each constraint configuration it recognizes.  Until 2026-11-17
;;; only the first could be made at all: finding the configuration read
;;; an unbound variable, and behind that the arcs through three points
;;; and tangent to a line through two points asked their constraint
;;; object for an orientation that it asked them for.  No test made a
;;; constrained-arc, so nothing noticed.
;;;
;;; The test judges for itself and answers :ok or what it got.  When it
;;; was written the seed comparison (equivalent-atoms, replaced on
;;; 2026-11-18) called two numbers under 100 equal when they were within
;;; 11 of each other, which would pass a circle with the wrong center; a
;;; keyword it compared exactly.  Each case is
;;; answerable by hand: the circle through (0 0 0), (1 0 0) and (2 1 0)
;;; is centered at (1/2 3/2 0); the one through (0 0 0), (0 2 0) and
;;; (0 0 2) at (0 1 1), with the x axis as its normal; a circle tangent
;;; to the line y = 0 through (-3 4 0) and (3 4 0) has radius 25/8.  For
;;; the slanted line the center must be one radius from each of the two
;;; points and from the line.

(defun constrained-arc-test-close? (got expected)
  "True when GOT is EXPECTED to within a millionth: two numbers, or two
sequences of numbers of one length (a point or vector against a list)."
  (cond ((and (numberp got) (numberp expected))
         (< (abs (- got expected)) 1d-6))
        ((and (typep got 'sequence) (typep expected 'sequence))
         (and (= (length got) (length expected))
              (every #'constrained-arc-test-close? (coerce got 'list) (coerce expected 'list))))
        (t nil)))

(define-object constrained-arc-test ()

  :computed-slots
  ((line-start (make-point -15 0 0))
   (line-vector (subtract-vectors (make-point 15 1 0) (the line-start)))
   (point-p (make-point -15 5 0))
   (point-q (make-point 15 5 0))

   (regression-test-data
    (flet ((verdict (arc type center radius top)
             ;; :ok, or what the arc answered where :ok was expected
             (let ((got (list (the-object arc constraint-type)
                              (the-object arc center)
                              (the-object arc radius)
                              (the-object arc (face-normal-vector :top)))))
               (if (and (eql (first got) type)
                        (constrained-arc-test-close? (second got) center)
                        (constrained-arc-test-close? (third got) radius)
                        (constrained-arc-test-close? (fourth got) top))
                   :ok
                   (list :wrong got))))
           (refused? (constraints)
             (handler-case
                 (progn (the-object (make-object 'constrained-arc :arc-constraints constraints)
                                    radius)
                        :made)
               (error () :refused))))
      (list
       :tangent-arc-tangent-line-radius
       (verdict (the tangent-arc-and-line) :tangent-arc-tangent-line-radius
                '(-2 6.708204 0) 3 '(0 0 1))

       :through-three-points
       (verdict (the through-three-points) :through-three-points
                '(1/2 3/2 0) (sqrt 5/2) '(0 0 1))
       (verdict (the through-three-points-out-of-plane) :through-three-points
                '(0 1 1) (sqrt 2) '(1 0 0))

       :tangent-to-through-two-points
       (let* ((arc (the tangent-through-two-points))
              (center (the-object arc center))
              (radius (the-object arc radius)))
         (if (and (eql (the-object arc constraint-type) :tangent-to-through-two-points)
                  (constrained-arc-test-close? (3d-distance center (the point-p)) radius)
                  (constrained-arc-test-close? (3d-distance center (the point-q)) radius)
                  (constrained-arc-test-close?
                   (3d-distance center (inter-line-plane (the line-start) (the line-vector)
                                                         center (the line-vector)))
                   radius)
                  (constrained-arc-test-close? (the-object arc (face-normal-vector :top))
                                               '(0 0 1)))
             :ok
             (list :wrong center radius)))
       (verdict (the tangent-through-two-points-parallel) :tangent-to-through-two-points
                '(0 25/8 0) 25/8 '(0 0 1))

       :center-radius-plane-normal
       (verdict (the center-radius-plane-normal) :center-radius-plane-normal
                '(1 2 3) 5 (list (/ (sqrt 3)) (/ (sqrt 3)) (/ (sqrt 3))))

       ;; Recognized and not built yet, and one that is nothing at all:
       ;; both are refused with an error, neither loops.
       :not-yet-supported
       (refused? (list :tangent-to (list :line-geometry
                                         (list :line-point (make-point 0 0 0)
                                               :direction-vector (make-vector 1 0 0)))
                       :center-on (list :line-point (make-point 0 0 0)
                                        :direction-vector (make-vector 0 1 0))
                       :through-point (make-point 0 4 0)
                       :select-side :left))
       (refused? (list :radius 3))))))

  :hidden-objects
  ((tangent-arc-and-line :type 'geom-base::test-constrained-arc)

   (through-three-points
    :type 'constrained-arc
    :arc-constraints (list :through-point (make-point 0 0 0)
                           :through-point (make-point 1 0 0)
                           :through-point (make-point 2 1 0)))

   (through-three-points-out-of-plane
    :type 'constrained-arc
    :arc-constraints (list :through-point (make-point 0 0 0)
                           :through-point (make-point 0 2 0)
                           :through-point (make-point 0 0 2)))

   (slanted-line :type 'line
                 :start (the line-start)
                 :end (make-point 15 1 0))

   (tangent-through-two-points
    :type 'constrained-arc
    :arc-constraints (list :tangent-to (list :line (the slanted-line)
                                             :side-vector (make-vector -1 0 0))
                           :through-point (the point-p)
                           :through-point (the point-q)))

   (level-line :type 'line
               :start (make-point -10 0 0)
               :end (make-point 10 0 0))

   (tangent-through-two-points-parallel
    :type 'constrained-arc
    :arc-constraints (list :tangent-to (list :line (the level-line)
                                             :side-vector (make-vector 0 1 0))
                           :through-point (make-point -3 4 0)
                           :through-point (make-point 3 4 0)))

   (center-radius-plane-normal
    :type 'constrained-arc
    :arc-constraints (list :center (make-point 1 2 3)
                           :radius 5
                           :plane-normal (make-vector 1 1 1)))))


(register-test-definition 'constrained-arc-test)
