;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; Surf's NURBS curves on the Batten geometry kernel (batten-kernel/),
;; against answers known in closed form.
;;
;; Every object here is given the Batten kernel as its geometry-kernel,
;; so these test Batten whatever the image's global kernel is (SMLib in
;; GDL).  The results are T or NIL per check, as in hidden-line.lisp,
;; because the suite's own comparison is loose for numbers.  Batten
;; reproduces NLib bit for bit and the answers here come out within a few
;; units in the last place, so the tolerance is tight: 1e-9.
;;
;; Batten carries NLib's curves and surfaces only.  Breps, planar and
;; spherical surfaces, projections (dropped-point) and intersections
;; belong to the SMLib kernel and are not tested here.
;;

(defun bk-close? (expected measured &optional (tolerance 1d-9))
  (< (abs (- measured expected)) (* tolerance (max (abs expected) 1))))

(defun bk-point-close? (expected measured &optional (tolerance 1d-9))
  (< (3d-distance expected measured) tolerance))

(defun bk-parameters (curve n)
  "N+1 parameters spread evenly over CURVE's whole range."
  (let ((u-min (the-object curve u-min)) (u-max (the-object curve u-max)))
    (loop for i from 0 to n collect (+ u-min (* (- u-max u-min) (/ i n))))))

(defun bk-every-point? (predicate curve &optional (n 32))
  "Does PREDICATE hold for CURVE's point at each of N+1 parameters?"
  (every #'(lambda (u) (funcall predicate (the-object curve (point u))))
         (bk-parameters curve n)))

(defun bk-piece-count (curve)
  "How many pieces CURVE splits into at its breaks in continuity."
  (length (decomposed-curves (the-object curve geometry-kernel) (the-object curve native-curve))))


(define-object batten-curves (base-object)

  :input-slots
  ((kernel *batten-geometry-kernel*))

  :computed-slots
  ((regression-test-data
    (list
     ;; A cubic Bezier: it passes through its end control points, its
     ;; midpoint is (P0 + 3 P1 + 3 P2 + P3) / 8, and it leaves P0 along
     ;; P1 - P0.
     (list :bezier-ends
           (and (bk-point-close? (make-point 0 0 0) (the bezier (point (the bezier u-min))))
                (bk-point-close? (make-point 3 1 0) (the bezier (point (the bezier u-max))))))
     (list :bezier-midpoint
           (bk-point-close? (make-point 1.5 0.5 0) (the bezier (point 0.5))))
     (list :bezier-start-tangent
           (bk-point-close? (unitize-vector (make-vector 1 1 0)) (the bezier (tangent (the bezier u-min)))))
     ;; The rational quadratic quarter circle (weights 1, sqrt(2)/2, 1) is
     ;; the unit circle exactly, and its b-spline data come back as given.
     (list :rational-quarter-circle-on-circle
           (and (the quarter-circle rational?)
                (bk-every-point? #'(lambda (p) (bk-close? 1 (3d-distance (make-point 0 0 0) p)))
                                 (the quarter-circle))))
     (list :rational-quarter-circle-data
           (multiple-value-bind (points weights knots degree) (the quarter-circle b-spline-data)
             (and (every #'bk-point-close? (the quarter-circle-points) points)
                  (every #'bk-close? (list 1 (/ (sqrt 2d0) 2) 1) weights)
                  (every #'bk-close? '(0 0 0 1 1 1) knots)
                  (eql degree 2))))
     ;; A 3-4-5 line.
     (list :line-length (bk-close? 5 (the line total-length)))
     (list :line-midpoint
           (bk-point-close? (make-point 1.5 2 0)
                            (the line (point (/ (+ (the line u-min) (the line u-max)) 2)))))
     ;; A quarter arc of radius 2: on its circle, length pi, curvature 1/2,
     ;; and half way along its length at 45 degrees.
     (list :arc-on-circle
           (bk-every-point? #'(lambda (p) (bk-close? 2 (3d-distance (make-point 0 0 0) p))) (the arc)))
     (list :arc-length (bk-close? pi (the arc total-length)))
     (list :arc-curvature
           (every #'(lambda (u) (bk-close? 0.5 (the arc (curvature u)))) (bk-parameters (the arc) 8)))
     (list :arc-half-length-point
           (bk-point-close? (make-point (sqrt 2d0) (sqrt 2d0) 0) (the arc (point-at-arc-length 0.5))))
     ;; A whole circle of radius 3.
     (list :circle-length (bk-close? (* 6 pi) (the circle total-length)))
     ;; An ellipse with semi-axes 3 and 2: x^2/9 + y^2/4 = 1 all round.
     (list :ellipse-on-ellipse
           (bk-every-point? #'(lambda (p) (bk-close? 1 (+ (/ (expt (get-x p) 2) 9) (/ (expt (get-y p) 2) 4))))
                            (the ellipse)))
     ;; A quadratic with a double knot at 1/2 interpolates the control
     ;; point there and breaks in two at it; with a single knot it is C1
     ;; and stays whole.
     (list :double-knot-point
           (bk-point-close? (make-point 2 0 0) (the double-knot (point 0.5))))
     (list :double-knot-two-pieces (eql 2 (bk-piece-count (the double-knot))))
     (list :single-knot-one-piece (eql 1 (bk-piece-count (the single-knot))))))

   (quarter-circle-points (list (make-point 1 0 0) (make-point 1 1 0) (make-point 0 1 0))))

  :hidden-objects
  ((bezier :type 'b-spline-curve :geometry-kernel (the kernel) :degree 3
           :control-points (list (make-point 0 0 0) (make-point 1 1 0) (make-point 2 0 0) (make-point 3 1 0)))
   (quarter-circle :type 'b-spline-curve :geometry-kernel (the kernel) :degree 2
                   :control-points (the quarter-circle-points)
                   :weights (list 1 (/ (sqrt 2d0) 2) 1)
                   :knot-vector (list 0 0 0 1 1 1))
   (line :type 'linear-curve :geometry-kernel (the kernel)
         :start (make-point 0 0 0) :end (make-point 3 4 0))
   (arc :type 'arc-curve :geometry-kernel (the kernel) :radius 2 :start-angle 0 :end-angle (/ pi 2))
   (circle :type 'arc-curve :geometry-kernel (the kernel) :radius 3 :start-angle 0 :end-angle (* 2 pi))
   (ellipse :type 'elliptical-curve :geometry-kernel (the kernel)
            :major-axis-length 6 :minor-axis-length 4 :start-angle 0 :end-angle (* 2 pi))
   (double-knot :type 'b-spline-curve :geometry-kernel (the kernel) :degree 2
                :control-points (list (make-point 0 0 0) (make-point 1 2 0) (make-point 2 0 0)
                                      (make-point 3 2 0) (make-point 4 0 0))
                :knot-vector (list 0 0 0 1/2 1/2 1 1 1))
   (single-knot :type 'b-spline-curve :geometry-kernel (the kernel) :degree 2
                :control-points (list (make-point 0 0 0) (make-point 1 2 0) (make-point 3 2 0) (make-point 4 0 0))
                :knot-vector (list 0 0 0 1/2 1 1 1))))

(register-test-definition 'batten-curves)


(define-object batten-fitted-curve (base-object)

  :input-slots
  ((kernel *batten-geometry-kernel*)
   ;; nine points up a helix of radius 5 and pitch 8
   (data (loop for i from 0 below 9
               collect (let ((angle (* i (/ pi 8))))
                         (make-point (* 5 (cos angle)) (* 5 (sin angle)) (* 0.5 i))))))

  :computed-slots
  ((chord-length-parameters
    (let ((total 0) (sums (list 0)))
      (loop for (p q) on (the data) while q
            do (incf total (3d-distance p q)) (push total sums))
      (mapcar #'(lambda (sum) (/ sum total)) (nreverse sums))))

   (regression-test-data
    (list
     ;; The interpolant (the default) has degree 3 on [0, 1] and passes
     ;; through every data point at its chord-length parameter.
     (list :fit-degree-and-range
           (and (eql 3 (the fit degree))
                (bk-close? 0 (the fit u-min)) (bk-close? 1 (the fit u-max))))
     (list :fit-through-points
           (every #'(lambda (u p) (bk-point-close? p (the fit (point u))))
                  (the chord-length-parameters) (the data)))
     ;; Between data points it stays near the helix: within 1% of the radius.
     (list :fit-near-helix
           (every #'(lambda (u)
                      (let ((p (the fit (point u))))
                        (bk-close? 5 (sqrt (+ (expt (get-x p) 2) (expt (get-y p) 2))) 0.01)))
                  (bk-parameters (the fit) 64))))))

  :hidden-objects
  ((fit :type 'fitted-curve :geometry-kernel (the kernel) :points (the data))))

(register-test-definition 'batten-fitted-curve)
