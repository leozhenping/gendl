;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; transformed-curve and transformed-surface on rational geometry.
;;
;; A NURBS curve or surface is moved by moving its control points and
;; keeping its weights.  b-spline-data hands the control points back as
;; plain 3D points (not multiplied by their weights) and the
;; control-points inputs of b-spline-curve and b-spline-surface take them
;; that way, on the Batten kernel and on the SMLib kernel alike; the
;; first two cases of each kernel hold that.  Until 2026-12-04
;; transformed-curve and transformed-surface divided a rational object's
;; control points by their weights before the move and multiplied them
;; again after it, so a control point of weight w was translated by w
;; times the translation: a quarter circle moved 5 up had its midpoint at
;; z = 4.39.
;;
;; The curve is the exact quarter circle of radius 1 (weights 1,
;; sqrt(2)/2, 1) and the surface the quarter cylinder standing on it.
;; Each is translated, turned about a point off the origin, turned and
;; moved, and scaled about a point off the origin; the transformed object
;; is held, at a spread of parameters, to the same transformation of the
;; original's point at that parameter, to 1e-9.  The non-rational cases
;; hold that a cubic and a bilinear patch still come out with exactly the
;; control points the transformation gives.
;;
;; The Batten cases are computed in every process.  The SMLib cases
;; follow smlib-solids-test: a process without that kernel answers :ok
;; for them unasked, and one meant to have it and lacking it
;; :kernel-missing.
;;

(defparameter *tr-cases*
  '(:control-points-in-as-given :control-points-out-as-given
    :curve-translated :curve-turned-about-point :curve-turned-and-moved :curve-scaled-about-point
    :curve-weights-kept
    :surface-translated :surface-turned-about-point :surface-turned-and-moved :surface-scaled-about-point
    :surface-weights-kept
    :non-rational-curve-control-points :non-rational-surface-control-points))

(defparameter *tr-weight* (/ (sqrt 2d0) 2))

(defparameter *tr-pivot* (make-point 3 -2 1))

(defun tr-turn ()
  "An orientation turned 37 degrees about z."
  (alignment :right (rotate-vector-d (make-vector 1 0 0) 37 (make-vector 0 0 1))
             :top (make-vector 0 0 1)))

(defun tr-transformations ()
  "Plist of the inputs given to transformed-curve and transformed-surface."
  (list :translated (list :from-location (make-point 0 0 0) :to-location (make-point 0 0 5))
        :turned-about-point (list :from-location *tr-pivot* :to-location *tr-pivot*
                                  :to-orientation (tr-turn))
        :turned-and-moved (list :from-location *tr-pivot* :to-location (make-point -1 4 2)
                                :to-orientation (tr-turn))
        :scaled-about-point (list :from-location *tr-pivot* :to-location *tr-pivot* :scale 2.5)))

(defun tr-quarter-circle (kernel)
  (make-object 'b-spline-curve :geometry-kernel kernel :degree 2
               :control-points (list (make-point 1 0 0) (make-point 1 1 0) (make-point 0 1 0))
               :weights (list 1 *tr-weight* 1)
               :knot-vector (list 0 0 0 1 1 1)))

(defun tr-quarter-cylinder (kernel)
  (make-object 'b-spline-surface :geometry-kernel kernel :u-degree 2 :v-degree 1
               :control-points (list (list (make-point 1 0 0) (make-point 1 1 0) (make-point 0 1 0))
                                     (list (make-point 1 0 2) (make-point 1 1 2) (make-point 0 1 2)))
               :weights (list (list 1 *tr-weight* 1) (list 1 *tr-weight* 1))
               :u-knot-vector (list 0 0 0 1 1 1) :v-knot-vector (list 0 0 1 1)))

(defun tr-cubic (kernel)
  (make-object 'b-spline-curve :geometry-kernel kernel :degree 3
               :control-points (list (make-point 0.1 0.2 0.3) (make-point 1.7 1.1 0.9)
                                     (make-point 2.3 -0.4 1.3) (make-point 3.1 1.9 -0.7))))

(defun tr-bilinear (kernel)
  (make-object 'b-spline-surface :geometry-kernel kernel :u-degree 1 :v-degree 1
               :control-points (list (list (make-point 0.1 0.2 0.3) (make-point 4.3 0.1 1.1))
                                     (list (make-point 0.4 3.9 -0.2) (make-point 4.1 4.2 0.7)))))

(defun tr-mover (inputs)
  "A function taking a point to where the transformation given by INPUTS
puts it, worked out from two coordinate systems and not from surf."
  (let ((from (make-object 'base-object :center (getf inputs :from-location)))
        (to (make-object 'base-object :center (getf inputs :to-location)
                         :orientation (getf inputs :to-orientation)))
        (scale (getf inputs :scale 1)))
    #'(lambda (point)
        (the-object to (local-to-global
                        (scalar*vector scale (the-object from (global-to-local point))))))))

(defun tr-transformed-curve (kernel curve inputs)
  (apply #'make-object 'transformed-curve :geometry-kernel kernel :curve-in curve
         :from-orientation nil inputs))

(defun tr-transformed-surface (kernel surface inputs)
  (apply #'make-object 'transformed-surface :geometry-kernel kernel :surface-in surface
         :from-orientation nil inputs))

(defun tr-curve-follows (kernel curve inputs)
  ":ok when CURVE transformed is CURVE's points transformed, else the
greatest distance between the two."
  (handler-case
      (let* ((moved (tr-transformed-curve kernel curve inputs))
             (mover (tr-mover inputs))
             (worst (loop for i from 0 to 16 for u = (/ i 16d0)
                          maximize (3d-distance (funcall mover (the-object curve (point u)))
                                                (the-object moved (point u))))))
        (if (< worst 1d-9) :ok (list :off-by worst)))
    (error (condition) (format nil "~a" condition))))

(defun tr-surface-follows (kernel surface inputs)
  (handler-case
      (let* ((moved (tr-transformed-surface kernel surface inputs))
             (mover (tr-mover inputs))
             (worst (loop for i from 0 to 8 for u = (/ i 8d0)
                          maximize (loop for j from 0 to 8 for v = (/ j 8d0)
                                         maximize (3d-distance
                                                   (funcall mover (the-object surface (point u v)))
                                                   (the-object moved (point u v)))))))
        (if (< worst 1d-9) :ok (list :off-by worst)))
    (error (condition) (format nil "~a" condition))))

(defun tr-points-close? (expected got)
  (and (= (length expected) (length got))
       (every #'(lambda (a b) (< (3d-distance a b) 1d-12)) expected got)))

(defun tr-checks (kernel)
  (let* ((inputs (tr-transformations))
         (arc (tr-quarter-circle kernel))
         (cylinder (tr-quarter-cylinder kernel))
         (cubic (tr-cubic kernel))
         (bilinear (tr-bilinear kernel))
         (both (getf inputs :turned-and-moved))
         (mover (tr-mover both)))
    (flet ((ok (value) (if value :ok (list :got value)))
           (weights-close? (expected got)
             (and (= (length expected) (length got))
                  (every #'(lambda (a b) (< (abs (- a b)) 1d-12)) expected got))))
      (list
       ;; Given plain 3D control points, the curve is the unit circle: its
       ;; midpoint is at 45 degrees, radius 1.
       :control-points-in-as-given
       (ok (< (3d-distance (make-point *tr-weight* *tr-weight* 0) (the-object arc (point 0.5))) 1d-12))
       ;; ... and they are handed back the same way.
       :control-points-out-as-given
       (ok (and (tr-points-close? (list (make-point 1 0 0) (make-point 1 1 0) (make-point 0 1 0))
                                  (the-object arc b-spline-data))
                (tr-points-close? (list (make-point 1 0 0) (make-point 1 1 0) (make-point 0 1 0)
                                        (make-point 1 0 2) (make-point 1 1 2) (make-point 0 1 2))
                                  (apply #'append (the-object cylinder b-spline-data)))))
       :curve-translated (tr-curve-follows kernel arc (getf inputs :translated))
       :curve-turned-about-point (tr-curve-follows kernel arc (getf inputs :turned-about-point))
       :curve-turned-and-moved (tr-curve-follows kernel arc both)
       :curve-scaled-about-point (tr-curve-follows kernel arc (getf inputs :scaled-about-point))
       :curve-weights-kept
       (ok (weights-close? (list 1 *tr-weight* 1)
                           (the-object (tr-transformed-curve kernel arc both) weights)))
       :surface-translated (tr-surface-follows kernel cylinder (getf inputs :translated))
       :surface-turned-about-point (tr-surface-follows kernel cylinder (getf inputs :turned-about-point))
       :surface-turned-and-moved (tr-surface-follows kernel cylinder both)
       :surface-scaled-about-point (tr-surface-follows kernel cylinder (getf inputs :scaled-about-point))
       :surface-weights-kept
       (ok (weights-close? (list 1 *tr-weight* 1 1 *tr-weight* 1)
                           (apply #'append
                                  (the-object (tr-transformed-surface kernel cylinder both) weights))))
       :non-rational-curve-control-points
       (ok (tr-points-close? (mapcar mover (the-object cubic b-spline-data))
                             (the-object (tr-transformed-curve kernel cubic both) b-spline-data)))
       :non-rational-surface-control-points
       (ok (tr-points-close? (mapcar mover (apply #'append (the-object bilinear b-spline-data)))
                             (apply #'append
                                    (the-object (tr-transformed-surface kernel bilinear both)
                                                b-spline-data))))))))

(defun tr-checked (kernel)
  "tr-checks of KERNEL, or what went wrong, as a plist over *tr-cases*."
  (let ((checks (handler-case (tr-checks kernel)
                  (error (condition) (format nil "~a" condition)))))
    (cond ((stringp checks) (loop for key in *tr-cases* append (list key checks)))
          ((equal (plist-keys checks) *tr-cases*) checks)
          (t (list :cases-out-of-step (plist-keys checks))))))

(define-object transformed-rational-test (base-object)

  :computed-slots
  ((regression-test-data
    (list :batten (tr-checked *batten-geometry-kernel*)
          :smlib (cond ((wk-kernel) (tr-checked (wk-kernel)))
                       (t (let ((answer (if (wk-kernel-expected?) :kernel-missing :ok)))
                            (loop for key in *tr-cases* append (list key answer)))))))))

(register-test-definition 'transformed-rational-test)
