;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

;;
;; Which way a projection runs.  The kernel finds a projection as the
;; curve where the surface meets the sheet swept from curve-in along the
;; projection vector, and hands each piece out in whichever direction that
;; intersection was walked: with the SMLib kernel, against curve-in.  The
;; functions below turn each piece to run with curve-in and put the pieces
;; in curve-in's order, by looking along the projection vector: seen that
;; way a piece lies on curve-in.
;;

(defparameter *projected-curve-samples* 200
  "Integer. How many spans of curve-in a projected piece's middle is looked for among.")

(defun across-projection (vector direction)
  "VECTOR less its part along DIRECTION, a unit vector."
  (subtract-vectors vector (scalar*vector (dot-vectors vector direction) direction)))

(defun reversed-uv-curve (kernel control-points weights knots degree)
  "A native curve tracing the points of the curve with this data from its end to its start, over the same parameter range."
  (let ((low (first knots)) (high (first (last knots))))
    (make-b-spline-curve kernel (reverse control-points) (reverse weights) degree
                         (mapcar #'(lambda (knot) (- (+ low high) knot)) (reverse knots)))))

(defun projected-piece-place (kernel piece curve-in surface direction)
  "Two values for PIECE, a native uv curve on SURFACE that is part of the
projection of CURVE-IN along DIRECTION (a unit vector): the parameter of
CURVE-IN its middle lies under, to the nearest sample, and whether it
runs with CURVE-IN there."
  (let* ((uv (make-object 'curve :geometry-kernel kernel :native-curve piece))
         (u1 (the-object uv u1)) (u2 (the-object uv u2))
         (span (- u2 u1)))
    (flet ((on-surface (fraction)
             (let ((point (the-object uv (point (+ u1 (* fraction span))))))
               (the-object surface (point (get-x point) (get-y point))))))
      (let* ((middle (on-surface 1/2))
             (along (across-projection (subtract-vectors (on-surface 51/100) (on-surface 49/100)) direction))
             (c1 (the-object curve-in u1)) (c2 (the-object curve-in u2))
             (nearest c1) (nearest-distance nil))
        (dotimes (n (1+ *projected-curve-samples*))
          (let* ((parameter (+ c1 (* (/ n *projected-curve-samples*) (- c2 c1))))
                 (distance (length-vector
                            (across-projection (subtract-vectors (the-object curve-in (point parameter)) middle)
                                               direction))))
            (when (or (null nearest-distance) (< distance nearest-distance))
              (setq nearest parameter nearest-distance distance))))
        (values nearest
                (not (minusp (dot-vectors along
                                          (across-projection (the-object curve-in (tangent nearest))
                                                             direction)))))))))

(defun projected-pieces-along (kernel kernel-curves curve-in surface projection-vector)
  "Native uv curves for KERNEL-CURVES, the uv curves the kernel handed out
as the projection of CURVE-IN onto SURFACE along PROJECTION-VECTOR, each
turned to run the way CURVE-IN runs, in CURVE-IN's order."
  (let* ((direction (unitize-vector projection-vector))
         (placed (mapcar #'(lambda (kernel-curve)
                             (multiple-value-bind (control-points weights knots degree)
                                 (get-b-spline-curve*-data kernel kernel-curve)
                               (let ((piece (make-b-spline-curve kernel control-points weights degree knots)))
                                 (multiple-value-bind (parameter with?)
                                     (projected-piece-place kernel piece curve-in surface direction)
                                   (cons parameter
                                         (if with?
                                             piece
                                             (reversed-uv-curve kernel control-points weights knots degree)))))))
                         kernel-curves)))
    (mapcar #'cdr (stable-sort placed #'< :key #'car))))


(define-object projected-curve (curve)
  
  :documentation (:description "Creates a 3D curve which is the <tt>curve-in</tt> 
projected onto the <tt>surface.</tt> according to the <tt>projection-vector</tt>. 
The resulting curve contains a uv-curve which is typically useful for trimming.

The curve runs the way <tt>curve-in</tt> runs. Until 2026-12-03 it ran the way
the geometry kernel handed it out, which with the SMLib kernel is reversed; set 
<tt>*reverse-projected-curve?*</tt> to t for that behavior.

NOTE: Change from 1577p027 and forward -- the projected curve now is a 3D curve which 
can be drawn. It contains its uv representation on the surface. Previously, the uv-curve
was the actual projected-curve.

"

			       #+nil
			       :examples
			       #+nil "<pre>

 (in-package :surf)


 (define-object test-trimmed-from-projected-2 (trimmed-surface)
  :computed-slots
  ((uv-inputs t)
   (island (the island-3d uv-curve))
   (holes (list (the hole uv-curve)))
   (display-controls (list :color :blue :line-thickness 2)))
  
  :objects
  ((basis-surface :type 'test-fitted-surface
                  :display-controls (list :color :pink)
                  :grid-length 10 :grid-width 10 :grid-height 5
                  )
   
   (raised-hole :type 'b-spline-curve
                :display-controls (list :color :grey-light-very)
                :control-points (list (make-point 3.5 4.5 7)
                                      (make-point 4.5 6 7) 
                                      (make-point 5.5 7 7) 
                                      (make-point 6 4.5 7) 
                                      (make-point 5.5 2 7) 
                                      (make-point 4.5 2 7) 
                                      (make-point 3.5 4.5 7)))

   (raised-island :type 'b-spline-curve
                  :display-controls (list :color :grey-light-very)
                  :control-points (list (make-point 3 5 7)
                                        (make-point 5 8 7) 
                                        (make-point 7 10 7) 
                                        (make-point 8 5 7) 
                                        (make-point 7 0 7) 
                                        (make-point 5 0 7) 
                                        (make-point 3 5 7))))
  :hidden-objects
  ((island-3d :type 'projected-curve
              :curve-in (the raised-island)
              :surface (the basis-surface)
              :projection-vector (make-vector 0 0 -1))
   

   (hole :type 'projected-curve
         :curve-in (the raised-hole)
         :surface (the basis-surface)
         :projection-vector (make-vector 0 0 -1))))

#+nil
 (generate-sample-drawing 
  :objects (let ((self (make-object 'test-trimmed-from-projected-2)))
             (list (the basis-surface) self (the raised-island) 
                   (the raised-hole)))
  :projection-direction :trimetric)
 

 </pre>")
  
  :input-slots
  ("GDL NURBS Curve. The curve to be projected to the surface."
   curve-in 
   
   "GDL NURBS Surface. The surface on which the <tt>curve-in</tt> is to be projected."
   surface 
   
   "3D Vector. The direction of projection."
   projection-vector


   ("Number or nil. The tolerance used when projecting and creating new curves.
Defaults to nil, which uses the default of the geometry kernel."
    approximation-tolerance nil)

   ("Number or nil. The angle tolerance used when projecting and creating new curves.
Defaults to nil, which uses the default of the geometry kernel."
    angle-tolerance-radians nil)

   )
  
  :computed-slots
  (
   (native-curves-uv (let ((projected-curves 
                            (project-curve (the geometry-kernel) (the curve-in) 
                                           (the surface) (the projection-vector)
                                           (when (the approximation-tolerance)
                                             (the approximation-tolerance))
                                           (when (the angle-tolerance-radians)
                                             (the angle-tolerance-radians)))))
                       (if *reverse-projected-curve?*
                           (mapcar #'(lambda(curve)
                                       (multiple-value-bind (control-points weights knots degree)
                                           (get-b-spline-curve*-data (the geometry-kernel) curve)
                                         (make-b-spline-curve (the geometry-kernel) control-points weights degree knots)))
                                   projected-curves)
                           (projected-pieces-along (the geometry-kernel) projected-curves
                                                   (the curve-in) (the surface) (the projection-vector)))))
   
   (native-curve-uv  (if (= (length (the native-curves-uv)) 1) 
                         (first (the native-curves-uv))
                       (kernel-native-curve (the geometry-kernel) (the composed))))
     
   (built-from (the 3d-curve)))

    
  :hidden-objects
  (("GDL UV curve object. The resultant projected-curve in the UV space of the surface."
    uv-curve :type 'curve
             :native-curve (the native-curve-uv))

     
   (3d-curve :type 'b-spline-curve
             :knot-vector (the uv-curve knot-vector)
             :weights (the uv-curve weights)
             :degree (the uv-curve degree)
             :control-points (mapcar #'(lambda(point)
                                         (the surface (point (get-x point) (get-y point))))
                                     (the uv-curve control-points))))
  
  :hidden-objects ((result-curves :type 'curve
                                  :sequence (:size (length (the native-curves-uv)))
                                  :native-curve (nth (the-child index) (the native-curves-uv)))
                    
                   (composed :type 'composed-curve
                             :curves (the result-curves))))












