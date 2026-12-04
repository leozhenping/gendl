;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


(define-object dropped-curve (curve)
  
  :documentation (:description "Creates a 3D curve which is the <tt>curve-in</tt> dropped normally to the <tt>surface.</tt>.
The resulting 3D curve contains a uv-curve which is typically useful for trimming.


NOTE: Change from 1577p027 and forward -- the dropped curve now is a 3D curve which 
can be drawn. It contains its uv representation on the surface. Previously, the uv-curve
was the actual dropped-curve.


"
                  :examples "<pre>
                  
 (in-package :surf)

 (define-object test-trimmed-from-dropped-2 (trimmed-surface)

   :computed-slots
   ((uv-inputs t)
    (holes (list (the hole uv-curve)))
    (island (the island-3d uv-curve))
    (reverse-island? t) (reverse-holes? t)
    (display-controls (list :color :blue :line-thickness 2)))
  
   :hidden-objects
   ((basis-surface :type 'test-fitted-surface
                   :display-controls (list :color :grey-light-very)
                   :grid-length 10 :grid-width 10 :grid-height 5)
   
    (island-3d :type 'dropped-curve
               :curve-in (the raised-island)
               :surface (the basis-surface))
   
    (hole :type 'dropped-curve
          :curve-in (the raised-hole)
          :surface (the basis-surface))
   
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
                                         (make-point 3 5 7)))))

  (generate-sample-drawing 
   :objects (let ((self (make-object 'test-trimmed-from-dropped-2)))
              (list (the basis-surface) self (the raised-hole) 
                    (the raised-island)))
   :projection-direction :trimetric)

 
</pre>")
  
  :input-slots
  ("GDL NURBS Curve. The curve to be dropped to the surface."
   curve-in 
   
   "GDL NURBS Surface. The surface on which the <tt>curve-in</tt> is to be dropped."
   surface)
  
  :computed-slots
  (("List of native curves. The dropped curve in the UV space of the surface, one for each
stretch of <tt>curve-in</tt> that drops within the surface's parameter domain, in the order
the geometry kernel gives them. There is one for a curve that drops wholly within the domain,
and two or more for a curve that crosses the seam of a closed surface or runs off an edge
and comes back."
    native-curves-uv
    (let ((dropped-curves (drop-curve (the geometry-kernel) (the curve-in) (the surface))))
      (when (null dropped-curves)
        (error "dropped-curve: no part of the curve-in drops onto the surface."))
      (mapcar #'(lambda (curve)
                  (multiple-value-bind (control-points weights knots degree)
                      (get-b-spline-curve*-data (the geometry-kernel) curve)
                    (make-b-spline-curve (the geometry-kernel) control-points weights degree knots)))
              dropped-curves)))

   (native-curve-uv (if (consp (rest (the native-curves-uv)))
                        (error "dropped-curve: the curve-in drops onto the surface in ~a pieces, as a curve does
which crosses the seam of a closed surface or runs off an edge and comes back, so it has no single
uv-curve. The pieces are in uv-curves and 3d-curves."
                               (length (the native-curves-uv)))
                        (first (the native-curves-uv))))

   (built-from (if (consp (rest (the native-curves-uv)))
                   (the composed)
                   (the 3d-curve))))


  :hidden-objects
  ((uv-curve :type 'curve
             :native-curve (the native-curve-uv))

   (3d-curve :type 'b-spline-curve
             :knot-vector (the uv-curve knot-vector)
             :weights (the uv-curve weights)
             :degree (the uv-curve degree)
             :control-points (mapcar #'(lambda(point)
                                         (the surface (point (get-x point) (get-y point))))
                                     (the uv-curve control-points)))

   ("Sequence of GDL UV curve objects. The pieces of the dropped curve in the UV space of the surface,
one for each of the <tt>native-curves-uv</tt>."
    uv-curves :type 'curve
              :sequence (:size (length (the native-curves-uv)))
              :native-curve (nth (the-child index) (the native-curves-uv)))

   ("Sequence of GDL curve objects. The pieces of the dropped curve in 3D, one for each of the <tt>uv-curves</tt>."
    3d-curves :type 'b-spline-curve
              :sequence (:size (length (the native-curves-uv)))
              :knot-vector (the (uv-curves (the-child index)) knot-vector)
              :weights (the (uv-curves (the-child index)) weights)
              :degree (the (uv-curves (the-child index)) degree)
              :control-points (mapcar #'(lambda(point)
                                          (the surface (point (get-x point) (get-y point))))
                                      (the (uv-curves (the-child index)) control-points)))

   (composed :type 'composed-curve
             :curves (list-elements (the 3d-curves)))))



(define-object test-dropped-curve (dropped-curve)
  :hidden-objects
  ((curve-in :type 'b-spline-curve
             :control-points (list (make-point 3 5 1)
                                   (make-point 5 8.0 1) 
                                   (make-point 7 10.0 1) 
                                   (make-point 8 5.0 1) 
                                   (make-point 7 0.0 1) 
                                   (make-point 5 0.0 1) 
                                   (make-point 3 5 1)))
   (surface :type 'planar-surface
            :p00 (make-point 0 0 0)
            :p01 (make-point 0 10 0)
            :p10 (make-point 10 0 0)
            :p11 (make-point 15 15 0))))


(define-object test-dropped-curve-2 (dropped-curve)
  :hidden-objects
  ((curve-in :type 'linear-curve
             :start (the surface (point 0 0)) :end (the surface (point 1 1)))
   
   (surface :type 'planar-surface
            :p00 (make-point 0 0 0)
            :p01 (make-point 0 10 0)
            :p10 (make-point 10 0 0)
            :p11 (make-point 15 15 0))))
