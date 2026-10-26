;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf) 

(define-object basic-surface (surface)  
  
  :documentation (:description "This routine constructs a 3D surface by interpolating
   a set of four boundary 3D curves."
                  :examples "
    <pre>
 
 (in-package :gdl-user)   

 (define-object test-basic-surface (base-object)
  
  :computed-slots
  ((control-points-u-min (list (make-point 0 0 0 )
                               (make-point 1 0 0 )
                               (make-point 2 0 1 )
                               (make-point 3 0 0 )
                               (make-point 4 0 0 )))
   
   (control-points-u-max (list (make-point 0 4 0 )
                               (make-point 1 4 0 )
                               (make-point 2 4 1 )
                               (make-point 3 4 0 )
                               (make-point 4 4 0 )))
   
   (control-points-v-min (list (make-point 0 0 0 )
                               (make-point 0 1 0 )
                               (make-point 0 2 1 )
                               (make-point 0 3 0 )
                               (make-point 0 4 0 )))
                              
   (control-points-v-max (list (make-point 4 0 0 )
                               (make-point 4 1 0 )
                               (make-point 4 2 1 )
                               (make-point 4 3 0 )
                               (make-point 4 4 0 ))))
  
  :objects
  ((surf-curve-u-min :type 'fitted-curve
                     :display-controls (list :color :green :line-thickness 2)
                     :points (the control-points-u-min))
   
   (surf-curve-u-max :type 'fitted-curve
                     :display-controls (list :color :green :line-thickness 2)
                     :points (the control-points-u-max))
     
   (surf-curve-v-min :type 'fitted-curve
                     :display-controls (list :color :blue :line-thickness 2)
                     :points (the control-points-v-min))
   
   (surf-curve-v-max :type 'fitted-curve
                     :display-controls (list :color :blue :line-thickness 2)
                     :points (the control-points-v-max))
      
   (surface :type 'basic-surface
            :display-controls (list :color :red :line-thickness 0.5)
            :curve-bottom (the surf-curve-u-min)
            :curve-top (the surf-curve-u-max)
            :curve-left (the surf-curve-v-min)
            :curve-right (the surf-curve-v-max))

   (arc-1 :type 'arc-curve
          :display-controls (list :color :green :line-thickness 2)
          :orientation (alignment :top (the (face-normal-vector :rear)))
          :center (make-point 1 0 0)
          :radius 1
          :start-angle 0
          :end-angle pi)
 
   (arc-2 :type 'arc-curve
          :display-controls (list :color :green :line-thickness 2)
          :orientation (alignment :top (the (face-normal-vector :rear)))
          :center (make-point 1 -2 0)
          :radius 1
          :start-angle 0
          :end-angle pi)
   
   (arc-3 :type 'arc-curve
          :orientation (alignment :rear (the (face-normal-vector :right)))
          :display-controls (list :color :blue :line-thickness 2)
          :center (make-point 0 -1 0)
          :radius 1
          :start-angle 0
          :end-angle pi)
   
   (arc-4 :type 'arc-curve
          :orientation (alignment :rear (the (face-normal-vector :left)))
          :display-controls (list :color :blue :line-thickness 2)
          :center (make-point 2 -1 0)
          :radius 1
          :start-angle 0
          :end-angle pi)
   
  (surf-arc :type 'basic-surface
            :display-controls (list :color :red :line-thickness 0.5) 
            :curve-bottom (the arc-1 )
            :curve-top (the arc-2 )
            :curve-left (the arc-3 reverse )
            :curve-right (the arc-4))))

 (generate-sample-drawing 
	     :objects (the-object (make-object 'test-basic-surface) surface)
	     :projection-direction (getf *standard-views* :tri-r-r))


 </pre>")

  :input-slots 
  
  ((with-suport-curve? t)
   "GDL curve object. The curve corresponding to the surface bottom boundary.
Its direction is kept, and sets the direction of the other three." curve-bottom
   "GDL curve object. The curve corresponding to the surface top boundary.
It may run either way; it is used running the same way as curve-bottom." curve-top
   "GDL curve object. The curve corresponding to the surface left boundary.
It may run either way; it is used running from the start of curve-bottom to curve-top." curve-left
   "GDL curve object. The curve corresponding to the surface right boundary.
It may run either way; it is used running from the end of curve-bottom to curve-top." curve-right)

  :computed-slots
  ((native-surface (kernel-native-surface (the geometry-kernel) (the extended-v-max)))

   ;;
   ;; The boundary curves as used, oriented by their end points (a
   ;; boundary given the other way round twisted the surface): bottom as
   ;; given, left and right running from the bottom's start and end
   ;; towards the top, and top running from the left's end, the same way
   ;; as the bottom.
   ;;
   (oriented-bottom (the curve-bottom))
   (oriented-left (the (oriented-from (the curve-left) (the reversed-left)
                                      (the oriented-bottom start))))
   (oriented-right (the (oriented-from (the curve-right) (the reversed-right)
                                       (the oriented-bottom end))))
   (oriented-top (the (oriented-from (the curve-top) (the reversed-top)
                                     (the oriented-left end))))

   ;;
   ;; Offset of the support curve from the boundary midpoints. Zero (no
   ;; translation) when the two midpoints coincide, e.g. planar boundaries,
   ;; where the zero vector cannot be unitized.
   ;;
   (suport-offset (let ((vector (subtract-vectors (the suport-curve-u (point 0.5))
                                                  (the suport-curve-v (point 0.5)))))
                    (unless (zero-vector? vector) vector))))

  :functions
  ((oriented-from
    (curve reversed point)
    ;; curve, or reversed (its reverse), so that it starts at the end
    ;; nearer point
    (if (< (3d-distance point (the-object curve end))
           (3d-distance point (the-object curve start)))
        reversed
        curve)))

 :hidden-objects
  (;;
   ;; Made here rather than taken from the curves' own reverse, which
   ;; is a null-object for a curve that is itself a reverse or a copy.
   ;;
   (reversed-left :type 'curve
                  :native-curve (curve-reverse (the geometry-kernel) (kernel-native-curve (the geometry-kernel) (the curve-left))))
   (reversed-right :type 'curve
                   :native-curve (curve-reverse (the geometry-kernel) (kernel-native-curve (the geometry-kernel) (the curve-right))))
   (reversed-top :type 'curve
                 :native-curve (curve-reverse (the geometry-kernel) (kernel-native-curve (the geometry-kernel) (the curve-top))))

   (suport-curve-u :type 'linear-curve
                   :start (the oriented-bottom (point 0.5))
                   :end (the oriented-top (point 0.5)))

   (suport-curve-v :type 'linear-curve
                   :start (the oriented-left (point 0.5))
                   :end (the oriented-right (point 0.5)))

   (suport-curve :type 'linear-curve
                 :start (if (the suport-offset)
                            (translate-along-vector
                             (the oriented-left (point 0.5))
                             (the suport-offset)
                             (/ (length-vector (the suport-offset)) 2))
                          (the oriented-left (point 0.5)))
                 :end (if (the suport-offset)
                          (translate-along-vector
                           (the oriented-right (point 0.5))
                           (the suport-offset)
                           (/ (length-vector (the suport-offset)) 2))
                        (the oriented-right (point 0.5))))

   (surface-u :type 'lofted-surface
              :display-controls (list :color :red :line-thickness 2)
              :curves (if (the with-suport-curve?)
                          (list (the oriented-bottom)
                              (the suport-curve)
                              (the oriented-top))
                        (list (the oriented-bottom)
                                (the oriented-top))))

   (extended-v-min :type 'extended-surface
                   :display-controls (list :color :green :line-thickness 2)
                   :surface (the surface-u)
                   :curve (the oriented-left)
                   :direction :v
                   :which-end :start
                   :deformation-param 0.5)
   
   (extended-v-max :type 'extended-surface
                   :display-controls (list :color :green :line-thickness 2)
                   :surface (the extended-v-min)
                   :curve (the oriented-right)
                   :direction :v
                   :which-end :end
                   :deformation-param 0.5)))

