;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

(define-object leader-arc (leader-line)
  
  :input-slots (center-point radius witness-direction-vector-1 witness-direction-vector-2)
  
  :hidden-objects
  (
   
   

   (arc :type 'arc 
        :center (the center-point)
        :pass-down (radius)
        :start-angle (angle-between-vectors (the (face-normal-vector :right))
                                            (the witness-direction-vector-1)
                                            (the (face-normal-vector :top)) :-ve t)


        :end-angle   (angle-between-vectors (the (face-normal-vector :right))
                                            (the witness-direction-vector-2)
                                            (the (face-normal-vector :top)) :-ve t))

   
   (arrowhead :type 'arrowhead
              :center (translate-along-vector (the center-point)
                                              (the witness-direction-vector-1)
                                              (the radius))
              :length (the arrowhead-length)
              :width (the arrowhead-width)
              :style (the arrowhead-style)
              :orientation (alignment :top (the (face-normal-vector :top))
                                      :rear (cross-vectors (the witness-direction-vector-1)
                                                           (the (face-normal-vector :top)))))

   
   (arrowhead-2 :type (if (not (eql (the arrowhead-style-2) :none))
                          'arrowhead 'null-part)
                :center (translate-along-vector (the center-point)
                                                (the witness-direction-vector-2)
                                                (the radius))
                :length (the arrowhead-length)
                :width (the arrowhead-width)
                :style (the arrowhead-style-2)
                :orientation (alignment :top (the (face-normal-vector :top))
                                        :rear (cross-vectors (the (face-normal-vector :top))
                                                             (the witness-direction-vector-2))))
                                                             
   
   
   (polyline :type 'null-part)))


;;
;; FLAG -- get rid of this specialized view for both leader-line and
;;         leader-arc, and use outline-specialization-mixin instead.
;;
;;
;; FLAG -- update for auto-scaling outside base-view
;;

(define-lens (2d-output leader-arc)()
  :output-functions
  ((cad-output
    ()
    (write-the arc (cad-output))
    (write-the arrowhead (cad-output))
    (write-the arrowhead-2 (cad-output)))))

;;
;; The same in svg, where the (svg leader-line) lens would otherwise
;; win and draw nothing.  A leader-arc has no lines for the drawing's
;; object cache to draw, so its path-info (the arrowheads) never
;; reaches the page that way and they are drawn here.
;;
(define-lens (svg leader-arc)()
  :output-functions
  ((cad-output
    ()
    (write-the arc (cad-output))
    (write-the arrowhead (cad-output))
    (write-the arrowhead-2 (cad-output)))))
