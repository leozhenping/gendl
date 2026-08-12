;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)


(define-object fillet (arc)
  
  :input-slots
  (local-vertex direction-vectors)
  
  :computed-slots
  ((normal (apply #'cross-vectors (the direction-vectors)))

   (orientation (alignment :top (the normal)))
             
   (angle (apply #'angle-between-vectors (append (the :direction-vectors) 
						 (list (the normal) :-ve t))))
   
   (other-angle (- pi (the :angle)))
             
   (distance-to-tangent (* (the :radius)
                           (tan (half (the :other-angle)))))
             
   (tangents (mapcar #'(lambda(vector)
                         (translate-along-vector (the :local-vertex) vector (the :distance-to-tangent)))
                     (the :direction-vectors)))
   
   
   (keep-vector (subtract-vectors (the :local-vertex) (the :center)))
   

   (start-to-end-angle (twice (angle-between-vectors 
                               (the :keep-vector)
                               (subtract-vectors (first (the :tangents)) (the :center))
			       (the normal) :-ve t)))
   
   (start-tangent (if (minusp (angle-between-vectors 
                               (subtract-vectors (first (the :tangents)) (the :center))
                               (subtract-vectors (second (the :tangents)) (the :center))
                               (the normal) :-ve t))
                      (second (the :tangents)) (first (the :tangents))))
   
   (start-angle (angle-between-vectors (the (:face-normal-vector :right))
                                       (subtract-vectors (the :start-tangent) (the :center))
                                       (the normal) :-ve t))
   
   (start-angle-normalized (mod (the start-angle) 2pi))
   
   (end-angle (+ (the start-angle-normalized) (the start-to-end-angle)))
   
   
   (center (inter-line-plane
            (first (the :tangents))
            (rotate-vector (first (the :direction-vectors))
                           (half pi)
                           (the (:face-normal-vector :top)))
            (second (the :tangents)) (second (the :direction-vectors))))))





