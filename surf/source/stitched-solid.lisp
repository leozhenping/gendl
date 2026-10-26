;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object stitched-solid (brep)
  
  :documentation (:description "Attempts to stitch together a list of
  surfaces into an open shell or possibly a manifold solid. This
  primitive is not widely tested and may be deprecated. Consider use
  of merged-solid instead. Please let Genworks know if you are using
  this so we can consider documenting/testing it better.")

  :input-slots
  ("List of GDL Surface or Face objects. These will be stitched together into an open shell or possibly a Solid" 
   faces-in
   ("Number. The tolerance to use for creating the brep and for sewing. Larger number is looser tolerance 
and more likely to lead to success. Default is 0.0 which uses the SMLib defaults."
    tolerance 0.0))
  
  :computed-slots
  ((plain-surfaces (remove-if #'(lambda (object)(typep object 'trimmed-surface))
                              (remove-if-not #'(lambda(object) (typep object 'surface)) (the faces-in))))
   
   (trimmed-surfaces (remove-if-not #'(lambda (object)(typep object 'trimmed-surface)) (the faces-in)))

   (proper-faces (remove-if-not #'(lambda(object) (typep object 'face)) (the faces-in)))
   


   (%native-brep% (progn (when (or (the trimmed-surfaces) (the proper-faces))
			     (error "stitched-solid is currently only implemented for plain untrimmed surfaces"))
			   (make-stitched-solid-brep (the geometry-kernel) 
						     :tolerance (the tolerance)
						     :surfaces (the plain-surfaces)
						     :proper-faces nil)))

   ;;
   ;; FLAG -- remove this defunct version. 
   ;;
   #+nil
   (%native-brep% (progn (when (or (the trimmed-surfaces) (the proper-faces))
                           (error "stitched-solid is currently only implemented for plain untrimmed surfaces"))
                         (make-stitched-solid-brep (the geometry-kernel) 
                                                   :surfaces (the plain-surfaces)
                                                   :proper-faces nil)))))


(define-object test-stitched-solid (stitched-solid)
  :computed-slots ((faces-in (list (the surface))))
  
  :hidden-objects
  ((surface :type 'test-b-spline-surface)))


(define-object test-stitched-solid-box (stitched-solid)
  :computed-slots ((length 20) (width 10) (height 10)
                   
                   (faces-in (list (the top-face) (the bottom-face)
                                   (the right-face) (the left-face)
                                   (the rear-face) (the front-face))))
  :hidden-objects
  ((box :type 'box)
   
   (top-face :type 'planar-surface
             :p00 (the box (vertex :top :right :rear))
             :p01 (the box (vertex :top :right :front))
             :p10 (the box (vertex :top :left :rear))
             :p11 (the box (vertex :top :left :front)))
   
   
   (bottom-face :type 'planar-surface
                :p00 (the box (vertex :bottom :right :rear))
                :p01 (the box (vertex :bottom :right :front))
                :p10 (the box (vertex :bottom :left :rear))
                :p11 (the box (vertex :bottom :left :front)))
   
   
   (right-face :type 'planar-surface
                :p00 (the box (vertex :top :right :rear))
                :p01 (the box (vertex :top :right :front))
                :p10 (the box (vertex :bottom :right :rear))
                :p11 (the box (vertex :bottom :right :front)))
   
   
   (left-face :type 'planar-surface
                :p00 (the box (vertex :top :left :rear))
                :p01 (the box (vertex :top :left :front))
                :p10 (the box (vertex :bottom :left :rear))
                :p11 (the box (vertex :bottom :left :front)))
   
   
   (rear-face :type 'planar-surface
                :p00 (the box (vertex :top :right :rear))
                :p01 (the box (vertex :top :left :rear))
                :p10 (the box (vertex :bottom :right :rear))
                :p11 (the box (vertex :bottom :left :rear)))
   
   (front-face :type 'planar-surface
               :p00 (the box (vertex :top :right :front))
               :p01 (the box (vertex :top :left :front))
               :p10 (the box (vertex :bottom :right :front))
               :p11 (the box (vertex :bottom :left :front)))))
   
