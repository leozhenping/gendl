;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object decomposed-curves (geometry-kernel-mixin base-object)
  
  :documentation (:description "Given an input curve, creates a sequence of curve segments that do not contain 
knots with degree-fold mutiplicity."
                  :examples "<pre>
  
  (in-package :surf)  

  (define-object test-global-filleted-polyline-curves (global-filleted-polyline-curves)
                    
  :computed-slots
  ((default-radius 5)
   (vertex-list (list (make-point 0 0 0)
                      (make-point 10 10 0)
                      (make-point 30 10 0)
                      (make-point 40 0 0)
                      (make-point 30 -10 0)
                      (make-point 10 -10 0)
                      (make-point 0 0 0))))

  :hidden-objects
  ((points :type 'point
           :sequence (:size (length (rest (the vertex-list))))
           :center (nth (the-child index) (rest (the vertex-list))))))


  (define-object test-composed-curve (composed-curve)
  :computed-slots
  ((curves (the filleted-polyline-curves ordered-curves)))
  
  :hidden-objects
  ((filleted-polyline-curves :type 'test-global-filleted-polyline-curves)))

  (define-object test-decomposed-curves (decomposed-curves)
  :computed-slots
  ((curve-in (the composed-curve)))
  
  :objects ((composed-curve :type 'test-composed-curve)))

 (generate-sample-drawing :object-roots (make-object 'test-decomposed-curves))

 </pre>")
  
  :input-slots
  ("GDL Curve. Curve (presumably multi-segment) to be decomposed." curve-in
   
   (tolerance-for-native-beziers (the curve-in tolerance-for-native-beziers))
   (tolerance (the curve-in tolerance))
   )
  
  :computed-slots
  ((%decomposed-native-curves% (decomposed-curves (the geometry-kernel) (kernel-native-curve (the geometry-kernel) (the curve-in)))))
  
  :objects
  (("Sequence of GDL curve objects. The resulting segment curves after decomposition."
    curves 
    :type 'curve
    :%decomposed?% t
    :sequence (:size (length (the %decomposed-native-curves%)))
    :tolerance (the tolerance)
    :tolerance-for-native-beziers (the tolerance-for-native-beziers)
    :native-curve (nth (the-child index) (the %decomposed-native-curves%)))))


;; (define-object test-decomposed-curves (decomposed-curves)
;;  :computed-slots
;;  ((curve-in (the composed-curve)))
;;  
;;  :objects ((composed-curve :type 'test-composed-curve)))
