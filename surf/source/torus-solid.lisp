;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object torus-solid (torus brep)
  
  :documentation (:description "A donut shape represented as a brep solid. 
Contains the union of messages (e.g. input-slots, computed-slots, etc)
from brep and torus."
  
  :examples "<pre>
 (in-package :surf)

 (define-object test-torus-solid (torus-solid)
    :computed-slots ((major-radius 10) (minor-radius 3) (arc pi)))

 (generate-sample-drawing :objects (the-object (make-object 'test-torus-solid) )
                          :projection-direction (getf *standard-views* :trimetric))

</pre>")


  :computed-slots ((%native-brep%
		    (let ((brep (make-brep  *geometry-kernel* 
					    :tolerance (the brep-tolerance))))
                      (let ((x-vector (the (face-normal-vector :right)))
                            (y-vector (the (face-normal-vector :rear)))
                            (center (the center)))
                                      
                        (let ((origin-x (get-x center))
                              (origin-y (get-y center))
                              (origin-z (get-z center)))
                                        
                          (add-torus-primitive  *geometry-kernel*
						brep
						(the major-radius)
						(the minor-radius)
						(radians-to-degrees (the start-angle))
						(radians-to-degrees (the end-angle))
                                                origin-x origin-y origin-z
                                                (get-x x-vector)
						(get-y x-vector)
						(get-z x-vector)
                                                (get-x y-vector)
						(get-y y-vector)
						(get-z y-vector))))
                      (unless (the brep-tolerance)
                        (brep-reset-tolerance  *geometry-kernel* brep)) brep))

		   (%curves-to-draw% (call-next-method))
		   ))


;; (define-object test-box-solid (box-solid)
;;  :computed-slots ((length 10) (width 20) (height 30)))
