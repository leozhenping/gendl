;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object extruded-solid (brep)

  :documentation (:description "Generates a brep by extruding a profile along an axis vector.")
  
  :input-slots ("GDL Curve object. The profile to be extruded into a solid." 
		profile
                
		("3D Vector. The direction of extrusion. Defaults 
to (the (face-normal-vector :top))" 
		 axis-vector (the (face-normal-vector :top)))
                
		("Number. The distance to extrude the profile along the axis-vector.
Defaults to (the height)." 
		 distance (the height))
                
		("Number. Overall tolerance for the created brep solid. Defaults to nil.
Note that a value of nil indicates for SMLib a value of 1.0e-05 of the longest diagonal 
length of the brep."
		 brep-tolerance nil))
  
  
  :computed-slots ((%native-brep%
		    (if (or (and (atom (the profile))(the profile closed?))
			    (consp (the profile))
			    (and (atom (the profile))(> (the profile degree) 1)))
			(let ((brep (make-brep (the geometry-kernel) 
					       :tolerance (the brep-tolerance))))            
			  (add-linear-sweep-primitive
			   (the geometry-kernel) brep 
			   (if (listp (the profile))
			       (mapcar #'(lambda(curve) 
					   (the-object curve (copy-new :finalize? nil))) 
				       (the profile))
			       (list (the profile (copy-new :finalize? nil))))
                       
			   (unitize-vector (the axis-vector)) (the distance)) 
                      
			  (tag-edges (the geometry-kernel) brep (get-long (the geometry-kernel) brep))

			  (unless (the brep-tolerance) 
			    (brep-reset-tolerance (the geometry-kernel) brep))
			  brep)
			(the ruled-surface brep %native-brep%))))

  :hidden-objects
  ((decomposed-profile :type 'decomposed-curves
		       :curve-in (the profile))
   
   (boxed-profile :type 'boxed-curve
		  :curve-in (the profile)
		  :center (translate-along-vector (the profile center)
						  (the axis-vector)
						  (the distance)))

   (ruled-surface :type 'ruled-surface
		  :curve-1 (the profile)
		  :curve-2 (the boxed-profile))))

  
