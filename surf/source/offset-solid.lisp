;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object offset-solid (brep)

  :documentation (:description "Offsets the faces of a brep by a certain distance. 
The tolerance for the operation is controlled by the brep's tolerance.")
  
  :input-slots
  ("GDL Brep object. The brep to be offset."
   brep

   "Number. The distance to offset. Can be negative."
   distance
					     
   ("Boolean. `nil` (the default) results in filleted edges. `t` will
extend the faces to make sharp edges. Default `nil`."
    extended-offset? nil)

   ("Boolean. If the offset result is smaller than the input, this
controls whether self-intersecting faces are trimmed. Default `nil`."
    self-intersect? nil))

  

  :computed-slots
  ((%actual-brep% 
    (if (typep (the brep) 'brep) (the brep) 
                  (the brep brep)))

   (%native-brep% 
    (make-offset-brep (the geometry-kernel) 
                      (the %actual-brep% %native-brep%) 
                      :distance (the distance)
		      :extended-offset-p (if (the extended-offset?) 1 0)
		      :self-intersect-p (if (the self-intersect?) 1 0)))))

   
(define-object shelled-solid (brep)
  
  :documentation (:description "Offsets the faces of a brep by a certain thickness.

The geometry kernel's shelling fails, or gives a wrong result, at sharp
corners and edges of the input, and where the thickness is equal to or
greater than the radius of a fillet in it.  Fillet the corners and edges
of the shell first (e.g. with a filleted profile), and keep the thickness
(the absolute value of distance) below the smallest fillet radius.")

  :input-slots
  ("GDL Brep object. Should be an open shell.
The brep to be shelled into a solid." brep

   "Number. The thickness to give the shell. Positive values add material
on the side the face normals point to, negative values on the opposite
side; e.g. for a surface whose normal is +Z, a distance of 0.1 gives a
solid from Z=0 to Z=0.1, and -0.1 one from Z=-0.1 to Z=0.  Keep its
absolute value below the smallest fillet radius of the brep."
   distance

   ("Number. The tolerance to use for the shelling operation. 
Defaults to (the adaptive-tolerance) of the input brep." 
    tolerance (the %actual-brep% adaptive-tolerance))
   
   )

  
  :computed-slots
  ((%actual-brep% 
    (if (typep (the brep) 'brep) (the brep) (the brep brep)))

   (%native-brep% 
    (make-shelled-brep (the geometry-kernel) 
                       (the %actual-brep% %native-brep%)
                       :distance (the distance)
                       :tolerance (the tolerance)))))
