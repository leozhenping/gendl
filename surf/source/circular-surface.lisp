;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


(define-object circular-surface (trimmed-surface)

  :documentation 
  (:description 
   "Represents a planar, full-circular surface controlled
    by a radius, and the normal center and orientation
    for base-object."

   :examples "<pre>
 (in-package :gdl-user)

 (define-object circular-surface-test (surf::circular-surface)
  :computed-slots ((radius 108)))

 (generate-sample-drawing :objects (make-object 'circular-surface-test))

</pre>")


  :input-slots
  ("Number. The radius of the resulting trimmed-surface."  
   radius)

  :hidden-objects
  ((basis-surface :type 'rectangular-surface
		  :length (twice (the radius)) 
		  :width (twice (the radius)))

   (island :type 'arc-curve :pass-down (radius))))


;;
;; FLAG -- add Lift regression test in gendl/regression/source/
;;





		  

   

							   
