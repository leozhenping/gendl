;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

;;
;; FLAG -- update to do spherical patches.
;;
(define-object spherical-surface (surface sphere)
  
  :documentation (:description "A surface representation of the sphere. Takes the same inputs as native GDL sphere. Partial spheres are not yet implmented.
Note that some VRML browsers, e.g. Cortona v. 4.2, show some spurious artifacts with NURBS 
created as spherical surfaces. BS Contact does not appear to have this problem."

                  :examples "<pre>
                  
 (in-package :surf)

 (define-object test-spherical-surface (spherical-surface)
   :computed-slots ((display-controls (list :color :sky-summer))
                    (radius 10)))

 (generate-sample-drawing :objects (make-object 'test-spherical-surface)
                          :projection-direction :trimetric)

</pre>")
  
  :input-slots
  ((center (make-point 0 0 0) :defaulting))
  
  :computed-slots
  ((native-surface (make-spherical-surface *geometry-kernel* (the center) (the radius) 0 180 
                                           (radians-to-degrees (the end-horizontal-arc)) 2 2))))


(define-object test-spherical-surface (spherical-surface)
   :computed-slots ((radius 10))

   :hidden-objects ((view :type 'base-view
                          :projection-vector (getf *standard-views* :trimetric)
                          :width (* 5 72) :length (* 5 72)
                          :objects (list self))))


(define-object test-spherical (base-object)
  :objects
  ((spherical :type 'test-spherical-surface)
   
   (view-1 :type 'generic-view 
           :%curves-to-draw% (the spherical %curves-to-draw%))
   
   (view-2 :type 'generic-view 
           :%curves-to-draw% (the spherical brep %curves-to-draw%))))


(define-object generic-view (base-object)
  :input-slots (%curves-to-draw%))


(define-object test-spherical-surface-2 (spherical-surface)
  :computed-slots
  ((radius 10) (end-horizontal-arc (* 3/2 pi))))

