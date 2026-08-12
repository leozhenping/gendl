;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)



(define-object line (base-object)
  :documentation (:description "Provides a simple way to create a line, 
by specifying a start point and an end point."
                  
                  :examples "

```lisp
  (in-package :gdl-user)  
  
  (define-object line-sample (line)
    :computed-slots
    ((start (make-point -10 -10 0))
     (end (make-point 10 10 0))))

  (generate-sample-drawing :objects (make-object 'line-sample))
  
```

")
  
  
  :input-slots
  ("3D Point. The start point of the line, in global coordinates."
   start 
           
   "3D Point. The end point of the line, in global coordinates."
   end)
  
  :computed-slots
  (
   (%renderer-info% (list :vrml? t :view-default :top))
   
   (%lines-to-draw% (list (list (the :start) (the :end))))
   
   ("3D Point. The center of the line."
    center (if (coincident-point? (the start) (the end))
               (the start)
             (translate-along-vector (the :start) (the :direction-vector)
                                     (half (the :length)))))
   
   ("Number. The distance from start to end of the line."
    length (3d-distance (the :start) (the :end)))

   (total-length (the length))
   
   ("3D Vector. Points from start to end of the line."
    direction-vector (subtract-vectors (the :end) (the :start)))
   
   (bounding-box (bounding-box-from-points (list (the start) (the end))))))




