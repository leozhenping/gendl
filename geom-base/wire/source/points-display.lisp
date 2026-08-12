;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

(define-object points-display (outline-specialization-mixin)

  :documentation
  (:description "Product a list of hidden-children which are GDL point objects, which 
will be displayed in normal renderings using the `outline-specialization-mixin` mechanism."
   :examples "

```lisp

 (in-package :gdl-user)

 (define-object points-display-sample (points-display)
   :input-slots
   ((points (list (make-point 0 0 0) (make-point 5 0 0)
                  (make-point 5 5 0) (make-point 0 5 0)))))

 (generate-sample-drawing :objects (make-object 'points-display-sample))

```

")

  :input-slots ("List of 3D points (i.e. vectors). The points to be displayed." points)
  
  :computed-slots ((points-array (make-array (length (the points))
                                             :initial-contents (the points))))
  
  :hidden-objects
  ((display-points :type 'point
                   :sequence (:size (length (the points)))
                   :center (aref (the points-array) (the-child index)))))


