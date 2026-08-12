;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

(define-object outline-specialization-mixin (base-object)
  :input-slots
  ((outline-objects (the hidden-children)))

  :computed-slots
  ((local-box (bounding-box-from-list (the outline-objects)))

   (outline-nodes (apply #'append
                          (mapcar #'(lambda(object)
                                      (cond ((typep object 'outline-specialization-mixin)
                                             (cons object (the-object object outline-leaves)))
                                            (t (list object))))
                                  (the outline-objects))))
   
   (outline-leaves (apply #'append
                          (mapcar #'(lambda(object)
                                      (cond ((typep object 'outline-specialization-mixin)
                                             (the-object object outline-leaves))
                                            (t (list object))))
                                  (the outline-objects))))))
  
