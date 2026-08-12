;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

(define-format 2d-output (base-format) 
  :slots ((view nil) (page-width 612) (page-length 792) 
                     (view-scale nil) (view-transform nil) (view-center nil)
                     (external-format gdl:*with-format-external-format*)
                     (element-type gdl:*with-format-element-type*)))



(defmethod initialize-instance :after ((object 2d-output) &rest init-options)
  (declare (ignore init-options))
  (when (slot-value object 'gdl-acc::view-scale) (warn "view-scale initarg for 2d-output is deprecated."))
  (when (slot-value object 'gdl-acc::view-transform) (warn "view-transform initarg for 2d-output is deprecated."))
  (when (slot-value object 'gdl-acc::view-center) (warn "view-center initarg for 2d-output is deprecated."))
  
  )


  




