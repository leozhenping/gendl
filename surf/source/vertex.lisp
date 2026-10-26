;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object vertex (geometry-kernel-mixin base-object)
  :input-slots (%native-vertex%
                %native-brep% ;; FLAG -- should default to get-brep-from-face of the %native-face%.
                brep ;; FLAG -- should default to a new brep constructed from the %native-brep%
                
                )
  
  :computed-slots ((center (get-3d-point-from-vertex (the geometry-kernel) (the %native-vertex%)))))
  
  

