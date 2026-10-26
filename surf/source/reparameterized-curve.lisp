;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object reparameterized-curve (curve)
  
  :input-slots (curve-in (tolerance *3d-approximation-tolerance-default*))
  
  :computed-slots ((native-curve (gprcap  (the geometry-kernel) (kernel-native-curve (the geometry-kernel) (the curve-in)) 
                                          :tolerance (the tolerance)))))
