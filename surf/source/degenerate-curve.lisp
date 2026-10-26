;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


(define-object degenerate-curve (curve)
  
  :input-slots 
  ((degree 3)
   (point (make-point 0 0 0)))

  :computed-slots 
  ((native-curve-iw (make-degenerate-curve (the geometry-kernel)
					   :point (the point)
					   :degree (the degree)))))
  

