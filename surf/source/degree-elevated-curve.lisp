;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


(define-object degree-elevated-curve (curve)

  :input-slots
  (curve-in
   (target-degree 5))

  :computed-slots
  ((current-degree (the curve-in degree))
   (needs-elevation? (< (the current-degree) (the target-degree)))
   (elevation-results
    (when (the needs-elevation?)
      (make-degree-elevated-curve (the geometry-kernel)
				  :curve (the curve-in)
				  :target-degree (the target-degree))))

   (elevated-curve-iw (if (the needs-elevation?)
			  (the elevation-results)
			  (the curve-in)))

   (native-curve-iw (the elevated-curve-iw))))

  
