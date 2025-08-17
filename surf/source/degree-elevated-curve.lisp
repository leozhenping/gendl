;;
;; Copyright 2002-2011 Genworks International 
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;; 
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;; 
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;; 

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
      (make-degree-elevated-curve *geometry-kernel*
				  :curve (the curve-in)
				  :target-degree (the target-degree))))

   (elevated-curve-iw (if (the needs-elevation?)
			  (the elevation-results)
			  (the curve-in)))

   (native-curve-iw (the elevated-curve-iw))))

  
