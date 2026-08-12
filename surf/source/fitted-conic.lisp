;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


(define-object fitted-conic (curve)
  
  :input-slots 
  (points
   (parameterization :chordlength)
   (tangency :bessel)
   (smooth-corners? t))
  
  :computed-slots
  ((native-curve (interpolate-conic *geometry-kernel*
                                    :points (the points)
                                    :parameterization (the parameterization)
                                    :tangency (the tangency)
                                    :smooth-corners? (the smooth-corners?)))))



