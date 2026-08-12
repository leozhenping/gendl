;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object coons-surface (surface)
  
  :input-slots
  (curve-left
   curve-right
   curve-bottom
   curve-top
   derivative-left
   derivative-right
   derivative-bottom
   derivative-top)
  
  :computed-slots
  ((native-surface (make-coons-patch *geometry-kernel*
                                     :curve-left (the curve-left)
                                     :curve-right (the curve-right)
                                     :curve-bottom (the curve-bottom)
                                     :curve-top (the curve-top)
                                     :derivative-left (the derivative-left)
                                     :derivative-right (the derivative-right)
                                     :derivative-bottom (the derivative-bottom)
                                     :derivative-top (the derivative-top)))))
