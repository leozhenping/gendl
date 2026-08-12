;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object grouped-items (geometry-kernel-object-mixin base-object)
  
  :input-slots (items)
  
  :computed-slots
  (
   (%lines-to-draw% (apply #'append (mapsend (the items) :%lines-to-draw%)))
   (%curves-to-draw% (apply #'append (mapsend (chain-nurbs-curves (the items)) :%curves-to-draw%)))))


(eval-when (compile load eval) (export 'grouped-items))
