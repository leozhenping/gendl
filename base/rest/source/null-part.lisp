;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(define-object null-object ()
  :documentation (:description "A part with no geometric representation and no children. Use this in a 
conditional `:type` expression if you want to turn off a branch of the tree conditionally.")
  
  
  :computed-slots
  ((%vertex-array% (make-array (list 0)))
   (%line-vertex-indices% nil)
   (%curve-vertex-indices% nil)
   (%lines-to-draw% nil)
   (%curves-to-draw% nil)
   (%2d-bounding-box% nil)
   (path-info nil)
   
   ))


(define-object null-part (null-object))
