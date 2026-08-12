;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object circular-curve (arc-curve)
  :documentation
  (:description 
   "An full circule represented exactly as a quadratic NURBS
    curve. Inputs and messages are the same as for arc-curve."

                  
   :examples "<pre>

  (in-package :surf)

  (define-object test-circular-curve (circular-curve)
    :computed-slots
    ((center (make-point 0 0 0)) (radius 10)))

  (generate-sample-drawing :objects (make-object 'test-circular-curve))

</pre>"))


;;
;; FLAG -- add Lift regression test in gendl/regression/source/
;;

