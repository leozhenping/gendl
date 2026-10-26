;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


;;
;; Not itself a curve: it has no native curve of its own (inheriting curve made
;; every curve message recurse native-curve <-> native-curve-iw to a stack
;; overflow). The pieces are its curves children.
;;
(define-object subdivided-curve (geometry-kernel-mixin base-object)
  
  :input-slots
  (curve-in
   
   (continuity-type :discontinuous)
   
   (continuity-angle 0))
  
  :computed-slots
  ((available-continuity-types (list :discontinuous
                                     :c0 :g1 :g1r 
                                     :g1_g2 :c1 :c1_g2 
                                     :c1_c2 :cinfinity))
   
   (native-curves (curve-subdivide-at-discontinuities (the geometry-kernel)
                                                      :curve (the curve-in)
                                                      :continuity-type 
                                                      (1+ (position (the continuity-type)
                                                                    (the available-continuity-types)))
                                                      :continuity-angle (the continuity-angle))))
  
  :objects
  ((curves :type 'curve
           :sequence (:size (length (the native-curves)))
           :native-curve-iw (nth (the-child index) (the native-curves)))))
