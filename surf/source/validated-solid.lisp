;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object validated-solid (brep)

  :input-slots ((brep nil) (%old-native-brep% nil))

  :computed-slots ((%validation-results% (multiple-value-bind 
                                               (new-native-brep
                                                tolerances-updated?
                                                max-edge-uv-trim-curve-gap
                                                max-vertex-edge-gap
                                                max-vertex-face-gap)
                                             (brep-validate-and-update-tolerances *geometry-kernel*
                                                                                  (if (the brep)
                                                                                      (the brep %native-brep%)
                                                                                      (the %old-native-brep%)))
                                           (list :new-native-brep new-native-brep
                                                 :tolerances-updated? tolerances-updated?
                                                 :max-edge-uv-trim-curve-gap max-edge-uv-trim-curve-gap
                                                 :max-vertex-edge-gap max-vertex-edge-gap
                                                 :max-vertex-face-gap max-vertex-face-gap)))


                   (%native-brep% (getf (the %validation-results%) :new-native-brep))

                   (tolerances-updated? (ecase (getf (the %validation-results%) :tolerances-updated?)
                                          (0   nil) (1 t)))

                   (max-edge-uv-trim-curve-gap (getf (the %validation-results%) :max-edge-uv-trim-curve-gap))
                   (max-vertex-edge-gap (getf (the %validation-results%) :max-vertex-edge-gap))
                   (max-vertex-face-gap (getf (the %validation-results%) :max-vertex-face-gap))))

                   
