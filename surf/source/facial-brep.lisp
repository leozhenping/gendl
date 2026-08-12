;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


(define-object facial-brep (brep)

  :input-slots (%source-native-brep% %native-face%)
  
  :computed-slots ((%native-brep% (copy-face-to-new-brep *geometry-kernel* 
                                                         (the %source-native-brep%)
                                                         (the %native-face%)))))



