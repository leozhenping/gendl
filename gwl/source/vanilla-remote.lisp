;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)


(eval-when (:compile-toplevel :load-toplevel :execute) (undefine-object 'remote-object))

(define-object vanilla-remote (vanilla-mixin* gdl-remote gdl::gdl-basis)
               :no-vanilla-mixin? t)
