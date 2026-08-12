;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :com.genworks.dom-writers)

(define-format dom-writer (base-format)
  #|  
  :variables
  ((line-position 0)
   (newline-count 0))
  
  :methods
  ((:set-line-position
    (value)
    (setf (writer-variable line-position) value))
   
   (:set-newline-count
    (value)
    (setf (writer-variable newline-count) value))
   
   (:get-line-position
    ()
    (writer-variable line-position))
   
   (:get-newline-count
    ()
    (writer-variable newline-count)))

    |#
  
    )
   
   

