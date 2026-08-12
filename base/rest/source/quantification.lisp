;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)


(define-object quantification ()
    :documentation (:description "A quantification is an aggregate created as a result of specifying `:sequence (:size ...))` or
`:sequence (:indices ...))` in an `:objects` specification. Usually, the elements of a quantified set are referenced by using
extra parentheses around the message in the reference chain and using the index number. But the aggregate itself also supports certain
messages, documented here. One message, `number-of-elements`, is not listed in the normal messages section because it is 
internal. It can be used, and returns an integer representing the cardinality of the aggregate.")
    :input-slots
    ((remember-children? nil))
    
    :computed-slots
    ((index nil)

     ("GDL Object. Returns the first element of the aggregate."
      first nil)
   
     ("GDL Object. Returns the last element of the aggregate."
      last  nil)))
