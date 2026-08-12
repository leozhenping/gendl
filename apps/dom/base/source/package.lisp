;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-user)

(gwl:define-package :com.genworks.dom (:export #:base-document-component #:assembly #:section 
					       #:marked-up-string 
					       #:blockquote #:item-list #:item-list-item 
					       #:description-title #:description-body
					       #:text-string #:figure #:rendered-figure
					       #:tag))
