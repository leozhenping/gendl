;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :bus)


(defparameter *source-directory* (merge-pathnames "../../source/" (make-pathname :name nil :type nil :defaults *load-truename*)))

(defparameter *data-directory* (make-pathname :directory (append (butlast (butlast (pathname-directory *load-truename*)))
								 (list "data"))
					      :device (pathname-device *load-truename*)))
