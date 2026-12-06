;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object brep-reader (brep)
  :input-slots
  (file-name

   ("Keyword. :ascii to read the file as the geometry kernel's text format,
:binary to read it as its binary format.  A file that does not begin as a
file of that type does is an error.  Defaults to :ascii."
    file-type :ascii))

  :computed-slots
  ((%native-brep% (read-brep-from-file (the geometry-kernel) (the file-name) :finalize-on self
                                       :file-type (the file-type)))))

