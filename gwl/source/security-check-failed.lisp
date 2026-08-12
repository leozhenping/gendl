;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)


(define-object security-check-failed (base-html-sheet))


(define-lens (html-format security-check-failed)()
  :output-functions
  ((main-sheet
    ()
    (with-cl-who ()
      (:html (:head (:title "Security Check Failed"))
             (:body (:center (:h2 "Security Check Failed"))
                    (:p  "This is most likely because you are coming from a different IP address than the one originally assigned to this session.")))))))
