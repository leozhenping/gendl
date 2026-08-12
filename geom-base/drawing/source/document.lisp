;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

;;
;; FLAG -- check whether this is still being used.
;;

(defun print-document (type)
  (the-object (make-object type) print-pdf))

(define-object document (base-object)
  :input-slots
  ((pages nil))
  
  :functions
  ((print-pdf
    (&key (output-file (format nil "/tmp/~s.pdf" (the type))))
    (with-format (pdf-multipage output-file)
      (write-the cad-output)))))


(define-lens (pdf document)()
  :output-functions 
  ((cad-output 
    ()
    (dolist (page (the pages))
      (let ((width (coerce (the-object page page-width) 'double-float)) 
            (length (coerce (the-object page page-length) 'double-float)))
        (pdf:with-page (:bounds (make-array 4 :initial-contents 
                                            (list 0 0 width length)))
          (pdf:with-saved-state 
              (pdf:translate (half (the-object page page-width))
                             (half (the-object page page-length)))
            (write-the-object page cad-output))))))))
