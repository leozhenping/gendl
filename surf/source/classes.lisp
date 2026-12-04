;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(defclass vanilla-geometry-kernel ()())


(define-condition no-file-translator (error)
  ((format :initarg :format :reader no-file-translator-format
           :documentation "The file format asked for: :step or :iges.")
   (kernel :initarg :kernel :reader no-file-translator-kernel
           :documentation "The geometry kernel that was asked.")
   (operation :initarg :operation :initform :write :reader no-file-translator-operation
              :documentation ":write or :read.")
   (assembly? :initarg :assembly? :initform nil :reader no-file-translator-assembly?
              :documentation "True when the file asked for was an assembly."))
  (:documentation "Signaled when a file is asked of a geometry kernel that has
no translator for the file's format.  A handler can tell what was asked from
the slots, without reading the report.")
  (:report (lambda (condition stream)
             (let ((name (string-upcase (no-file-translator-format condition))))
               (format stream "Don't know how to ~(~a~) ~a ~:[~;assembly ~]file using ~s: ~
                               this geometry kernel has no ~a translator.~%"
                       (no-file-translator-operation condition) name
                       (no-file-translator-assembly? condition)
                       (no-file-translator-kernel condition) name)))))
