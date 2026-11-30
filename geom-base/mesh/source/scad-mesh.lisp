;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

;; OpenSCAD output of meshes and of the mesh booleans (the rest is in
;; lenses/source/scad.lisp).  A mesh-solid is a polyhedron.  A boolean is
;; written as OpenSCAD's own operator over its operands, each operand as
;; its own lens writes it, so a plate less a row of cylinders reads
;; difference() { cube ...; cylinder ...; } and OpenSCAD cuts it itself.

(define-lens (scad mesh-solid)()
  :output-functions
  ((shape ()
    (if (zerop (length (the triangles)))
        (format *stream* "// ~a is empty, and is not written~%" (stl-reference self))
        (progn
          (unless (the closed?)
            (format *stream* "// ~a is not a closed solid: OpenSCAD shows it but cannot use it as one~%"
                    (stl-reference self)))
          (scad-write-polyhedron *stream* (the vertices) (the triangles)))))))


(define-lens (scad boolean-mesh)()
  :output-functions
  ((shape ()
    (format *stream* "~a() {~%"
            (ecase (the operation)
              (:union "union") (:difference "difference") (:intersection "intersection")))
    (dolist (operand (cons (the mesh) (ensure-list (the other-mesh))))
      (write-the-object operand operand))
    (format *stream* "}~%"))))
