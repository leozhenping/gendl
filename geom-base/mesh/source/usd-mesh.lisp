;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

;; OpenUSD output of mesh-solid objects (companion to lenses/source/usd.lisp).
;; Uses the mesh-solid's exact vertices and triangles directly, transforming
;; vertices into the object's local frame so the parent Xform places it cleanly.

(define-lens (usd mesh-solid) ()
  :output-functions
  ((shape ()
    (let* ((verts (the vertices))
           (tris (the triangles)))
      (when (and (plusp (length verts)) (plusp (length tris)))
        (let* ((local-pts (map 'vector #'(lambda (pt) (the (global-to-local* pt))) verts))
               (counts (make-list (length tris) :initial-element 3))
               (indices (loop for tri across tris nconc (copy-list tri)))
               (dc (ignore-errors (the display-controls))))
          (usd-write-mesh-prim *stream* (format-slot %indent%) "Mesh"
                               local-pts counts indices self
                               :subdivision-scheme (usd-object-subdivision-scheme self)
                               :crease-indices (getf dc :crease-indices)
                               :crease-lengths (getf dc :crease-lengths)
                               :crease-sharpnesses (getf dc :crease-sharpnesses))))))))
