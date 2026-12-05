;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

;; Closed triangle meshes as objects, and boolean operations on them.
;;
;; A mesh-solid is a solid given by its surface: a vector of vertices
;; and a vector of triangles, each three indices into the vertices,
;; counterclockwise seen from outside.  It answers polygons-for-ifs, so
;; every lens draws it (wireframe, hidden lines, X3D), write-mesh-stl
;; writes it, and it answers its volume and surface-area and a check of
;; whether it is closed.
;;
;;   meshed-object      any object Gendl can mesh, as one mesh-solid
;;   stl-file-mesh      a mesh-solid read from a binary STL file
;;   united-mesh        :mesh joined with :other-mesh
;;   subtracted-mesh    :mesh less :other-mesh
;;   intersected-mesh   what :mesh and :other-mesh have in common
;;
;; :mesh is an object; :other-mesh is an object or a list of objects.
;; An operand is anything Gendl can mesh as a closed solid -- a box, a
;; cylinder, a cone, a sphere, a torus, a projected polygon, an object
;; with such parts -- or a mesh-solid, the result of another boolean
;; among them, which is used as it is.  An operand that is not a mesh is
;; meshed at :sections facets a turn (*stl-sections* by default).
;;
;; The answers are facets, not exact surfaces: a sphere at 96 facets a
;; turn is about 0.2 percent short of a true sphere's volume, and the
;; results of booleans on curved parts are as near as their facets.
;;
;; The booleans themselves are done by an engine outside this file,
;; named in *mesh-boolean-engine*; the manifold-mesh system supplies
;; one.  Without an engine the three boolean objects signal
;; mesh-boolean-error when their mesh is asked for; everything else here
;; needs none.  An operand that is not closed is refused, with what the
;; check found, and so are operands of more than
;; *mesh-boolean-max-triangles* triangles together.

;; defvar: loading this file again over an image that has an engine keeps it.
(defvar *mesh-boolean-engine* nil
  "Function Designator or NIL. Mesh boolean engine callback, or `nil` when no engine is loaded. Called with an operation (`:union`, `:difference`, or `:intersection`) and a list of operands (each a list of `(vertices . triangles)` conses), returning `(values vertices triangles)`. Called with `:probe` and `nil` to test availability.")

(defparameter *mesh-boolean-max-triangles* 400000
  "Integer or NIL. Maximum combined triangle count permitted across all operands of one mesh boolean; `nil` disables the limit.")

(define-condition mesh-boolean-error (error)
  ((reason :initarg :reason :reader mesh-boolean-error-reason))
  (:documentation "Error Condition. Signaled when a mesh boolean operation fails, an operand is not a closed solid, operand triangles exceed `*mesh-boolean-max-triangles*`, or no mesh boolean engine is loaded.")
  (:report (lambda (condition stream)
             (format stream "Mesh boolean: ~a" (mesh-boolean-error-reason condition)))))

(defun mesh-boolean-error (control &rest arguments)
  "Void (Signals Error). Signal `mesh-boolean-error` with a reason formatted from CONTROL and ARGUMENTS."
  (error 'mesh-boolean-error :reason (apply #'format nil control arguments)))


;;
;; Meshes as data: a cons of vertices and triangles.
;;

(defun mesh-triangle-points (vertices triangle)
  (mapcar #'(lambda (index) (aref vertices index)) triangle))

(defun mesh-data-volume (vertices triangles)
  "The volume enclosed by TRIANGLES over VERTICES, positive when they
face outward."
  ;; Six times the volume is the sum over the triangles of p . (q x r),
  ;; written out here in the order dot-vectors and cross-vectors take, so
  ;; the sum is the same to the last bit, without a list and a vector
  ;; consed for every triangle (on a mesh of 800,000 triangles that cost
  ;; CCL over a second).
  (let ((six-volumes 0d0))
    (map nil #'(lambda (triangle)
                 (destructuring-bind (i j k) triangle
                   (let ((p (aref vertices i))
                         (q (aref vertices j))
                         (r (aref vertices k)))
                     (incf six-volumes
                           (+ (* (get-x p) (- (* (get-y q) (get-z r)) (* (get-y r) (get-z q))))
                              (* (get-y p) (- (* (get-x r) (get-z q)) (* (get-x q) (get-z r))))
                              (* (get-z p) (- (* (get-x q) (get-y r)) (* (get-x r) (get-y q)))))))))
         triangles)
    (/ six-volumes 6)))

(defun mesh-data-area (vertices triangles)
  "The area of TRIANGLES over VERTICES."
  (let ((twice-area 0d0))
    (map nil #'(lambda (triangle)
                 (destructuring-bind (p q r) (mesh-triangle-points vertices triangle)
                   (incf twice-area (length-vector (cross-vectors (subtract-vectors q p)
                                                                  (subtract-vectors r p))))))
         triangles)
    (/ twice-area 2)))

(defun mesh-data-check (vertices triangles)
  "stl-check's report of TRIANGLES over VERTICES, sizes and walls left out."
  (if (zerop (length triangles))
      (list :triangles 0 :shells 0 :closed-shells 0 :open-edges 0 :non-manifold-edges 0
            :conflicts 0 :volume 0)
      ;; stl-orient finds the shells, and how many triangles it had to
      ;; turn: the ones that face inward as the mesh was given.
      (multiple-value-bind (oriented shells shell-count turned conflicts)
          (stl-orient vertices (map 'list #'(lambda (triangle) (cons 0 triangle)) triangles))
        (declare (ignore shell-count))
        (stl-check oriented :vertices vertices :shells shells :flipped turned :conflicts conflicts
                            :build-volume nil :min-wall nil))))

(defun mesh-check-closed? (report)
  "True when REPORT (stl-check's) is of a mesh every edge of which joins
two triangles that agree, none of them facing inward."
  (and (plusp (getf report :triangles))
       (zerop (getf report :open-edges))
       (zerop (getf report :non-manifold-edges))
       (zerop (getf report :conflicts))
       (zerop (or (getf report :flipped) 0))))

(defun mesh-crease-lines (vertices triangles crease-angle)
  "The edges of the mesh worth drawing as lines, each a list of two
points: an edge with one triangle, and an edge whose two triangles turn
by more than CREASE-ANGLE.  A mesh with no such edge (a smooth one) is
drawn by all of its edges."
  (let ((edges (make-hash-table :test #'equal))
        (normals (map 'vector
                      #'(lambda (triangle)
                          (destructuring-bind (p q r) (mesh-triangle-points vertices triangle)
                            (let ((normal (cross-vectors (subtract-vectors q p) (subtract-vectors r p))))
                              (if (zerop (length-vector normal)) nil (unitize-vector normal)))))
                      triangles))
        (index -1))
    (map nil #'(lambda (triangle)
                 (incf index)
                 (destructuring-bind (a b c) triangle
                   (dolist (edge (list (cons a b) (cons b c) (cons c a)))
                     (push index (gethash (if (< (car edge) (cdr edge))
                                              edge
                                              (cons (cdr edge) (car edge)))
                                          edges)))))
         triangles)
    (let ((creases nil) (all nil))
      (maphash #'(lambda (edge faces)
                   (let ((line (list (aref vertices (car edge)) (aref vertices (cdr edge)))))
                     (push line all)
                     (when (or (/= (length faces) 2)
                               (let ((m (aref normals (first faces))) (n (aref normals (second faces))))
                                 (and m n (> (angle-between-vectors m n) crease-angle))))
                       (push line creases))))
               edges)
      (or creases all))))

(defun welded-object-mesh (objects sections)
  "OBJECTS' leaves meshed at SECTIONS facets a turn, welded and turned
outward (stl-mesh).  Values: the vertices, the triangles, and the check's
report."
  (multiple-value-bind (vertices triangles shells leaves report) (stl-mesh objects :sections sections)
    (declare (ignore shells leaves))
    (values (coerce vertices 'simple-vector)
            (map 'simple-vector #'rest triangles)
            report)))

(defun stl-file-mesh-data (file units-scale)
  "The mesh in the binary STL FILE, welded and turned outward, its
millimeters divided by UNITS-SCALE into model units.  Values: the
vertices and the triangles."
  (let* ((scale (/ 1d0 units-scale))
         (triangles (mapcar #'(lambda (triangle)
                                (mapcar #'(lambda (point) (scalar*vector scale point)) triangle))
                            (read-stl file))))
    (multiple-value-bind (vertices kept) (stl-weld (list (cons nil triangles)))
      (values (coerce vertices 'simple-vector)
              (map 'simple-vector #'rest (stl-orient vertices kept))))))

(defun operand-meshes (object sections)
  "OBJECT as an operand of a boolean: a list of meshes, one for each of
its leaves that has faces, which together are the solid.  A mesh-solid
is taken as it is.  Signals mesh-boolean-error for a part that is not a
closed solid, and for an operand with no faces at all."
  (let ((meshes nil))
    (dolist (leaf (if (typep object 'mesh-solid) (list object) (the-object object leaves)))
      (if (typep leaf 'mesh-solid)
          (progn
            (unless (the-object leaf closed?)
              (mesh-boolean-error "~a is not a closed solid: ~a"
                                  (stl-reference leaf) (stl-report-text (the-object leaf check))))
            (push (cons (the-object leaf vertices) (the-object leaf triangles)) meshes))
          (multiple-value-bind (vertices triangles report) (welded-object-mesh (list leaf) sections)
            (when (plusp (length triangles))
              (unless (mesh-check-closed? report)
                (mesh-boolean-error "~a does not mesh as a closed solid: ~a"
                                    (stl-reference leaf) (stl-report-text report)))
              (push (cons vertices triangles) meshes)))))
    (or (reverse meshes)
        (mesh-boolean-error "~a has no faces to mesh." (stl-reference object)))))

(defun mesh-boolean-available? ()
  "Boolean. Return true when a mesh boolean engine is loaded in `*mesh-boolean-engine*` and probes successfully."
  (and *mesh-boolean-engine*
       (ignore-errors (funcall *mesh-boolean-engine* :probe nil))
       t))

(defun mesh-boolean (operation objects &key (sections *stl-sections*))
  "Vector and Vector (Values). Perform boolean OPERATION (`:union`, `:difference`, or `:intersection`) on OBJECTS (meshing primitives at SECTIONS facets per turn), returning `(values vertices triangles)`. Signals `mesh-boolean-error` if any operand is not closed, exceeds `*mesh-boolean-max-triangles*`, or no engine is loaded."
  (let* ((operands (mapcar #'(lambda (object) (operand-meshes object sections)) objects))
         (count (let ((sum 0))
                  (dolist (operand operands sum)
                    (dolist (mesh operand) (incf sum (length (cdr mesh))))))))
    (when (and *mesh-boolean-max-triangles* (> count *mesh-boolean-max-triangles*))
      (mesh-boolean-error "the operands have ~d triangles between them, more than the ~d allowed ~
                           (*mesh-boolean-max-triangles*)."
                          count *mesh-boolean-max-triangles*))
    (unless *mesh-boolean-engine*
      (mesh-boolean-error "no engine is loaded (the manifold-mesh system supplies one)."))
    (funcall *mesh-boolean-engine* operation operands)))


;;
;; The objects.
;;

(define-object mesh-solid (ifs-output-mixin base-object)

  :documentation (:description "Solid. Closed triangle mesh solid in model coordinates, answering `polygons-for-ifs` for all lenses, `write-mesh-stl` for STL export, and usable as an operand of `united-mesh`, `subtracted-mesh`, and `intersected-mesh`.")

  :input-slots
  (("Vector of 3D Points. The vertices of the mesh." vertices (vector))

   ("Vector of Three-Integer Lists. Each triangle's vertex indices into `vertices`, counterclockwise seen from outside the solid." triangles (vector))

   ("Number. Angle threshold in radians above which adjacent triangles draw a crease edge; shading lenses treat smaller angles as smooth. Defaults to thirty degrees." crease-angle (float (/ pi 6) 1d0)))

  :computed-slots
  ((polygons-for-ifs (let ((vertices (the vertices)))
                       (map 'list #'(lambda (triangle) (mesh-triangle-points vertices triangle))
                            (the triangles))))

   ("Integer. The number of triangles." triangle-count (length (the triangles)))

   ("Number. The volume the mesh encloses." volume (mesh-data-volume (the vertices) (the triangles)))

   ("Number. The area of the mesh." surface-area (mesh-data-area (the vertices) (the triangles)))

   ("Plist. Result of `stl-check` on the mesh (`:triangles`, `:shells`, `:closed-shells`, `:open-edges`, `:non-manifold-edges`, and related metrics)." check (mesh-data-check (the vertices) (the triangles)))

   ("Boolean. True when every edge of the mesh joins exactly two triangles that agree
which way they face." closed? (mesh-check-closed? (the check)))

   ("Integer. The number of separate shells in the mesh." shell-count (getf (the check) :shells))

   (bounding-box (if (plusp (length (the vertices)))
                     (bounding-box-from-points (coerce (the vertices) 'list))
                     (list (the center) (the center))))

   (%lines-to-draw% (mesh-crease-lines (the vertices) (the triangles) (the crease-angle)))))


(define-object meshed-object (mesh-solid)

  :documentation (:description "Mesh Solid. Any meshable object or list of objects converted into a single `mesh-solid` with welded, outward-oriented faces; overlapping parts remain separate shells until joined with `united-mesh`.")

  :input-slots
  (("GDL Object or List of GDL Objects. What to mesh." object)

   ("Integer. Facets around a full circle for cylinders, cones, spheres, and tori. Default is `*stl-sections*`." sections *stl-sections*))

  :computed-slots
  ((%mesh% (multiple-value-list (welded-object-mesh (ensure-list (the object)) (the sections))))
   (vertices (first (the %mesh%)))
   (triangles (second (the %mesh%)))))


(define-object stl-file-mesh (mesh-solid)

  :documentation (:description "Mesh Solid. A `mesh-solid` loaded from a binary STL file, welded and oriented outward.")

  :input-slots
  (("String or Pathname. The binary STL file." file)

   ("Number. Millimeters per model unit by which file coordinates are divided. Default is 1 (reads STL millimeters directly)." units-scale 1))

  :computed-slots
  ((%mesh% (multiple-value-list (stl-file-mesh-data (the file) (the units-scale))))
   (vertices (first (the %mesh%)))
   (triangles (second (the %mesh%)))))


(define-object boolean-mesh (mesh-solid)

  :documentation (:description "Mesh Solid. Base class for boolean operations on closed solids (`united-mesh`, `subtracted-mesh`, `intersected-mesh`). Requires a mesh boolean engine (such as `manifold-mesh`); signals `mesh-boolean-error` without one, when an operand is not closed, or when operand triangles exceed `*mesh-boolean-max-triangles*`.")

  :input-slots
  (("GDL Object. The first operand: any closed solid Gendl can mesh, or a `mesh-solid`." mesh)

   ("GDL Object or List of GDL Objects. The other operands." other-mesh nil)

   ("Keyword. Boolean operation: `:union`, `:difference`, or `:intersection`." operation :union)

   ("Integer. Facets around a full circle for operands not already meshes. Default is `*stl-sections*`." sections *stl-sections*))

  :computed-slots
  ((%mesh% (multiple-value-list
            (mesh-boolean (the operation) (cons (the mesh) (ensure-list (the other-mesh)))
                          :sections (the sections))))
   (vertices (first (the %mesh%)))
   (triangles (second (the %mesh%)))))


(define-object united-mesh (boolean-mesh)
  :documentation (:description "Mesh Solid. Boolean union joining `:mesh` and `:other-mesh` (one object or a list) into a single closed `mesh-solid`.")
  :computed-slots ((operation :union)))

(define-object subtracted-mesh (boolean-mesh)
  :documentation (:description "Mesh Solid. Boolean difference subtracting `:other-mesh` (one object or a list) from `:mesh` as a closed `mesh-solid`.")
  :computed-slots ((operation :difference)))

(define-object intersected-mesh (boolean-mesh)
  :documentation (:description "Mesh Solid. Boolean intersection keeping the common volume of `:mesh` and `:other-mesh` (one object or a list) as a closed `mesh-solid`.")
  :computed-slots ((operation :intersection)))
