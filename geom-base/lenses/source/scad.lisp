;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

;; OpenSCAD output.
;;
;;   (with-format (scad "/tmp/part.scad") (write-the-object part cad-output))
;;
;; The tree is written as nested groups, each in its object's color, with
;; the object's place in the tree in a comment.  A leaf is written as
;; OpenSCAD's own primitive, placed by a multmatrix made from the object's
;; center and orientation, where OpenSCAD has one that says the same
;; solid:
;;
;;   box                         cube
;;   cylinder, cone              cylinder; a hollow one, rotate_extrude of
;;                               its wall's section
;;   sphere                      sphere; a hollow one, the difference of two
;;   torus                       rotate_extrude of a circle; a hollow one,
;;                               of a ring
;;   global-polygon-projection   linear_extrude of the polygon, when the
;;                               outline is flat and square to the
;;                               projection
;;
;; all of them for a full turn; the mesh booleans (united-mesh,
;; subtracted-mesh, intersected-mesh) as union, difference and
;; intersection over their operands written the same way, so the file is
;; OpenSCAD's own program for the part; and anything else -- a partial
;; cylinder, sphere or torus, a mesh-solid, any object that meshes -- as
;; a polyhedron of its mesh at *stl-sections* facets a turn.  One $fn at
;; the top gives the primitives the same facets; change it there.
;;
;; What OpenSCAD cannot say is not written exactly: an open shell (an
;; uncapped cylinder, a surface) goes out as a polyhedron with a comment
;; saying it is not a solid, and curves, lines, points and text go out as
;; a comment only.

(define-format scad (base-format)
  :documentation
  (:description "OpenSCAD Format. Emits nested OpenSCAD groups with primitive solid mappings (`box` as `cube`, `cylinder`/`cone` as `cylinder`/`rotate_extrude`, `sphere`, `torus`, `global-polygon-projection` as `linear_extrude`), CSG operators for `united-mesh`/`subtracted-mesh`/`intersected-mesh`, and `polyhedron` meshes."))

(defparameter *scad-path*
  (cond ((member :macosx *features*)
	 "/Applications/OpenSCAD.app/Contents/MacOS/OpenSCAD")
	((member :windows *features*)
	 "c:/program files/openscad/openscad.exe")
	(t (find-if #'probe-file '("/usr/bin/openscad" "/usr/local/bin/openscad"))))
  "String or nil. Where the OpenSCAD program is, for scad-to-png.")


(defun scad-to-png (scad-file &key
				(png-file (make-pathname :type "png"
							 :defaults scad-file))
				camera-point
				center-point
				image-width
				image-height
				(projection :ortho))
  "Pathname. Run OpenSCAD on SCAD-FILE to render PNG-FILE. Starts an external process and waits for it, so use interactively rather than in request handlers."
  (unless (and *scad-path* (probe-file *scad-path*))
    (error "OpenSCAD executable not found at ~s. Please set geom-base::*scad-path*.~%"
	   *scad-path*))

  (uiop:run-program (remove nil
			    (list *scad-path*
				  "--preview=throwntogether"
				  "-o"
				  (namestring png-file)
				  (when (and camera-point center-point)
				    (format nil "--camera=eye~a,~a,~a,center~a,~a,~a"
					    (get-x camera-point)
					    (get-y camera-point)
					    (get-z camera-point)
					    (get-x center-point)
					    (get-y center-point)
					    (get-z center-point)))
				  (when (and image-width image-height)
				    (format nil "--imgsize=~a,~a" image-width image-height))
				  (when projection
				    (format nil "--projection=~a"
					    (ecase projection
					      (:ortho "o")
					      (:perspective "p"))))
				  (namestring (translate-logical-pathname scad-file)))))
  png-file)


;;
;; Text.
;;

(defun scad-number (number)
  "NUMBER as OpenSCAD reads it: digits, no exponent marker of Lisp's."
  (let ((number (coerce number 'double-float)))
    (if (< (abs number) 1d-12)
        "0"
        (string-right-trim "." (format nil "~f" number)))))

(defun scad-vector (numbers)
  (format nil "[~{~a~^, ~}]" (map 'list #'scad-number numbers)))

(defun scad-multmatrix (x y z origin)
  "The multmatrix that takes OpenSCAD's x, y and z axes to the vectors X,
Y and Z and its origin to the point ORIGIN."
  (format nil "multmatrix([~{~a~^, ~}, [0, 0, 0, 1]])"
          (mapcar #'(lambda (k) (scad-vector (list (aref x k) (aref y k) (aref z k) (aref origin k))))
                  '(0 1 2))))

(defun scad-object-frame (object)
  "The multmatrix of OBJECT's own frame: x its right, y its rear, z its top,
the origin its center."
  (scad-multmatrix (the-object object (face-normal-vector :right))
                   (the-object object (face-normal-vector :rear))
                   (the-object object (face-normal-vector :top))
                   (the-object object center)))

(defun scad-write-polyhedron (stream vertices triangles)
  "TRIANGLES over VERTICES as a polyhedron.  OpenSCAD wants a face's
points clockwise seen from outside, the other way from STL."
  (format stream "polyhedron(points = [~{~a~^, ~}], faces = [~{[~{~d~^, ~}]~^, ~}], convexity = 10);~%"
          (map 'list #'scad-vector vertices)
          (map 'list #'reverse triangles)))

(defun scad-write-mesh (stream object)
  "OBJECT as a polyhedron of its mesh; a comment where it has no faces,
and one before the polyhedron where the mesh is not a closed solid."
  (multiple-value-bind (vertices triangles report) (welded-object-mesh (list object) *stl-sections*)
    (cond ((zerop (length triangles))
           (format stream "// ~a has no faces, and is not written~%" (stl-reference object)))
          (t (unless (mesh-check-closed? report)
               (format stream "// ~a is not a closed solid: OpenSCAD shows it but cannot use it as one~%"
                       (stl-reference object)))
             (scad-write-polyhedron stream vertices triangles)))))


;;
;; The primitives.
;;

(defun scad-full-turn? (object)
  (near-to? (the-object object arc) 2pi))

(defun scad-write-cylinder (stream cylinder)
  "CYLINDER (or a cone) of a full turn: OpenSCAD's cylinder from one end
to the other, or for a hollow one its wall's section turned about the
axis."
  (let* ((start (the-object cylinder (end-arcs 0) center))
         (end (the-object cylinder (end-arcs 1) center))
         (height (3d-distance start end))
         (z (unitize-vector (subtract-vectors end start)))
         (x (the-object cylinder (face-normal-vector :top)))
         (y (cross-vectors z x))
         (start-radius (the-object cylinder (end-arcs 0) radius))
         (end-radius (the-object cylinder (end-arcs 1) radius)))
    (format stream "~a " (scad-multmatrix x y z start))
    (if (the-object cylinder hollow?)
        (let ((inner (the-object cylinder inner-cylinder)))
          (format stream "rotate_extrude() polygon([~{~a~^, ~}]);~%"
                  (mapcar #'scad-vector
                          (list (list (the-object inner (end-arcs 0) radius) 0)
                                (list start-radius 0)
                                (list end-radius height)
                                (list (the-object inner (end-arcs 1) radius) height)))))
        (format stream "cylinder(h = ~a, r1 = ~a, r2 = ~a);~%"
                (scad-number height) (scad-number start-radius) (scad-number end-radius)))))

(defun scad-flat-outline (projection)
  "For a global-polygon-projection whose outline is flat and square to
its projection: a list of the frame's x, y and z vectors, its origin, and
the outline's points in that frame as (x y) lists.  Nil for any other."
  (let* ((points (let ((points (the-object projection vertex-list)))
                   (if (and (rest points)
                            (coincident-point? (first points) (lastcar points)))
                       (butlast points)
                       points)))
         (direction (the-object projection projection-vector)))
    (when (and (>= (length points) 3) (not (zerop (length-vector direction))))
      (let* ((z (unitize-vector direction))
             (origin (first points))
             (along (subtract-vectors (second points) origin)))
        (when (and (every #'(lambda (point)
                              (near-to? (dot-vectors (subtract-vectors point origin) z) 0))
                          points)
                   (not (zerop (length-vector along))))
          (let* ((x (unitize-vector along))
                 (y (cross-vectors z x)))
            (list x y z origin
                  (mapcar #'(lambda (point)
                              (let ((offset (subtract-vectors point origin)))
                                (list (dot-vectors offset x) (dot-vectors offset y))))
                          points))))))))


;;
;; The lenses.
;;

(define-lens (scad base-object)()
  :output-functions
  ((transform ())

   (rgb-color
    ()
    ;; an object given no color is left to OpenSCAD's own
    (when (getf (the display-controls) :color)
      (let ((decimal (lookup-color (getf (the display-controls) :color)
                                   :format :decimal))
            (transparency (getf (the display-controls) :transparency)))
        (format *stream* "~&color(~a)~%"
                (scad-vector (list (svref decimal 0) (svref decimal 1) (svref decimal 2)
                                   (- 1 (or transparency 0))))))))

   (cad-output
    ()
    (format *stream* "// Written by Gendl.  $fn is the facets of a full turn.~%$fn = ~d;~%" *stl-sections*)
    (write-the (cad-output-tree)))

   (cad-output-tree
    ()
    (format *stream* "~&// ~a~%" (stl-reference self))
    (write-the rgb-color)
    (format *stream* "~&{~%")
    (if (null (the children))
	(write-the shape)
	(mapc #'(lambda(child)
		  (write-the-object child cad-output-tree))
	      (the children)))
    (format *stream* "~&}~%"))

   ;; an object as one solid, as an operand of a boolean is: itself, or
   ;; its leaves together
   (operand
    ()
    (if (null (the children))
        (write-the shape)
        (progn (format *stream* "union() {~%")
               (dolist (leaf (the leaves)) (write-the-object leaf shape))
               (format *stream* "}~%"))))

   ;; any object that has no shape of its own below: its mesh
   (shape () (scad-write-mesh *stream* self))))


(define-lens (scad box)()
  :output-functions
  ((shape ()
    (format *stream* "~a cube(~a, center = true);~%"
            (scad-object-frame self)
            (scad-vector (list (the width) (the length) (the height)))))))


(define-lens (scad cylinder)()
  :output-functions
  ((shape ()
    (if (and (scad-full-turn? self)
             (not (the inner?))
             (or (the hollow?) (and (the top-cap?) (the bottom-cap?))))
        (scad-write-cylinder *stream* self)
        (scad-write-mesh *stream* self)))))


(define-lens (scad sphere)()
  :output-functions
  ((shape ()
    (if (and (near-to? (the start-horizontal-arc) 0)
             (near-to? (the end-horizontal-arc) 2pi)
             (near-to? (the start-vertical-arc) (- pi/2))
             (near-to? (the end-vertical-arc) pi/2))
        (let ((frame (scad-object-frame self)))
          (if (the inner-radius)
              (format *stream* "~a difference() { sphere(r = ~a); sphere(r = ~a); }~%"
                      frame (scad-number (the radius)) (scad-number (the inner-radius)))
              (format *stream* "~a sphere(r = ~a);~%" frame (scad-number (the radius)))))
        (scad-write-mesh *stream* self)))))


(define-lens (scad torus)()
  :output-functions
  ((shape ()
    (if (scad-full-turn? self)
        (format *stream* "~a rotate_extrude() translate([~a, 0]) ~a~%"
                (scad-object-frame self)
                (scad-number (the major-radius))
                (if (the inner-minor-radius)
                    (format nil "difference() { circle(r = ~a); circle(r = ~a); }"
                            (scad-number (the minor-radius)) (scad-number (the inner-minor-radius)))
                    (format nil "circle(r = ~a);" (scad-number (the minor-radius)))))
        (scad-write-mesh *stream* self)))))


(define-lens (scad global-polygon-projection)()
  :output-functions
  ((shape ()
    (let ((outline (scad-flat-outline self)))
      (if outline
          (destructuring-bind (x y z origin points) outline
            (let* ((depth (the projection-depth))
                   (base (ecase (the offset)
                           (:up origin)
                           (:down (translate-along-vector origin z (- depth)))
                           (:center (translate-along-vector origin z (- (half depth)))))))
              (format *stream* "~a linear_extrude(height = ~a) polygon([~{~a~^, ~}]);~%"
                      (scad-multmatrix x y z base) (scad-number depth)
                      (mapcar #'scad-vector points))))
          (scad-write-mesh *stream* self))))))
