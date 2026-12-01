;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; A face that is not convex is said to be so in the X3D the
;;; ifs-output-mixin lens writes (geom-base/lenses/source/x3d.lisp): X3D
;;; takes every polygon of an IndexedFaceSet as convex unless told, and a
;;; viewer that believes it (X_ITE) fans the face into slivers from one
;;; vertex -- a gear's end face drew as a fan of triangles over its teeth.
;;; A polygon projection of a notched outline is written convex="FALSE";
;;; one of a rectangle, and a cylinder, are written as before, with no
;;; convex attribute.  The test judges for itself and answers :ok or what it
;;; got.

(defun x3d-faces-shape (object)
  "The X3D the lens writes for OBJECT's shape."
  (with-output-to-string (s)
    (with-format (x3d s) (write-the-object object shape))))

(defun x3d-faces-projection (points)
  (make-object 'global-polygon-projection
               :vertex-list (mapcar #'(lambda (xy) (make-point (first xy) (second xy) 0)) points)
               :projection-vector (make-vector 0 0 1) :projection-depth 2))

(define-object x3d-faces-test ()

  :computed-slots
  ((regression-test-data
    (let ((notched (x3d-faces-shape (x3d-faces-projection '((0 0) (10 0) (10 10) (6 10) (5 3) (4 10) (0 10) (0 0)))))
          (rectangle (x3d-faces-shape (x3d-faces-projection '((0 0) (10 0) (10 5) (0 5) (0 0)))))
          (cylinder (x3d-faces-shape (make-object 'cylinder :radius 3 :length 10))))
      (list
       :notched-outline (if (search "convex=\"FALSE\"" notched) :ok (list :wrong :not-marked))
       :rectangle (if (search "convex" rectangle) (list :wrong :marked) :ok)
       :cylinder (if (search "convex" cylinder) (list :wrong :marked) :ok)
       :convex-polygon-p
       (let ((square (list (make-point 0 0 0) (make-point 1 0 0) (make-point 1 1 0) (make-point 0 1 0)))
             (ell (list (make-point 0 0 0) (make-point 2 0 0) (make-point 2 1 0) (make-point 1 1 0)
                        (make-point 1 2 0) (make-point 0 2 0)))
             (triangle (list (make-point 0 0 0) (make-point 1 0 0) (make-point 0 1 0))))
         (if (and (geom-base::convex-polygon-p square)
                  (geom-base::convex-polygon-p (reverse square))
                  (not (geom-base::convex-polygon-p ell))
                  (geom-base::convex-polygon-p triangle))
             :ok
             (list :wrong (mapcar #'geom-base::convex-polygon-p (list square ell triangle))))))))))


(register-test-definition 'x3d-faces-test)
