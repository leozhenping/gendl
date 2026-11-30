;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; OpenSCAD output (geom-base/lenses/source/scad.lisp and
;;; mesh/source/scad-mesh.lisp): what each kind of object is written as.
;;; The test reads the text for the operators it should hold and counts
;;; them, so it does not depend on how a Lisp prints a number; that the
;;; solids OpenSCAD makes of these files are the ones Gendl meshes was
;;; checked by hand against OpenSCAD itself when the lens was written.
;;; Writing a boolean asks no engine, so every case runs everywhere.

(defun scad-test-text (object)
  (with-output-to-string (stream)
    (with-format (scad stream) (write-the-object object cad-output))))

(defun scad-test-count (word text)
  (let ((count 0) (start 0))
    (loop
      (let ((found (search word text :start2 start)))
        (if found
            (setq count (1+ count) start (+ found (length word)))
            (return count))))))

(defun scad-test-case (object &rest words-and-counts)
  "WORDS-AND-COUNTS is a word and how often OBJECT's text must hold it, by
turns.  :ok, or the words whose counts are wrong with what was found."
  (let ((text (scad-test-text object)) (wrong nil))
    (do ((rest words-and-counts (cddr rest)))
        ((null rest))
      (let ((found (scad-test-count (first rest) text)))
        (unless (= found (second rest)) (push (list (first rest) found) wrong))))
    (unless (and (= (count #\( text) (count #\) text))
                 (= (count #\[ text) (count #\] text))
                 (= (count #\{ text) (count #\} text)))
      (push :unbalanced wrong))
    (or (reverse wrong) :ok)))

(define-object scad-test-plate (base-object)
  :objects
  ((plate :type 'subtracted-mesh
          :mesh (the blank)
          :other-mesh (list-elements (the holes)))
   (knob :type 'sphere :radius 3 :center (translate (the center) :up 30)
         :display-controls (list :color :red)))
  :hidden-objects
  ((blank :type 'box :width 60 :length 10 :height 40)
   (holes :type 'cylinder
          :sequence (:size 3)
          :radius 4
          :length 12
          :center (translate (the center) :right (+ -18 (* 18 (the-child index)))))))

(define-object scad-writer-test ()

  :computed-slots
  ((regression-test-data
    (let ((pi-double (float pi 1d0)))
      (list
       :box (scad-test-case (make-object 'box :width 10 :length 20 :height 30)
                            "$fn = " 1 "multmatrix(" 1 "cube(" 1 "polyhedron(" 0)
       :cylinder (scad-test-case (make-object 'cylinder :radius 5 :length 20)
                                 "multmatrix(" 1 "cylinder(h = " 1 "polyhedron(" 0)
       :cone (scad-test-case (make-object 'cone :radius-1 6 :radius-2 2 :length 15)
                             "cylinder(h = " 1 "polyhedron(" 0)
       :tube (scad-test-case (make-object 'cylinder :radius 6 :inner-radius 4 :length 14)
                             "rotate_extrude() polygon(" 1 "cylinder(" 0 "polyhedron(" 0)
       :sphere (scad-test-case (make-object 'sphere :radius 9) "sphere(r = " 1 "difference()" 0)
       :hollow-sphere (scad-test-case (make-object 'sphere :radius 9 :inner-radius 7)
                                      "difference() { sphere(r = " 1 "sphere(r = " 2)
       :torus (scad-test-case (make-object 'torus :major-radius 12 :minor-radius 3)
                              "rotate_extrude() translate(" 1 "circle(r = " 1)
       :projection
       (scad-test-case (make-object 'global-polygon-projection
                                    :vertex-list (list (make-point 0 0 0) (make-point 10 0 0)
                                                       (make-point 10 5 0) (make-point 0 5 0))
                                    :projection-vector (make-vector 0 0 1) :projection-depth 3)
                       "linear_extrude(height = " 1 "polygon(" 1 "polyhedron(" 0)
       ;; half a cylinder has no OpenSCAD primitive: its mesh, as a polyhedron
       :partial (scad-test-case (make-object 'cylinder :radius 5 :length 20 :arc pi-double :closed? t)
                                "polyhedron(points = " 1 "cylinder(" 0 "is not a closed solid" 0)
       ;; an uncapped cylinder is a shell, and is written with a note that it is
       :open (scad-test-case (make-object 'cylinder :radius 5 :length 20 :top-cap? nil)
                             "polyhedron(points = " 1 "is not a closed solid" 1)
       ;; a mesh's faces are written the other way round, as OpenSCAD wants them
       :mesh (scad-test-case (make-object 'mesh-solid
                                          :vertices (vector (make-point 0 0 0) (make-point 4 0 0)
                                                            (make-point 0 4 0) (make-point 0 0 4))
                                          :triangles (vector (list 0 2 1) (list 0 1 3) (list 1 2 3) (list 0 3 2)))
                             "polyhedron(points = " 1 "[1, 2, 0]" 1 "[0, 2, 1]" 0)
       ;; a tree: a boolean written as OpenSCAD's own over its operands'
       ;; primitives, and a colored child beside it
       :tree (scad-test-case (make-object 'scad-test-plate)
                             "$fn = " 1 "difference() {" 1 "cube(" 1 "cylinder(h = " 3 "sphere(r = " 1
                             "color(" 1 "polyhedron(" 0))))))


(register-test-definition 'scad-writer-test)
