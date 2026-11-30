;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; Meshes as objects and booleans on them (geom-base/mesh/source/
;;; mesh-solid.lisp, manifold-mesh).  The test judges for itself and
;;; answers :ok or what it got, as stl-mesh-test does.
;;;
;;; The first cases need no engine: an object as a mesh-solid, an STL file
;;; read back as one, what a mesh draws, and the two refusals that come
;;; before the engine is asked (an operand that is not closed, operands
;;; over the size limit).
;;;
;;; The rest ask the engine, where there is one.  A Lisp with no engine
;;; (Gendl loaded as a library with no Manifold on the machine) answers
;;; :ok for them unasked, so one seed serves both; a place that is MEANT
;;; to have the engine says so in its environment (GENDL_MESH_BOOLEANS,
;;; which the Gendl images set to "manifold"), and there a missing engine
;;; is the failure :engine-missing.

(defparameter *mesh-test-pi* (float pi 1d0)
  "Pi as a double: ECL's own pi is a long float.")

(defun mesh-test-close? (got want fraction)
  (< (abs (- got want)) (* fraction (max 1 (abs want)))))

(defun mesh-test-engine-expected? ()
  (let ((said (ignore-errors (uiop:getenv "GENDL_MESH_BOOLEANS"))))
    (and said (plusp (length said)) (not (member said '("false" "none" "0" "nil") :test #'string-equal)))))

(defmacro mesh-test-with-engine (&body body)
  "BODY's answer where the engine can work; :ok where there is none and
none is expected; :engine-missing where one is expected."
  `(cond ((mesh-boolean-available?) (progn ,@body))
         ((mesh-test-engine-expected?) :engine-missing)
         (t :ok)))

(defun mesh-test-refused (thunk)
  ":refused when THUNK signals mesh-boolean-error, else what it answered."
  (handler-case (list :not-refused (funcall thunk))
    (mesh-boolean-error () :refused)))

(define-object mesh-test-plate (base-object)
  :input-slots ((hole-radius 2))
  :objects
  ((plate :type 'subtracted-mesh
          :mesh (the blank)
          :other-mesh (list-elements (the holes))))
  :hidden-objects
  ((blank :type 'box :width 100 :length 10 :height 60)
   (holes :type 'cylinder
          :sequence (:size 4)
          :radius (the hole-radius)
          :length 12
          :center (translate (the center) :right (+ -30 (* 20 (the-child index)))))))

(defun mesh-test-plate-volume (radius)
  (- 60000 (* 4 *mesh-test-pi* radius radius 10)))

(define-object mesh-booleans-test ()

  :computed-slots
  ((regression-test-data
    (let ((box-a (make-object 'box :width 10 :length 10 :height 10))
          (box-b (make-object 'box :width 10 :length 10 :height 10 :center (make-point 5 0 0))))
      (list
       ;;
       ;; No engine needed.
       ;;
       :meshed-box
       (let ((mesh (make-object 'meshed-object :object (make-object 'box :width 10 :length 20 :height 30))))
         (if (and (the-object mesh closed?) (= (the-object mesh shell-count) 1)
                  (= (the-object mesh triangle-count) 12)
                  (mesh-test-close? (the-object mesh volume) 6000 1d-9)
                  (mesh-test-close? (the-object mesh surface-area) 2200 1d-9))
             :ok
             (list :wrong (the-object mesh closed?) (the-object mesh triangle-count)
                   (the-object mesh volume) (the-object mesh surface-area))))
       :meshed-sphere
       (let ((mesh (make-object 'meshed-object :object (make-object 'sphere :radius 10))))
         (if (and (the-object mesh closed?)
                  (mesh-test-close? (the-object mesh volume) (* 4/3 *mesh-test-pi* 1000) 0.005))
             :ok
             (list :wrong (the-object mesh closed?) (the-object mesh volume))))
       :draws
       (let ((mesh (make-object 'meshed-object :object box-a)))
         ;; a box's twelve edges, not its faces' diagonals; its triangles as polygons
         (if (and (= (length (the-object mesh %lines-to-draw%)) 12)
                  (= (length (the-object mesh polygons-for-ifs)) 12)
                  (every #'(lambda (got want) (mesh-test-close? got want 1d-9))
                         (coerce (first (the-object mesh bounding-box)) 'list) '(-5 -5 -5)))
             :ok
             (list :wrong (length (the-object mesh %lines-to-draw%)) (the-object mesh bounding-box))))
       :stl-file
       (let ((file (glisp:temporary-file)))
         (unwind-protect
              (progn
                (write-mesh-stl (list (make-object 'box :width 10 :length 20 :height 30)) file :units-scale 25.4)
                (let ((mesh (make-object 'stl-file-mesh :file file :units-scale 25.4)))
                  (if (and (the-object mesh closed?) (mesh-test-close? (the-object mesh volume) 6000 1d-5))
                      :ok
                      (list :wrong (the-object mesh closed?) (the-object mesh volume)))))
           (ignore-errors (delete-file file))))
       :open-operand
       (mesh-test-refused
        #'(lambda ()
            (the-object (make-object 'united-mesh
                                     :mesh (make-object 'mesh-solid
                                                        :vertices (vector (make-point 0 0 0) (make-point 1 0 0)
                                                                          (make-point 0 1 0))
                                                        :triangles (vector (list 0 1 2)))
                                     :other-mesh box-a)
                        volume)))
       :too-large
       (let ((*mesh-boolean-max-triangles* 10))
         (mesh-test-refused
          #'(lambda () (the-object (make-object 'united-mesh :mesh box-a :other-mesh box-b) volume))))
       ;;
       ;; The engine.
       ;;
       :union
       (mesh-test-with-engine
         (let ((mesh (make-object 'united-mesh :mesh box-a :other-mesh box-b)))
           (if (and (the-object mesh closed?) (= (the-object mesh shell-count) 1)
                    (mesh-test-close? (the-object mesh volume) 1500 1d-9))
               :ok
               (list :wrong (the-object mesh closed?) (the-object mesh volume)))))
       :intersection
       (mesh-test-with-engine
         (let ((mesh (make-object 'intersected-mesh :mesh box-a :other-mesh box-b)))
           (if (and (the-object mesh closed?) (mesh-test-close? (the-object mesh volume) 500 1d-9))
               :ok
               (list :wrong (the-object mesh closed?) (the-object mesh volume)))))
       :difference
       (mesh-test-with-engine
         (let ((mesh (make-object 'subtracted-mesh :mesh box-a :other-mesh box-b)))
           (if (and (the-object mesh closed?) (mesh-test-close? (the-object mesh volume) 500 1d-9))
               :ok
               (list :wrong (the-object mesh closed?) (the-object mesh volume)))))
       :nested
       ;; a result is an operand: the union less the common part, two pieces
       (mesh-test-with-engine
         (let ((mesh (make-object 'subtracted-mesh
                                  :mesh (make-object 'united-mesh :mesh box-a :other-mesh box-b)
                                  :other-mesh (make-object 'intersected-mesh :mesh box-a :other-mesh box-b))))
           (if (and (the-object mesh closed?) (= (the-object mesh shell-count) 2)
                    (mesh-test-close? (the-object mesh volume) 1000 1d-9))
               :ok
               (list :wrong (the-object mesh shell-count) (the-object mesh volume)))))
       :spheres
       ;; whatever the facets, the union and the common part of two solids
       ;; hold the two solids' volume between them
       (mesh-test-with-engine
         (let* ((a (make-object 'sphere :radius 10))
                (b (make-object 'sphere :radius 10 :center (make-point 7 0 0)))
                (one (the-object (make-object 'meshed-object :object a) volume))
                (union (the-object (make-object 'united-mesh :mesh a :other-mesh b) volume))
                (common (the-object (make-object 'intersected-mesh :mesh a :other-mesh b) volume)))
           (if (mesh-test-close? (+ union common) (* 2 one) 1d-6)
               :ok
               (list :wrong one union common))))
       :holes
       ;; a plate less a sequence of four cylinders, then with larger ones
       (mesh-test-with-engine
         (let* ((model (make-object 'mesh-test-plate))
                (before (the-object model plate volume))
                (closed? (the-object model plate closed?))
                (after (let ((gdl::*notify-cons* nil))
                         (the-object model (set-slot! :hole-radius 3))
                         (the-object model plate volume))))
           (if (and closed?
                    (mesh-test-close? before (mesh-test-plate-volume 2) 0.001)
                    (mesh-test-close? after (mesh-test-plate-volume 3) 0.001)
                    (< after before))
               :ok
               (list :wrong closed? before after))))
       :hollow-torus
       ;; a hollow torus is a closed solid with a cavity; the half of it on one
       ;; side of a plane through its axis is half its volume
       (mesh-test-with-engine
         (let* ((torus (make-object 'torus :major-radius 12 :minor-radius 3 :inner-minor-radius 2))
                (whole (the-object (make-object 'meshed-object :object torus) volume))
                (half (make-object 'intersected-mesh
                                   :mesh torus
                                   :other-mesh (make-object 'box :width 40 :length 40 :height 40
                                                                 :center (make-point 20 0 0)))))
           (if (and (the-object half closed?)
                    (mesh-test-close? whole (* 2 *mesh-test-pi* *mesh-test-pi* 12 5) 0.005)
                    (mesh-test-close? (the-object half volume) (/ whole 2) 1d-6))
               :ok
               (list :wrong (the-object half closed?) whole (the-object half volume)))))
       :stl-of-result
       ;; a result written as STL and read back is the same closed solid
       (mesh-test-with-engine
         (let* ((mesh (make-object 'subtracted-mesh :mesh box-a
                                                    :other-mesh (make-object 'cylinder :radius 2 :length 12)))
                (report (stl-check (read-stl (stl-octets (list mesh))))))
           (if (and (= (getf report :closed-shells) 1) (zerop (getf report :open-edges))
                    (mesh-test-close? (getf report :volume) (the-object mesh volume) 1d-5))
               :ok
               (list :wrong (getf report :closed-shells) (getf report :volume) (the-object mesh volume))))))))))


(register-test-definition 'mesh-booleans-test)
