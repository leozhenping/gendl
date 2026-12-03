;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; OpenUSD (.usda and .usdz) inbound reader, exact omniSolid BrepArray
;;; round-trip, and SysML v2 digital-thread tests
;;; (geom-base/lenses/source/usd-read.lisp, usdz.lisp,
;;;  surf/lenses/source/usd-read.lisp, and smlib/source/usd-brep.lisp).
;;;
;;; Pure-CL parser, USDZ unpack, prototype reference, variant selection,
;;; mesh reconstruction, and SysML v2 subset tests run on every kernel
;;; (including vanilla/no-solids).  Exact BrepArray import cases run
;;; whenever both usd-brep-export-available? and usd-brep-import-available?
;;; are true, and step aside cleanly on older SMLib kernels (such as 8.11.0)
;;; or when GENDL_SOLIDS=none, using usd-test-with-solids from usd-writer.lisp.

(defun usd-reader-solid-metrics (solid)
  (multiple-value-bind (area vol) (the-object solid (precise-properties))
    (list :faces (length (list-elements (the-object solid faces)))
          :edges (length (list-elements (the-object solid edges)))
          :vertices (length (list-elements (the-object solid vertices)))
          :area area
          :volume vol)))

(defun usd-reader-exact-available? ()
  (and *geometry-kernel*
       (surf:usd-brep-export-available? *geometry-kernel*)
       (surf:usd-brep-import-available? *geometry-kernel*)
       t))

(defun usd-reader-check-brep-rt (solid &key (vol-tol 1d-5) (area-tol 1d-5) (up-axis :z))
  (let* ((ref (usd-reader-solid-metrics solid))
         (usda (usd-string solid :representation :both :up-axis up-axis))
         (res (surf:read-usd usda :string? t))
         (breps (getf res :breps))
         (meshes (getf res :meshes)))
    (cond
      ((null meshes) (list :no-meshes))
      ((not (usd-reader-exact-available?))
       ;; Older SMLib kernel (e.g., 8.11.0) without exact BrepArray C shims:
       ;; step aside cleanly while confirming mesh import still succeeded.
       :ok)
      ((/= (length breps) 1) (list :brep-count (length breps)))
      (t
       (let* ((imp (usd-reader-solid-metrics (first breps)))
              (ve (/ (abs (- (getf ref :volume) (getf imp :volume)))
                     (max 1d-12 (abs (getf ref :volume)))))
              (ae (/ (abs (- (getf ref :area) (getf imp :area)))
                     (max 1d-12 (abs (getf ref :area))))))
         (if (and (= (getf ref :faces) (getf imp :faces))
                  (= (getf ref :edges) (getf imp :edges))
                  (= (getf ref :vertices) (getf imp :vertices))
                  (<= ve vol-tol)
                  (<= ae area-tol))
             :ok
             (list :ref ref :imp imp :vol-err ve :area-err ae)))))))

(define-object usd-reader-assembly (base-object)
  :objects
  ((base-plate :type 'surf:box-solid
               :length 20 :width 12 :height 4)
   (boss :type 'surf:cylinder-solid
         :radius 3 :length 8
         :center (make-point 0 0 6)
         :orientation (alignment :rear (make-vector 0 0 1)
                                 :right (make-vector 1 0 0)))
   (cap :type 'surf:cone-solid
        :radius-1 3 :radius-2 1 :length 5
        :center (make-point 0 0 12)
        :orientation (alignment :rear (make-vector 0 0 1)
                                :right (make-vector 1 0 0)))))

(define-object usd-reader-test ()
  :computed-slots
  ((regression-test-data
    (let* ((asm (make-object 'usd-test-assembly))
           (asm-usda (usd-string asm))
           (asm-stage (geom-base:parse-usd-string asm-usda))
           (box-z (usd-string (make-object 'box :width 10 :length 20 :height 6)))
           (z-octets (geom-base::pack-usdz (list (cons "model.usda" box-z))))
           (var-small (make-object 'box :width 10 :length 10 :height 10 :display-controls '(:color :red)))
           (var-large (make-object 'box :width 20 :length 10 :height 15 :display-controls '(:color :blue)))
           (var-usda (usd-string var-small
                                 :variants (list (list "size" :default "small"
                                                       :choices (list (cons "small" var-small)
                                                                      (cons "large" var-large))))))
           (mesh-box (make-object 'box :width 10 :length 20 :height 6
                                       :center (make-point 5 -3 2)))
           (mesh-usda (usd-string mesh-box)))
      (list
       :parse-usda-stage
       (let ((prims (geom-base::usd-collect-prims asm-stage)))
         (if (and (string= (getf asm-stage :up-axis) "Z")
                  (numberp (getf asm-stage :meters-per-unit))
                  (> (length prims) 0))
             :ok
             (list :up-axis (getf asm-stage :up-axis)
                   :mpu (getf asm-stage :meters-per-unit)
                   :prim-count (length prims))))

       :parse-usdz-unpack
       (let* ((entries (geom-base:unpack-usdz z-octets))
              (root-text (geom-base:read-usdz-root-layer z-octets))
              (parsed (geom-base:usd-parse-usdz z-octets)))
         (if (and (= (length entries) 1)
                  (string= (caar entries) "model.usda")
                  (string= root-text box-z)
                  (getf parsed :prims))
             :ok
             (list :entries (length entries) :match (string= root-text box-z))))

       :prototype-references
       (let* ((meshes (geom-base::usd-collect-prims asm-stage :type "Mesh"))
              (gendl-attrs (geom-base::usd-extract-prefixed-attrs asm-stage "gendl:"))
              (has-bay (some #'(lambda (entry)
                                 (assoc "gendl:input_bay_width" (cdr entry) :test #'string=))
                             gendl-attrs)))
         (if (and (>= (length meshes) 3) has-bay)
             :ok
             (list :meshes (length meshes) :has-bay has-bay)))

       :variant-selections
       (let* ((stage (geom-base:parse-usd-string var-usda))
              (small-mesh (first (geom-base::usd-collect-prims stage :type "Mesh"
                                                               :variant-selections '(("size" . "small")))))
              (large-mesh (first (geom-base::usd-collect-prims stage :type "Mesh"
                                                               :variant-selections '(("size" . "large")))))
              (small-pts (and small-mesh (geom-base::%usd-attr-val small-mesh "points")))
              (large-pts (and large-mesh (geom-base::%usd-attr-val large-mesh "points"))))
         (if (and small-pts large-pts
                  (not (equalp small-pts large-pts)))
             :ok
             (list :small (length small-pts) :large (length large-pts))))

       :mesh-solid-roundtrip
       (let* ((stage (geom-base:parse-usd-string mesh-usda))
              (mnode (first (geom-base::usd-collect-prims stage :type "Mesh")))
              (msolid (and mnode (geom-base:usd-node-mesh-solid mnode))))
         (if (and msolid
                  (= (length (the-object msolid vertices)) 8)
                  (= (length (the-object msolid triangles)) 12))
             :ok
             (list :msolid msolid)))

       :sysml-v2-parser
       (let* ((src "package TestPkg {
  part def DemoPart {
    attribute length : Real = 40.0;
    attribute density : Real = 2.7;
  }
  requirement def MassLimit {
    attribute maxMass : Real = 50.0;
    require constraint { mass <= maxMass }
  }
}")
              (parsed (geom-base:parse-sysml-v2-subset src))
              (pass-ev (geom-base:sysml-v2-evaluate-requirements parsed '(("mass" . 35.0))))
              (fail-ev (geom-base:sysml-v2-evaluate-requirements parsed '(("mass" . 60.0)))))
         (if (and (string= (getf parsed :package) "TestPkg")
                  (= (length (getf parsed :parts)) 1)
                  (= (length (getf parsed :requirements)) 1)
                  (getf (first pass-ev) :pass?)
                  (not (getf (first fail-ev) :pass?)))
             :ok
             (list :parsed parsed :pass pass-ev :fail fail-ev)))

       :brep-box-roundtrip
       (usd-test-with-solids
         (usd-reader-check-brep-rt
          (make-object 'surf:box-solid :length 10 :width 6 :height 4
                       :center (make-point 3 -2 5)
                       :orientation (alignment :right (make-vector 1 1 0)
                                               :rear (make-vector 0 0 1)))))

       :brep-cylinder-roundtrip
       (usd-test-with-solids
         (usd-reader-check-brep-rt
          (make-object 'surf:cylinder-solid :radius 4 :length 12)))

       :brep-cone-roundtrip
       (usd-test-with-solids
         (usd-reader-check-brep-rt
          (make-object 'surf:cone-solid :radius-1 5 :radius-2 2 :length 10)))

       :brep-sphere-roundtrip
       (usd-test-with-solids
         (usd-reader-check-brep-rt
          (make-object 'surf:stitched-solid
                       :faces-in (list (make-object 'surf:spherical-surface :radius 5)))))

       :brep-torus-roundtrip
       (usd-test-with-solids
         (usd-reader-check-brep-rt
          (make-object 'surf:torus-solid :major-radius 10 :minor-radius 3)
          :vol-tol 1d-4 :area-tol 1d-4))

       :brep-boolean-roundtrip
       (usd-test-with-solids
         (let ((sub (make-object 'surf:subtracted-solid
                      :brep (make-object 'surf:box-solid :length 12 :width 12 :height 6)
                      :other-brep (make-object 'surf:cylinder-solid :radius 3 :length 10
                                               :orientation (alignment :rear (make-vector 0 0 1)
                                                                       :right (make-vector 1 0 0))))))
           (usd-reader-check-brep-rt sub)))

       :assembly-usdz-roundtrip
       (usd-test-with-solids
         (let* ((a (make-object 'usd-reader-assembly))
                (ref-vol (+ (abs (nth-value 1 (the-object a base-plate (precise-properties))))
                            (abs (nth-value 1 (the-object a boss (precise-properties))))
                            (abs (nth-value 1 (the-object a cap (precise-properties))))))
                (octets (usdz-octets a :representation :both :up-axis :y))
                (res (surf:read-usdz octets))
                (breps (getf res :breps))
                (meshes (getf res :meshes)))
           (cond
             ((/= (length meshes) 3) (list :meshes (length meshes)))
             ((not (usd-reader-exact-available?)) :ok)
             ((/= (length breps) 3) (list :breps (length breps)))
             (t
              (let* ((imp-vol (reduce #'+ breps
                                      :key #'(lambda (b)
                                               (abs (nth-value 1 (the-object b (precise-properties)))))))
                     (err (/ (abs (- ref-vol imp-vol)) (max 1d-12 (abs ref-vol)))))
                (if (<= err 1d-5) :ok (list :ref-vol ref-vol :imp-vol imp-vol :err err)))))))

       :sysml-v2-digital-thread
       (usd-test-with-solids
         (let* ((demo (surf:sysml-v2-usd-demo))
                (usda (getf demo :usda))
                (usdz (getf demo :usdz-octets))
                (std-eval (getf demo :standard-evaluation))
                (lt-eval (getf demo :lightweight-evaluation))
                (rt-err (getf demo :round-trip-rel-vol-err))
                (lt-rt (surf:read-usd usda :string? t
                                      :variant-selections '(("configuration" . "lightweight"))))
                (lt-brep (first (getf lt-rt :breps)))
                (lt-vol (getf demo :lightweight-volume))
                (lt-err (when (and lt-brep (plusp lt-vol))
                          (/ (abs (- (abs (nth-value 1 (the-object lt-brep (precise-properties))))
                                     lt-vol))
                             lt-vol))))
           (if (and (search "sysml:package = \"MountingBracketDigitalThread\"" usda)
                    (search "sysml:requirement_status = \"PASS\"" usda)
                    (nth-value 0 (verify-usdz-octets usdz))
                    (every #'(lambda (e) (getf e :pass?)) std-eval)
                    (every #'(lambda (e) (getf e :pass?)) lt-eval)
                    (or (not (usd-reader-exact-available?))
                        (and (numberp rt-err) (<= rt-err 1d-5)
                             (numberp lt-err) (<= lt-err 1d-5))))
               :ok
               (list :std-eval std-eval :lt-eval lt-eval
                     :rt-err rt-err :lt-err lt-err)))))))))

(register-test-definition 'usd-reader-test)
