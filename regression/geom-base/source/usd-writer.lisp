;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; OpenUSD (.usda and .usdz) output lens tests
;;; (geom-base/lenses/source/usd.lisp, usdz.lisp, mesh/source/usd-mesh.lisp,
;;; and surf/lenses/source/usd.lisp).
;;;
;;; The test judges for itself and answers :ok or what it got, as
;;; mesh-booleans-test and writers-kernel-test do.  Most cases need
;;; nothing but Gendl.  The cases that write a solid need a kernel with
;;; solids (the SMLib kernel of the smlib system): a process without one
;;; answers :ok for them unasked, so one seed serves both, and a place that
;;; is MEANT to have that kernel (GENDL_SOLIDS, which the Gendl images set
;;; to "smlib") answers :kernel-missing.  The mesh boolean case stands
;;; aside the same way where there is no engine (mesh-test-with-engine,
;;; mesh-booleans.lisp).

(defun usd-test-solids-kernel? ()
  "Whether this process's geometry kernel makes solids: the kernels that
write files are the ones that do."
  (and *geometry-kernel* (surf:kernel-writes-files-p *geometry-kernel*) t))

(defun usd-test-solids-expected? ()
  (let ((said (ignore-errors (uiop:getenv "GENDL_SOLIDS"))))
    (and said (plusp (length said)) (not (member said '("false" "none" "0" "nil") :test #'string-equal)))))

(defmacro usd-test-with-solids (&body body)
  "BODY's answer where the kernel makes solids; :ok where it does not and
none is expected; :kernel-missing where one is expected."
  `(cond ((usd-test-solids-kernel?) (progn ,@body))
         ((usd-test-solids-expected?) :kernel-missing)
         (t :ok)))

(defun usd-test-count (needle haystack)
  (let ((count 0) (start 0))
    (loop
      (let ((found (search needle haystack :start2 start)))
        (if found
            (setq count (1+ count) start (+ found (length needle)))
            (return count))))))

(defun usd-test-check (text &rest needles-and-min-counts)
  "Verify balanced delimiters and required substring counts in TEXT.
Each pair in NEEDLES-AND-MIN-COUNTS is (substring expected-count), or
(substring (:>= n)) for at-least checks."
  (let ((wrong nil))
    (do ((rest needles-and-min-counts (cddr rest)))
        ((null rest))
      (let* ((needle (first rest))
             (spec (second rest))
             (found (usd-test-count needle text)))
        (cond ((and (consp spec) (eq (first spec) :>=))
               (unless (>= found (second spec))
                 (push (list needle :found found :need spec) wrong)))
              (t
               (unless (= found spec)
                 (push (list needle :found found :expected spec) wrong))))))
    (unless (and (= (count #\( text) (count #\) text))
                 (= (count #\[ text) (count #\] text))
                 (= (count #\{ text) (count #\} text)))
      (push :unbalanced wrong))
    (or (reverse wrong) :ok)))

(define-object usd-test-roller (box)
  :input-slots
  ((width 8) (length 40) (height 8)
   (usd-prototype-key "RollerUnit")
   (usd-part-number "PN-ROLLER-01")
   (usd-description "Standard conveyor roller")))

(define-object usd-test-assembly (base-object)
  :input-slots
  ((bay-width 80)
   (roller-count 3)
   (usd-attributes '((:material . "6061-T6") ("sysml:requirementId" . "REQ-042"))))
  :objects
  ((frame :type 'box :width (the bay-width) :length 50 :height 6
          :display-controls '(:color :steel-blue :metallic 0.8 :roughness 0.3))
   (rollers :type 'usd-test-roller
            :sequence (:size (the roller-count))
            :center (translate (the center) :right (+ -20 (* 20 (the-child index))) :up 10)
            :display-controls '(:color :silver))))

(define-object usd-test-subdiv-cube (ifs-output-mixin base-object)
  :input-slots
  ((size 10)
   (display-controls '(:color :orange
                       :subdivision-scheme :catmull-clark
                       :crease-indices (0 1)
                       :crease-lengths (2)
                       :crease-sharpnesses (2.5))))
  :computed-slots
  ((polygons-for-ifs
    (let* ((s (* 0.5d0 (the size)))
           (v (vector (make-point (- s) (- s) (- s)) (make-point s (- s) (- s))
                      (make-point s s (- s)) (make-point (- s) s (- s))
                      (make-point (- s) (- s) s) (make-point s (- s) s)
                      (make-point s s s) (make-point (- s) s s))))
      (mapcar #'(lambda (quad) (mapcar #'(lambda (i) (svref v i)) quad))
              '((0 3 2 1) (4 5 6 7) (0 1 5 4) (2 3 7 6) (1 2 6 5) (3 0 4 7)))))))

(defun usd-test-sanitization ()
  (let ((cases (list (list "normalName" "normalName")
                     (list "123-part" "_123_part")
                     (list "def" "def_prim")
                     (list "class" "class_prim")
                     (list "a/b \"quoted\"" "a_b__quoted")
                     (list "" "Object"))))
    (let ((bad nil))
      (dolist (c cases)
        (let ((got (geom-base::usd-prim-name (first c))))
          (unless (string= got (second c))
            (push (list (first c) :got got :expected (second c)) bad))))
      (or (nreverse bad) :ok))))

(defun usd-test-usdz-alignment ()
  "Exercise pure-CL USDZ packaging across all tricky filename lengths (including
padding remainders 1, 2, and 3 mod 64 that require the +64 extra-field wrap)."
  (let* ((box (make-object 'box :width 10 :length 10 :height 10))
         (usda (usd-string box :up-axis :y))
         (entries (cons (cons "scene.usda" usda)
                        (loop for len from 1 to 68
                              collect (cons (format nil "~a.bin" (make-string len :initial-element #\a))
                                            (make-array 17 :element-type '(unsigned-byte 8)
                                                           :initial-element (mod len 256))))))
         (archive (pack-usdz entries)))
    (multiple-value-bind (ok? report) (verify-usdz-octets archive)
      (if (and ok?
               (getf report :aligned?)
               (getf report :crc-ok?)
               (getf report :uncompressed?)
               (= (length (getf report :entries)) 69))
          :ok
          (list :failed report)))))

(define-object usd-writer-test ()
  :computed-slots
  ((regression-test-data
    (let* ((asm (make-object 'usd-test-assembly))
           (asm-usda (usd-string asm))
           (native-box (usd-string (make-object 'box :width 10 :length 20 :height 30) :native-primitives? t))
           (native-sph (usd-string (make-object 'sphere :radius 7) :native-primitives? t))
           (native-cyl (usd-string (make-object 'cylinder :radius 5 :length 20) :native-primitives? t))
           (native-cone (usd-string (make-object 'cone :radius-1 6 :radius-2 0 :length 15) :native-primitives? t))
           (line-usda (usd-string (make-object 'line :start (make-point 0 0 0) :end (make-point 10 5 2))))
           (poly-usda (usd-string (make-object 'global-polyline
                                               :vertex-list (list (make-point 0 0 0) (make-point 5 0 0)
                                                                  (make-point 5 5 0)))))
           (subdiv-usda (usd-string (make-object 'usd-test-subdiv-cube)))
           (mesh-usda (usd-string (make-object 'mesh-solid
                                               :vertices (vector (make-point 0 0 0) (make-point 4 0 0)
                                                                 (make-point 0 4 0) (make-point 0 0 4))
                                               :triangles (vector '(0 2 1) '(0 1 3) '(1 2 3) '(0 3 2)))))
           (solids? (usd-test-solids-kernel?))
           ;; a planar surface is the solids kernel's to make
           (surf-usda (when solids?
                        (usd-string (make-object 'surf:rectangular-surface :width 20 :length 15))))
           (brep-obj (when solids? (make-object 'surf:box-solid :width 20 :length 15 :height 10)))
           (brep-both-usda (when solids? (usd-string brep-obj)))
           (brep-mesh-usda (when solids? (usd-string brep-obj :representation :mesh)))
           (brep-only-usda (when solids? (usd-string brep-obj :representation :brep)))
           (surf-crv-usda (usd-string (make-object 'surf:linear-curve
                                                   :start (make-point 0 0 0)
                                                   :end (make-point 10 5 2))))
           (sub-brep-usda (when solids?
                            (usd-string (make-object 'surf:subtracted-solid
                                                     :brep (make-object 'surf:box-solid :width 10 :length 10 :height 10)
                                                     :other-brep (make-object 'surf:cylinder-solid :radius 2.5 :length 14)))))
           (sub-mesh-usda (when (mesh-boolean-available?)
                            (usd-string (make-object 'subtracted-mesh
                                                     :mesh (make-object 'box :width 10 :length 10 :height 10)
                                                     :other-mesh (make-object 'cylinder :radius 3 :length 14)))))
           (drw-usda (usd-string (make-object 'gwl:web-drawing
                                              :object-roots (list (make-object 'box :width 10 :length 20 :height 5
                                                                               :display-controls '(:color :blue))))))
           (phys-box (when solids?
                       (make-object 'surf:box-solid :width 2 :length 4 :height 6
                                                    :center (make-point 10 20 30)
                                                    :orientation (alignment :right (make-vector 1 1 0)
                                                                            :top (make-vector 0 0 1)))))
           (phys-usda (when solids? (usd-string phys-box :physics? t)))
           (var-small (make-object 'box :width 10 :length 10 :height 10 :display-controls '(:color :red)))
           (var-large (make-object 'box :width 20 :length 10 :height 15 :display-controls '(:color :blue)))
           (var-usda (usd-string var-small
                                 :variants (list (list "size" :default "small"
                                                       :choices (list (cons "small" var-small)
                                                                      (cons "large" var-large))))))
           (brep-exact? (and solids? (surf:usd-brep-export-available? (the-object brep-obj geometry-kernel))))
           (brep-usdz (when solids? (usdz-octets brep-obj)))
           (yup-usda (usd-string (make-object 'box :width 10 :length 10 :height 10) :up-axis :y))
           (z-octets (usdz-octets asm)))
      (list
       :assembly
       (usd-test-check asm-usda
                       "#usda 1.0" 1
                       "upAxis = \"Z\"" 1
                       "metersPerUnit = 0.001" 1
                       "class \"_Prototypes\"" 1
                       "instanceable = true" 3
                       "prepend references = </_Prototypes/RollerUnit>" 3
                       "def Scope \"Looks\"" 1
                       "UsdPreviewSurface" '(:>= 2)
                       "gendl:input_bay_width = 80" 1
                       "gendl:material = \"6061-T6\"" 1
                       "sysml:requirementId = \"REQ-042\"" 1)
       :native-box (usd-test-check native-box "def Cube \"Box\"" 1 "xformOp:scale = (5, 10, 15)" 1)
       :native-sphere (usd-test-check native-sph "def Sphere \"Sphere\"" 1 "double radius = 7" 1)
       :native-cylinder (usd-test-check native-cyl "def Cylinder \"Cylinder\"" 1 "double radius = 5" 1 "double height = 20" 1)
       :native-cone (usd-test-check native-cone "def Cone \"Cone\"" 1 "double radius = 6" 1 "double height = 15" 1)
       :line (usd-test-check line-usda "def BasisCurves \"Line\"" 1 "uniform token type = \"linear\"" 1)
       :polyline (usd-test-check poly-usda "def BasisCurves \"Polyline\"" 1 "int[] curveVertexCounts = [3]" 1)
       :subdiv (usd-test-check subdiv-usda
                               "def Mesh \"SubdivMesh\"" 1
                               "uniform token subdivisionScheme = \"catmullClark\"" 1
                               "int[] faceVertexCounts = [4, 4, 4, 4, 4, 4]" 1
                               "int[] creaseIndices = [0, 1]" 1
                               "float[] creaseSharpnesses = [2.5]" 1)
       :mesh-solid (usd-test-check mesh-usda "def Mesh \"Mesh\"" 1 "int[] faceVertexCounts = [3, 3, 3, 3]" 1)
       :nurbs-surface (usd-test-with-solids
                        (usd-test-check surf-usda
                                        "def NurbsPatch \"NurbsSurface\"" 1
                                        "int uVertexCount = " 1
                                        "int vVertexCount = " 1
                                        "double[] uKnots = [" 1
                                        "double[] vKnots = [" 1))
       :brep-both (usd-test-with-solids
                    (usd-test-check brep-both-usda
                                    "def Mesh \"Mesh\"" 1
                                    "gendl:representationMode = \"both\"" 1
                                    "gendl:faceCount = 6" 1))
       :brep-mesh (usd-test-with-solids
                    (usd-test-check brep-mesh-usda
                                    "def Mesh \"Mesh\"" 1
                                    "gendl:representationMode = \"mesh\"" 1))
       :brep-only (usd-test-with-solids
                    (if brep-exact?
                        (usd-test-check brep-only-usda
                                        "def BrepArray \"Brep\"" 1
                                        "def Mesh " 0
                                        "BrepSurfacePlaneAPI" '(:>= 2)
                                        "string source = \"Gendl\"" 1)
                        (usd-test-check brep-only-usda
                                        "gendl:representationMode = \"brep\"" 1
                                        "gendl:exactBrepPending = true" 1)))
       :brep-exact-array (usd-test-with-solids
                           (if brep-exact?
                               (usd-test-check brep-both-usda
                                               "def BrepArray \"Brep\"" 1
                                               "def Mesh \"Mesh\"" 1
                                               ;; the prim is named for the class, in the case
                                               ;; the Lisp reads symbols (BOX_SOLID, or box_solid
                                               ;; on an Allegro in modern mode)
                                               (format nil "custom rel BrepSource = </World/~a/Brep>"
                                                       (geom-base::usd-prim-name (symbol-name 'surf:box-solid)))
                                               1
                                               "BrepPointAPI:vertexPoint" 1
                                               "BrepCurve3dNurbAPI:edge3dNurb" 1
                                               "BrepSurfacePlaneAPI" '(:>= 2))
                               ;; Older SMLib kernel (e.g., 8.11.0) without GendlUsdBrep_* exports:
                               ;; step aside cleanly while confirming mesh fallback works.
                               (usd-test-check brep-both-usda "def Mesh \"Mesh\"" 1)))
       :physics-jacobi
       (let* ((phys (and solids? (geom-base::usd-object-physics-data phys-box)))
              (diag (sort (copy-list (getf phys :diagonal-inertia)) #'>))
              (mass (getf phys :mass))
              (com (getf phys :center-of-mass))
              (ok-nums (and (numberp mass) (< (abs (- mass 48d0)) 1d-6)
                            (= (length diag) 3)
                            (< (abs (- (first diag) 208d0)) 1d-5)
                            (< (abs (- (second diag) 160d0)) 1d-5)
                            (< (abs (- (third diag) 80d0)) 1d-5)
                            (every #'(lambda (c) (< (abs c) 1d-6)) com)))
              (str-chk (usd-test-check phys-usda
                                       "PhysicsRigidBodyAPI" 1
                                       "PhysicsMassAPI" 1
                                       "PhysicsCollisionAPI" 1
                                       "float physics:mass = 48" 1
                                       "point3f physics:centerOfMass = " 1
                                       "float3 physics:diagonalInertia = " 1
                                       "quatf physics:principalAxes = " 1)))
         (usd-test-with-solids
           (if (and ok-nums (eq str-chk :ok)) :ok (list :nums ok-nums :str str-chk :phys phys))))
       :variants (usd-test-check var-usda
                                 "prepend variantSets = [\"size\"]" 1
                                 "string size = \"small\"" 1
                                 "variantSet \"size\" = {" 1
                                 "\"small\" {" 1
                                 "\"large\" {" 1
                                 "def Material \"Mat_red\"" 1
                                 "def Material \"Mat_blue\"" 1)
       :brep-usdz (usd-test-with-solids
                    (if (nth-value 0 (verify-usdz-octets brep-usdz)) :ok :failed))
       :surf-curve (usd-test-check surf-crv-usda "def BasisCurves " 1)
       :sub-brep (usd-test-with-solids
                   (usd-test-check sub-brep-usda "def Mesh \"Mesh\"" 1 "gendl:faceCount = " 1))
       :sub-mesh (mesh-test-with-engine
                   (usd-test-check sub-mesh-usda "def Mesh \"Mesh\"" 1))
       :drawing-cameras (usd-test-check drw-usda "def Scope \"Cameras\"" 1 "def Camera \"View_TRIMETRIC\"" 1 "def Material \"Mat_blue\"" 1)
       :y-up (usd-test-check yup-usda "upAxis = \"Y\"" 1 "def Xform \"ZUpToYUp\"" 1 "xformOp:rotateX = -90" 1)
       :sanitization (usd-test-sanitization)
       :usdz-single (if (nth-value 0 (verify-usdz-octets z-octets)) :ok :failed)
       :usdz-alignment (usd-test-usdz-alignment))))))

(register-test-definition 'usd-writer-test)
