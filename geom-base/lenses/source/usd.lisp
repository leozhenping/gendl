;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

;;
;; Pure Common Lisp OpenUSD (.usda and .usdz) output lens.
;;
;;   (with-format (usd "/tmp/part.usda") (write-the-object part cad-output))
;;   (write-usd part "/tmp/part.usda")
;;   (write-usd part "/tmp/part.usdz")
;;
;; Emits valid #usda 1.0 ASCII scenes with zero external C/C++ dependencies:
;;   - Stage metadata: defaultPrim, upAxis ("Z" default, or "Y" for Apple Quick Look),
;;     metersPerUnit, kilogramsPerUnit, doc.
;;   - Hierarchical def Xform scene graph preserving Gendl's object tree and local
;;     frames via row-vector matrix4d xformOp:transform.
;;   - Prototype instancing (class "_Prototypes" + instanceable = true references)
;;     when parts declare a shared usd-prototype-key or step-part-number.
;;   - Geometry: UsdGeomMesh (welded outward triangles or quad/n-gon Catmull-Clark
;;     subdivision cages with optional creases), optional native UsdGeom primitives
;;     (Cube, Sphere, Cylinder, Cone), UsdGeomBasisCurves (lines, polylines, arcs,
;;     ellipses, cubic Bezier curves), and UsdGeomNurbsPatch (surf/batten surfaces).
;;   - Materials: deduplicated UsdPreviewSurface shaders under /<defaultPrim>/Looks
;;     bound via MaterialBindingAPI.
;;   - Cameras: UsdGeomCamera prims for base-drawing viewpoints.
;;   - KBE design-intent metadata: custom gendl:* attributes (class, rootPath,
;;     partNumber, description, local input slots, and usd-attributes/step-attributes).
;;   - Representation dispatch: :both (default; exact B-rep + companion mesh proxy),
;;     :mesh, or :brep.
;;

(defparameter *usd-default-color* :grey-light
  "Keyword or Color. Fallback color used when a part specifies no color or an unknown color name.")

(defparameter *usd-default-meters-per-unit* 0.001d0
  "Double-Float. Meters per model unit (0.001 = millimeters, 1.0 = meters, 0.0254 = inches).")

(defparameter *usd-default-representation* :both
  "Keyword. Default representation mode for solid B-reps: `:both` (dual-rep exact
B-rep + companion mesh proxy), `:mesh`, or `:brep`.")

(defparameter *usd-default-curve-width* 0.5d0
  "Double-Float. Constant stroke width in model units for `UsdGeomBasisCurves`.")

(defparameter *usd-reserved-keywords*
  '("add" "append" "class" "config" "connect" "custom" "customData" "default"
    "def" "delete" "dictionary" "displayUnit" "doc" "false" "inf" "inherits"
    "kind" "nameChildren" "nan" "none" "null" "offset" "over" "payload"
    "permission" "prefixSubstitutions" "prepend" "properties" "references"
    "rel" "relocates" "reorder" "rootPrims" "scale" "specializes" "subLayers"
    "suffixSubstitutions" "symmetryArguments" "symmetryFunction" "timeSamples"
    "true" "uniform" "variantSet" "variantSets" "variants" "varying")
  "List of Strings. OpenUSD tokens that cannot be used bare as prim or attribute identifiers.")

(defparameter *usd-input-categories*
  '(:required-input-slots :optional-input-slots :settable-optional-input-slots
    :defaulted-input-slots :settable-defaulted-input-slots))

(defparameter *usd-metadata-messages*
  '(:usd-attributes :usd-part-number :usd-description :usd-prototype-key
    :usd-subdivision-scheme :step-attributes :step-part-number :step-description))


;;
;; Format definition.
;;

(define-format usd (base-format)
  :documentation
  (:description "OpenUSD Format. Pure Common Lisp OpenUSD (`.usda` and `.usdz`) output lens emitting ASCII stages with `UsdGeomMesh`, native primitives, `UsdGeomBasisCurves`, `UsdGeomNurbsPatch`, `UsdPreviewSurface` materials, `UsdPhysics` schemas, prototype instancing, `variantSets`, and exact `BrepArray` dual-rep solids.")
  :slots ((representation *usd-default-representation*
           "Keyword. Representation mode for solid B-reps: `:both` (default), `:mesh`, or `:brep`.")
          (up-axis :z
           "Keyword. Stage up axis: `:z` (CAD/Isaac default) or `:y` (Apple Quick Look).")
          (meters-per-unit *usd-default-meters-per-unit*
           "Double-Float. Meters per model unit.")
          (default-prim "World"
           "String. Root `Xform` prim name.")
          (sections *stl-sections*
           "Integer. Facets around a full circle when meshing curved primitives.")
          (native-primitives? nil
           "Boolean. When true, emit `UsdGeomCube`, `Sphere`, `Cylinder`, or `Cone` for simple primitives.")
          (include-inputs? t
           "Boolean. When true, emit `gendl:*` metadata and local input-slot attributes.")
          (instance-prototypes? t
           "Boolean. When true, share prototypes for parts with matching `usd-prototype-key` or `step-part-number`.")
          (mesh-purpose :default
           "Keyword. `UsdGeom` purpose token: `:default`, `:proxy`, `:render`, or `:guide`.")
          (subdivision-scheme :none
           "Keyword. Subdivision scheme: `:none` or `:catmull-clark`.")
          (physics? nil
           "Boolean. When true, emit `UsdPhysics` schemas (`PhysicsMassAPI`, `PhysicsRigidBodyAPI`, `PhysicsCollisionAPI`).")
          (physics-rigid-body? t
           "Boolean. When `physics?` is true, include `PhysicsRigidBodyAPI` on mass-bearing Xforms.")
          (physics-collision? t
           "Boolean. When `physics?` is true, include `PhysicsCollisionAPI` on mesh geometry.")
          (variants nil
           "List. Variant-set specs for parametric OpenUSD `variantSets` emission.")
          (custom-namespace "gendl"
           "String. Default namespace prefix for `custom-attributes` on the root prim.")
          (custom-attributes nil
           "Plist or Alist. Optional `(:key val ...)` or `((name . val) ...)` emitted as custom attributes on the root prim.")
          (doc "Generated by Genworks Gendl"
           "String. Stage-level `doc` metadata.")
          (%materials% (make-hash-table :test #'equal))
          (%material-order% nil)
          (%prototypes% (make-hash-table :test #'equal))
          (%prototype-order% nil)
          (%prim-path-stack% nil)
          (%in-prototype?% nil)
          (%indent% 0)))


;;
;; Text formatting and identifier sanitization.
;;

(defun usd-current-prim-path ()
  "Return the current absolute OpenUSD prim path (without variant selections)."
  (let ((segs (reverse (format-slot %prim-path-stack%))))
    (if segs
        (format nil "~{/~a~}" segs)
        "/")))

(defun usd-sibling-prim-path (sibling-name)
  "Return a valid OpenUSD relationship target path to SIBLING-NAME under the
current Xform: relative (../SIBLING) inside _Prototypes, absolute stage path
everywhere else (required by OpenUSD inside variantSets)."
  (let ((clean (usd-prim-name sibling-name "Prim")))
    (if (format-slot %in-prototype?%)
        (format nil "../~a" clean)
        (format nil "~a/~a" (usd-current-prim-path) clean))))

(defun usd-indent-string (level)
  (make-string (* 4 level) :initial-element #\Space))

(defun usd-write-indent (stream level)
  (dotimes (i (* 4 level))
    (declare (ignorable i))
    (write-char #\Space stream)))

(defun usd-prim-name (raw &optional (fallback "Object"))
  "Sanitize RAW (string or symbol) into a valid OpenUSD prim identifier matching
^[A-Za-z_][A-Za-z0-9_]*$ and avoiding reserved keywords."
  (let* ((str (typecase raw
                (null fallback)
                (string raw)
                (symbol (symbol-name raw))
                (t (princ-to-string raw))))
         (clean (with-output-to-string (out)
                  (dotimes (i (length str))
                    (let ((ch (char str i)))
                      (if (or (alphanumericp ch) (char= ch #\_ ))
                          (write-char ch out)
                          (write-char #\_ out)))))))
    (setq clean (string-trim "_" clean))
    (when (zerop (length clean))
      (setq clean fallback))
    (when (digit-char-p (char clean 0))
      (setq clean (concatenate 'string "_" clean)))
    (when (member clean *usd-reserved-keywords* :test #'string=)
      (setq clean (concatenate 'string clean "_prim")))
    clean))

(defun usd-unique-child-name (base used-table)
  "Return a sibling-unique sanitized USD prim name derived from BASE."
  (let ((stem (usd-prim-name base)))
    (if (not (gethash stem used-table))
        (progn (setf (gethash stem used-table) 1) stem)
        (do ((n (gethash stem used-table) (1+ n)))
            (nil)
          (let ((candidate (format nil "~a_~d" stem n)))
            (unless (gethash candidate used-table)
              (setf (gethash stem used-table) (1+ n))
              (setf (gethash candidate used-table) 1)
              (return candidate)))))))

(defun usd-escape-string (str)
  "Escape STR for placement inside a double-quoted .usda string literal."
  (with-output-to-string (out)
    (dotimes (i (length str))
      (let* ((ch (char str i))
             (code (char-code ch)))
        (cond ((char= ch #\\) (write-string "\\\\" out))
              ((char= ch #\") (write-string "\\\"" out))
              ((char= ch #\Newline) (write-string "\\n" out))
              ((char= ch #\Return) (write-string "\\r" out))
              ((char= ch #\Tab) (write-string "\\t" out))
              ((< code 32) (write-char #\Space out))
              (t (write-char ch out)))))))

(defun usd-number (number)
  "Format NUMBER as an OpenUSD ASCII numeric literal (never Lisp d0/s0 exponents)."
  (let* ((d (coerce number 'double-float))
         (abs-d (abs d)))
    (cond ((< abs-d 1d-12) "0")
          ((and (>= abs-d 1d-5) (< abs-d 1d9))
           (let* ((raw (format nil "~,7f" d))
                  (trimmed (string-right-trim "0" raw)))
             (if (and (plusp (length trimmed))
                      (char= (char trimmed (1- (length trimmed))) #\.))
                 (subseq trimmed 0 (1- (length trimmed)))
                 trimmed)))
          (t
           ;; Standard scientific notation with lowercase 'e'
           (let* ((*read-default-float-format* 'double-float)
                  (raw (format nil "~e" d)))
             (substitute #\e #\d (substitute #\e #\D (substitute #\e #\E raw))))))))

(defun usd-double (number)
  "Format NUMBER at full double precision for NURBS knots and matrix4d transforms."
  (let* ((d (coerce number 'double-float))
         (abs-d (abs d)))
    (cond ((< abs-d 1d-15) "0")
          ((and (>= abs-d 1d-5) (< abs-d 1d9))
           (let* ((raw (format nil "~,12f" d))
                  (trimmed (string-right-trim "0" raw)))
             (if (and (plusp (length trimmed))
                      (char= (char trimmed (1- (length trimmed))) #\.))
                 (subseq trimmed 0 (1- (length trimmed)))
                 trimmed)))
          (t
           (let* ((*read-default-float-format* 'double-float)
                  (raw (format nil "~e" d)))
             (substitute #\e #\d (substitute #\e #\D (substitute #\e #\E raw))))))))

(defun usd-vec3 (pt)
  (format nil "(~a, ~a, ~a)"
          (usd-number (get-x pt))
          (usd-number (get-y pt))
          (usd-number (get-z pt))))

(defun usd-rgb-tuple (r g b)
  (format nil "(~a, ~a, ~a)" (usd-number r) (usd-number g) (usd-number b)))

(defun usd-identity-transform-p (orientation center)
  "True when ORIENTATION (3x3 or nil) and CENTER (3D point or nil) represent identity."
  (and (or (null center)
           (and (< (abs (get-x center)) 1d-12)
                (< (abs (get-y center)) 1d-12)
                (< (abs (get-z center)) 1d-12)))
       (or (null orientation)
           (and (< (abs (- (aref orientation 0 0) 1d0)) 1d-12)
                (< (abs (aref orientation 0 1)) 1d-12)
                (< (abs (aref orientation 0 2)) 1d-12)
                (< (abs (aref orientation 1 0)) 1d-12)
                (< (abs (- (aref orientation 1 1) 1d0)) 1d-12)
                (< (abs (aref orientation 1 2)) 1d-12)
                (< (abs (aref orientation 2 0)) 1d-12)
                (< (abs (aref orientation 2 1)) 1d-12)
                (< (abs (- (aref orientation 2 2) 1d0)) 1d-12)))))

(defun usd-write-xform-ops (stream indent orientation center)
  "Write row-vector matrix4d xformOp:transform + xformOpOrder when non-identity."
  (unless (usd-identity-transform-p orientation center)
    (let ((cx (if center (get-x center) 0d0))
          (cy (if center (get-y center) 0d0))
          (cz (if center (get-z center) 0d0))
          (m00 (if orientation (aref orientation 0 0) 1d0))
          (m01 (if orientation (aref orientation 0 1) 0d0))
          (m02 (if orientation (aref orientation 0 2) 0d0))
          (m10 (if orientation (aref orientation 1 0) 0d0))
          (m11 (if orientation (aref orientation 1 1) 1d0))
          (m12 (if orientation (aref orientation 1 2) 0d0))
          (m20 (if orientation (aref orientation 2 0) 0d0))
          (m21 (if orientation (aref orientation 2 1) 0d0))
          (m22 (if orientation (aref orientation 2 2) 1d0)))
      (usd-write-indent stream indent)
      (format stream "matrix4d xformOp:transform = ( (~a, ~a, ~a, 0), (~a, ~a, ~a, 0), (~a, ~a, ~a, 0), (~a, ~a, ~a, 1) )~%"
              (usd-double m00) (usd-double m01) (usd-double m02)
              (usd-double m10) (usd-double m11) (usd-double m12)
              (usd-double m20) (usd-double m21) (usd-double m22)
              (usd-double cx) (usd-double cy) (usd-double cz))
      (usd-write-indent stream indent)
      (format stream "uniform token[] xformOpOrder = [\"xformOp:transform\"]~%"))))

(defun usd-extent-from-points (points)
  "Return (min-pt max-pt) as 3D points across sequence POINTS, or nil if empty."
  (when (and points (plusp (length points)))
    (let* ((first-pt (elt points 0))
           (min-x (coerce (get-x first-pt) 'double-float))
           (min-y (coerce (get-y first-pt) 'double-float))
           (min-z (coerce (get-z first-pt) 'double-float))
           (max-x min-x) (max-y min-y) (max-z min-z))
      (map nil #'(lambda (pt)
                   (let ((x (coerce (get-x pt) 'double-float))
                         (y (coerce (get-y pt) 'double-float))
                         (z (coerce (get-z pt) 'double-float)))
                     (when (< x min-x) (setq min-x x))
                     (when (< y min-y) (setq min-y y))
                     (when (< z min-z) (setq min-z z))
                     (when (> x max-x) (setq max-x x))
                     (when (> y max-y) (setq max-y y))
                     (when (> z max-z) (setq max-z z))))
           points)
      (list (make-point min-x min-y min-z)
            (make-point max-x max-y max-z)))))


;;
;; Materials (UsdPreviewSurface deduplicated in /<defaultPrim>/Looks).
;;

(defun usd-object-color-rgb (object)
  "Resolve OBJECT's diffuse RGB triple (r g b) in [0, 1]."
  (let* ((dc (ignore-errors (the-object object display-controls)))
         (color (getf dc :color))
         (resolved
           (cond ((and color (nth-value 1 (lookup-color color))) color)
                 ((and (null color)
                       (let ((cd (ignore-errors (the-object object color-decimal))))
                         (and cd
                              (not (equalp cd (lookup-color nil)))
                              (not (every #'(lambda (c) (< (abs c) 1d-9)) cd)))))
                  (the-object object color-decimal))
                 (t *usd-default-color*)))
         (vec (lookup-color resolved)))
    (list (coerce (aref vec 0) 'double-float)
          (coerce (aref vec 1) 'double-float)
          (coerce (aref vec 2) 'double-float))))

(defun usd-register-material (object)
  "Register OBJECT's material in the active USD format and return its prim path."
  (let* ((dc (ignore-errors (the-object object display-controls)))
         (rgb (usd-object-color-rgb object))
         (transparency (or (getf dc :transparency) 0d0))
         (opacity (max 0d0 (min 1d0 (or (getf dc :opacity) (- 1d0 (coerce transparency 'double-float))))))
         (shininess (getf dc :shininess))
         (roughness (max 0.04d0 (min 1d0
                                     (cond ((getf dc :roughness) (coerce (getf dc :roughness) 'double-float))
                                           (shininess (- 1d0 (min 1d0 (max 0d0 (coerce shininess 'double-float)))))
                                           (t 0.5d0)))))
         (metallic (max 0d0 (min 1d0 (coerce (or (getf dc :metallic) 0d0) 'double-float))))
         (emissive-raw (getf dc :emissive-color))
         (emissive (if (and emissive-raw (nth-value 1 (lookup-color emissive-raw)))
                       (let ((v (lookup-color emissive-raw)))
                         (list (coerce (aref v 0) 'double-float)
                               (coerce (aref v 1) 'double-float)
                               (coerce (aref v 2) 'double-float)))
                       '(0d0 0d0 0d0)))
         (key (list (round (* (first rgb) 1000))
                    (round (* (second rgb) 1000))
                    (round (* (third rgb) 1000))
                    (round (* roughness 1000))
                    (round (* metallic 1000))
                    (round (* opacity 1000))
                    (round (* (first emissive) 1000))
                    (round (* (second emissive) 1000))
                    (round (* (third emissive) 1000))))
         (table (format-slot %materials%))
         (root-prim (usd-prim-name (format-slot default-prim) "World"))
         (existing (gethash key table)))
    (if existing
        (format nil "/~a/Looks/~a" root-prim (first existing))
        (let* ((color-hint (getf dc :color))
               (base-name (if (and color-hint (symbolp color-hint))
                              (format nil "Mat_~a" (usd-prim-name (string-downcase (symbol-name color-hint))))
                              (format nil "Mat_~d" (1+ (hash-table-count table)))))
               (mat-name (if (find base-name (format-slot %material-order%) :key #'first :test #'string=)
                             (format nil "~a_~d" base-name (1+ (hash-table-count table)))
                             base-name))
               (spec (list mat-name rgb roughness metallic opacity emissive)))
          (setf (gethash key table) spec)
          (set-format-slot %material-order% (append (format-slot %material-order%) (list spec)))
          (format nil "/~a/Looks/~a" root-prim mat-name)))))

(defun usd-write-looks (stream indent)
  "Write def Scope \"Looks\" with all deduplicated UsdPreviewSurface materials."
  (let ((mats (format-slot %material-order%))
        (root-prim (usd-prim-name (format-slot default-prim) "World")))
    (when mats
      (format stream "~%")
      (usd-write-indent stream indent)
      (format stream "def Scope \"Looks\"~%")
      (usd-write-indent stream indent)
      (format stream "{~%")
      (dolist (spec mats)
        (destructuring-bind (mat-name rgb roughness metallic opacity emissive) spec
          (let ((m-ind (1+ indent))
                (s-ind (+ indent 2))
                (a-ind (+ indent 3)))
            (usd-write-indent stream m-ind)
            (format stream "def Material \"~a\"~%" mat-name)
            (usd-write-indent stream m-ind)
            (format stream "{~%")
            (usd-write-indent stream s-ind)
            (format stream "token outputs:surface.connect = </~a/Looks/~a/PreviewSurface.outputs:surface>~%~%"
                    root-prim mat-name)
            (usd-write-indent stream s-ind)
            (format stream "def Shader \"PreviewSurface\"~%")
            (usd-write-indent stream s-ind)
            (format stream "{~%")
            (usd-write-indent stream a-ind)
            (format stream "uniform token info:id = \"UsdPreviewSurface\"~%")
            (usd-write-indent stream a-ind)
            (format stream "color3f inputs:diffuseColor = ~a~%"
                    (usd-rgb-tuple (first rgb) (second rgb) (third rgb)))
            (unless (every #'(lambda (c) (< (abs c) 1d-9)) emissive)
              (usd-write-indent stream a-ind)
              (format stream "color3f inputs:emissiveColor = ~a~%"
                      (usd-rgb-tuple (first emissive) (second emissive) (third emissive))))
            (usd-write-indent stream a-ind)
            (format stream "float inputs:metallic = ~a~%" (usd-number metallic))
            (usd-write-indent stream a-ind)
            (format stream "float inputs:opacity = ~a~%" (usd-number opacity))
            (usd-write-indent stream a-ind)
            (format stream "float inputs:roughness = ~a~%" (usd-number roughness))
            (usd-write-indent stream a-ind)
            (format stream "token outputs:surface~%")
            (usd-write-indent stream s-ind)
            (format stream "}~%")
            (usd-write-indent stream m-ind)
            (format stream "}~%"))))
      (usd-write-indent stream indent)
      (format stream "}~%"))))


;;
;; KBE design-intent metadata (gendl:* custom attributes).
;;

(defun usd-optional-message (object message)
  "Evaluate MESSAGE on OBJECT only if OBJECT's class defines it; else nil."
  (when (and (typep object 'base-object)
             (member message (ignore-errors (the-object object (message-list)))))
    (ignore-errors (the-object object (evaluate message)))))

(defun usd-attr-name (name)
  "Sanitize NAME into a valid USD attribute token under gendl:."
  (let* ((raw (typecase name
                (string name)
                (symbol (string-downcase (symbol-name name)))
                (t (princ-to-string name))))
         (clean (with-output-to-string (out)
                  (dotimes (i (length raw))
                    (let ((ch (char raw i)))
                      (if (or (alphanumericp ch) (char= ch #\_) (char= ch #\:))
                          (write-char ch out)
                          (write-char #\_ out)))))))
    (setq clean (string-trim "_:" clean))
    (when (or (zerop (length clean)) (digit-char-p (char clean 0)))
      (setq clean (concatenate 'string "attr_" clean)))
    clean))

(defun usd-write-custom-attr (stream indent attr-name value)
  "Emit a single typed custom USD attribute under gendl: (or explicit namespace)."
  (let ((full-name (if (find #\: attr-name)
                       attr-name
                       (concatenate 'string "gendl:" attr-name))))
    (cond ((eq value t)
           (usd-write-indent stream indent)
           (format stream "custom bool ~a = true~%" full-name))
          ((null value)
           (usd-write-indent stream indent)
           (format stream "custom bool ~a = false~%" full-name))
          ((integerp value)
           (usd-write-indent stream indent)
           (format stream "custom int ~a = ~d~%" full-name value))
          ((realp value)
           (usd-write-indent stream indent)
           (format stream "custom double ~a = ~a~%" full-name (usd-double value)))
          ((stringp value)
           (usd-write-indent stream indent)
           (format stream "custom string ~a = \"~a\"~%" full-name (usd-escape-string value)))
          ((symbolp value)
           (usd-write-indent stream indent)
           (format stream "custom string ~a = \"~a\"~%"
                   full-name (usd-escape-string (string-downcase (symbol-name value)))))
          ((and (or (listp value) (vectorp value))
                (every #'(lambda (v) (typep v '(or number string symbol))) value))
           (usd-write-indent stream indent)
           (format stream "custom string ~a = \"~a\"~%"
                   full-name (usd-escape-string (format nil "~{~a~^, ~}" (coerce value 'list))))))))

(defun usd-write-object-metadata (stream indent object)
  "Emit gendl:* design-intent custom attributes for OBJECT when include-inputs? is true."
  (when (and (format-slot include-inputs?) (typep object 'base-object))
    (let ((class-name (string-downcase (symbol-name (class-name (class-of object)))))
          (root-path (when (ignore-errors (the-object object root-path))
                       (ignore-errors (the-object object root-path-string))))
          (part-num (or (usd-optional-message object :usd-part-number)
                        (usd-optional-message object :step-part-number)))
          (desc (or (usd-optional-message object :usd-description)
                    (usd-optional-message object :step-description)))
          (extra-attrs (or (usd-optional-message object :usd-attributes)
                           (usd-optional-message object :step-attributes)))
          (seen (make-hash-table :test #'equal)))
      (usd-write-custom-attr stream indent "class" class-name)
      (when (and (stringp root-path) (plusp (length root-path)))
        (usd-write-custom-attr stream indent "rootPath" root-path))
      (when part-num
        (usd-write-custom-attr stream indent "partNumber" (princ-to-string part-num)))
      (when desc
        (usd-write-custom-attr stream indent "description" (princ-to-string desc)))
      ;; Explicit usd-attributes / step-attributes (alist or plist)
      (when extra-attrs
        (let ((pairs (if (consp (first extra-attrs))
                         extra-attrs
                         (loop for (k v) on extra-attrs by #'cddr collect (cons k v)))))
          (dolist (pair pairs)
            (let ((aname (usd-attr-name (car pair))))
              (unless (gethash aname seen)
                (setf (gethash aname seen) t)
                (usd-write-custom-attr stream indent aname (cdr pair)))))))
      ;; Local input slots declared by the object's own define-object
      (dolist (category *usd-input-categories*)
        (dolist (slot (ignore-errors (the-object object (message-list :category category :message-type :local))))
          (unless (member slot *usd-metadata-messages*)
            (let ((aname (concatenate 'string "input_" (usd-attr-name slot))))
              (unless (gethash aname seen)
                (let ((val (ignore-errors (the-object object (evaluate slot)))))
                  (when (or (typep val '(or number string symbol))
                            (and (or (listp val) (vectorp val))
                                 (<= (length val) 16)
                                 (every #'(lambda (v) (typep v '(or number string symbol))) val)))
                    (setf (gethash aname seen) t)
                    (usd-write-custom-attr stream indent aname val)))))))))))


;;
;; Geometry writers (UsdGeomMesh, UsdGeomBasisCurves, UsdGeomNurbsPatch, native primitives).
;;

(defun usd-object-subdivision-scheme (object)
  (let* ((dc (ignore-errors (the-object object display-controls)))
         (explicit (or (usd-optional-message object :usd-subdivision-scheme)
                       (getf dc :subdivision-scheme)
                       (format-slot subdivision-scheme))))
    (ecase explicit
      ((nil :none) "none")
      ((:catmull-clark :catmullclark) "catmullClark")
      (:loop "loop")
      (:bilinear "bilinear"))))

(defun usd-face-normal (p0 p1 p2)
  "Unit right-handed normal of triangle (P0 P1 P2), or (0 0 1) if degenerate."
  (let* ((e1 (subtract-vectors p1 p0))
         (e2 (subtract-vectors p2 p0))
         (n (cross-vectors e1 e2))
         (len (length-vector n)))
    (if (> len 1d-12)
        (scalar*vector (/ 1d0 len) n)
        (make-vector 0d0 0d0 1d0))))

(defun usd-write-mesh-prim (stream indent name points face-counts face-indices object
                            &key (subdivision-scheme "none")
                                 crease-indices crease-lengths crease-sharpnesses
                                 brep-source-rel extra-attrs)
  "Write a complete UsdGeomMesh prim to STREAM."
  (when (and points (plusp (length points))
             face-counts (plusp (length face-counts))
             face-indices (plusp (length face-indices)))
    (let* ((mat-path (usd-register-material object))
           (extent (usd-extent-from-points points))
           (purpose (format-slot mesh-purpose))
           (a-ind (1+ indent))
           (pts-vec (coerce points 'simple-vector))
           (flat-mesh? (string= subdivision-scheme "none")))
      (usd-write-indent stream indent)
      (format stream "def Mesh \"~a\" (~%" (usd-prim-name name "Mesh"))
      (usd-write-indent stream a-ind)
      (if (and (format-slot physics?) (format-slot physics-collision?))
          (format stream "prepend apiSchemas = [\"MaterialBindingAPI\", \"PhysicsCollisionAPI\"]~%")
          (format stream "prepend apiSchemas = [\"MaterialBindingAPI\"]~%"))
      (usd-write-indent stream indent)
      (format stream ")~%")
      (usd-write-indent stream indent)
      (format stream "{~%")
      (when brep-source-rel
        (usd-write-indent stream a-ind)
        (format stream "custom rel BrepSource = <~a>~%" brep-source-rel))
      (unless (eq purpose :default)
        (usd-write-indent stream a-ind)
        (format stream "uniform token purpose = \"~(~a~)\"~%" purpose))
      (usd-write-indent stream a-ind)
      (format stream "uniform token orientation = \"rightHanded\"~%")
      (usd-write-indent stream a-ind)
      (format stream "uniform token subdivisionScheme = \"~a\"~%" subdivision-scheme)
      (when extent
        (usd-write-indent stream a-ind)
        (format stream "float3[] extent = [~a, ~a]~%"
                (usd-vec3 (first extent)) (usd-vec3 (second extent))))
      ;; faceVertexCounts
      (usd-write-indent stream a-ind)
      (format stream "int[] faceVertexCounts = [~{~d~^, ~}]~%" (coerce face-counts 'list))
      ;; faceVertexIndices
      (usd-write-indent stream a-ind)
      (format stream "int[] faceVertexIndices = [~{~d~^, ~}]~%" (coerce face-indices 'list))
      ;; points
      (usd-write-indent stream a-ind)
      (write-string "point3f[] points = [" stream)
      (dotimes (i (length pts-vec))
        (when (plusp i) (write-string ", " stream))
        (write-string (usd-vec3 (svref pts-vec i)) stream))
      (format stream "]~%")
      ;; Face-varying normals for polygonal meshes (subdivisionScheme = none)
      (when flat-mesh?
        (let ((idx-vec (coerce face-indices 'simple-vector))
              (cursor 0)
              (first-n? t))
          (usd-write-indent stream a-ind)
          (write-string "normal3f[] normals = [" stream)
          (map nil #'(lambda (cnt)
                       (let* ((n (if (>= cnt 3)
                                     (usd-face-normal (svref pts-vec (svref idx-vec cursor))
                                                      (svref pts-vec (svref idx-vec (+ cursor 1)))
                                                      (svref pts-vec (svref idx-vec (+ cursor 2))))
                                     (make-vector 0d0 0d0 1d0)))
                              (n-str (usd-vec3 n)))
                         (dotimes (k cnt)
                           (declare (ignorable k))
                           (if first-n? (setq first-n? nil) (write-string ", " stream))
                           (write-string n-str stream)))
                       (incf cursor cnt))
               face-counts)
          (format stream "] (~%")
          (usd-write-indent stream (+ a-ind 1))
          (format stream "interpolation = \"faceVarying\"~%")
          (usd-write-indent stream a-ind)
          (format stream ")~%")))
      ;; Optional OpenSubdiv crease attributes
      (when (and (not flat-mesh?) crease-indices crease-lengths crease-sharpnesses)
        (usd-write-indent stream a-ind)
        (format stream "int[] creaseIndices = [~{~d~^, ~}]~%" (coerce crease-indices 'list))
        (usd-write-indent stream a-ind)
        (format stream "int[] creaseLengths = [~{~d~^, ~}]~%" (coerce crease-lengths 'list))
        (usd-write-indent stream a-ind)
        (format stream "float[] creaseSharpnesses = [~{~a~^, ~}]~%"
                (map 'list #'usd-number crease-sharpnesses)))
      (dolist (pair extra-attrs)
        (usd-write-custom-attr stream a-ind (car pair) (cdr pair)))
      (usd-write-indent stream a-ind)
      (format stream "rel material:binding = <~a>~%" mat-path)
      (usd-write-indent stream indent)
      (format stream "}~%"))))

(defun usd-write-basis-curves-prim (stream indent name point-lists object
                                    &key (curve-type "linear") basis width)
  "Write a UsdGeomBasisCurves prim for one or more curves (POINT-LISTS in local coords)."
  (let ((non-empty (remove-if #'(lambda (pts) (< (length pts) 2)) point-lists)))
    (when non-empty
      (let* ((all-pts (apply #'append (mapcar #'(lambda (l) (coerce l 'list)) non-empty)))
             (counts (mapcar #'length non-empty))
             (extent (usd-extent-from-points all-pts))
             (mat-path (usd-register-material object))
             (w (or width *usd-default-curve-width*))
             (a-ind (1+ indent)))
        (usd-write-indent stream indent)
        (format stream "def BasisCurves \"~a\" (~%" (usd-prim-name name "Curves"))
        (usd-write-indent stream a-ind)
        (format stream "prepend apiSchemas = [\"MaterialBindingAPI\"]~%")
        (usd-write-indent stream indent)
        (format stream ")~%")
        (usd-write-indent stream indent)
        (format stream "{~%")
        (usd-write-indent stream a-ind)
        (format stream "uniform token type = \"~a\"~%" curve-type)
        (when basis
          (usd-write-indent stream a-ind)
          (format stream "uniform token basis = \"~a\"~%" basis))
        (when extent
          (usd-write-indent stream a-ind)
          (format stream "float3[] extent = [~a, ~a]~%"
                  (usd-vec3 (first extent)) (usd-vec3 (second extent))))
        (usd-write-indent stream a-ind)
        (format stream "int[] curveVertexCounts = [~{~d~^, ~}]~%" counts)
        (usd-write-indent stream a-ind)
        (write-string "point3f[] points = [" stream)
        (let ((first? t))
          (dolist (pt all-pts)
            (if first? (setq first? nil) (write-string ", " stream))
            (write-string (usd-vec3 pt) stream)))
        (format stream "]~%")
        (usd-write-indent stream a-ind)
        (format stream "float[] widths = [~a] (~%" (usd-number w))
        (usd-write-indent stream (1+ a-ind))
        (format stream "interpolation = \"constant\"~%")
        (usd-write-indent stream a-ind)
        (format stream ")~%")
        (usd-write-indent stream a-ind)
        (format stream "rel material:binding = <~a>~%" mat-path)
        (usd-write-indent stream indent)
        (format stream "}~%")))))

(defun usd-write-nurbs-patch-prim (stream indent name control-points weights
                                   u-knots v-knots u-degree v-degree object)
  "Write a UsdGeomNurbsPatch prim.  CONTROL-POINTS and WEIGHTS are lists over V
of lists over U (Gendl's get-surface-b-spline-data convention, which matches
UsdGeomNurbsPatch's U-fastest row-major layout).  Control points must already
be in OBJECT's local coordinate frame."
  (when (and control-points (first control-points))
    (let* ((v-count (length control-points))
           (u-count (length (first control-points)))
           (u-order (1+ u-degree))
           (v-order (1+ v-degree))
           (flat-pts (apply #'append control-points))
           (flat-wts (when weights (apply #'append weights)))
           (rational? (and flat-wts (some #'(lambda (w) (> (abs (- (coerce w 'double-float) 1d0)) 1d-12)) flat-wts)))
           (u-min (first u-knots))
           (u-max (car (last u-knots)))
           (v-min (first v-knots))
           (v-max (car (last v-knots)))
           (extent (usd-extent-from-points flat-pts))
           (mat-path (usd-register-material object))
           (a-ind (1+ indent)))
      (usd-write-indent stream indent)
      (format stream "def NurbsPatch \"~a\" (~%" (usd-prim-name name "NurbsPatch"))
      (usd-write-indent stream a-ind)
      (format stream "prepend apiSchemas = [\"MaterialBindingAPI\"]~%")
      (usd-write-indent stream indent)
      (format stream ")~%")
      (usd-write-indent stream indent)
      (format stream "{~%")
      (usd-write-indent stream a-ind)
      (format stream "uniform token orientation = \"rightHanded\"~%")
      (when extent
        (usd-write-indent stream a-ind)
        (format stream "float3[] extent = [~a, ~a]~%"
                (usd-vec3 (first extent)) (usd-vec3 (second extent))))
      (usd-write-indent stream a-ind)
      (format stream "int uVertexCount = ~d~%" u-count)
      (usd-write-indent stream a-ind)
      (format stream "int vVertexCount = ~d~%" v-count)
      (usd-write-indent stream a-ind)
      (format stream "int uOrder = ~d~%" u-order)
      (usd-write-indent stream a-ind)
      (format stream "int vOrder = ~d~%" v-order)
      (usd-write-indent stream a-ind)
      (format stream "double[] uKnots = [~{~a~^, ~}]~%" (mapcar #'usd-double u-knots))
      (usd-write-indent stream a-ind)
      (format stream "double[] vKnots = [~{~a~^, ~}]~%" (mapcar #'usd-double v-knots))
      (usd-write-indent stream a-ind)
      (format stream "double2 uRange = (~a, ~a)~%" (usd-double u-min) (usd-double u-max))
      (usd-write-indent stream a-ind)
      (format stream "double2 vRange = (~a, ~a)~%" (usd-double v-min) (usd-double v-max))
      (usd-write-indent stream a-ind)
      (write-string "point3f[] points = [" stream)
      (let ((first? t))
        (dolist (pt flat-pts)
          (if first? (setq first? nil) (write-string ", " stream))
          (write-string (usd-vec3 pt) stream)))
      (format stream "]~%")
      (when rational?
        (usd-write-indent stream a-ind)
        (format stream "double[] pointWeights = [~{~a~^, ~}]~%" (mapcar #'usd-double flat-wts)))
      (usd-write-indent stream a-ind)
      (format stream "rel material:binding = <~a>~%" mat-path)
      (usd-write-indent stream indent)
      (format stream "}~%"))))

(defun usd-write-welded-object-mesh (stream indent name object &key extra-attrs)
  "Mesh OBJECT via welded-object-mesh, convert vertices to OBJECT's local frame,
and emit a UsdGeomMesh prim."
  (multiple-value-bind (vertices triangles report)
      (welded-object-mesh (list object) (format-slot sections))
    (declare (ignore report))
    (when (plusp (length triangles))
      (let* ((local-pts (map 'vector #'(lambda (pt) (the-object object (global-to-local* pt))) vertices))
             (counts (make-list (length triangles) :initial-element 3))
             (indices (loop for tri across triangles nconc (copy-list tri))))
        (usd-write-mesh-prim stream indent name local-pts counts indices object
                             :subdivision-scheme (usd-object-subdivision-scheme object)
                             :extra-attrs extra-attrs)))))

(defun usd-write-native-cube (stream indent name object)
  (let* ((w (coerce (the-object object width) 'double-float))
         (l (coerce (the-object object length) 'double-float))
         (h (coerce (the-object object height) 'double-float))
         (mat-path (usd-register-material object))
         (a-ind (1+ indent)))
    (usd-write-indent stream indent)
    (format stream "def Cube \"~a\" (~%" (usd-prim-name name "Cube"))
    (usd-write-indent stream a-ind)
    (format stream "prepend apiSchemas = [\"MaterialBindingAPI\"]~%")
    (usd-write-indent stream indent)
    (format stream ")~%")
    (usd-write-indent stream indent)
    (format stream "{~%")
    (usd-write-indent stream a-ind)
    (format stream "double size = 2~%")
    (usd-write-indent stream a-ind)
    (format stream "float3[] extent = [(-1, -1, -1), (1, 1, 1)]~%")
    (usd-write-indent stream a-ind)
    (format stream "float3 xformOp:scale = (~a, ~a, ~a)~%"
            (usd-number (* 0.5d0 w)) (usd-number (* 0.5d0 l)) (usd-number (* 0.5d0 h)))
    (usd-write-indent stream a-ind)
    (format stream "uniform token[] xformOpOrder = [\"xformOp:scale\"]~%")
    (usd-write-indent stream a-ind)
    (format stream "rel material:binding = <~a>~%" mat-path)
    (usd-write-indent stream indent)
    (format stream "}~%")))

(defun usd-write-native-sphere (stream indent name object)
  (let* ((r (coerce (the-object object radius) 'double-float))
         (mat-path (usd-register-material object))
         (a-ind (1+ indent)))
    (usd-write-indent stream indent)
    (format stream "def Sphere \"~a\" (~%" (usd-prim-name name "Sphere"))
    (usd-write-indent stream a-ind)
    (format stream "prepend apiSchemas = [\"MaterialBindingAPI\"]~%")
    (usd-write-indent stream indent)
    (format stream ")~%")
    (usd-write-indent stream indent)
    (format stream "{~%")
    (usd-write-indent stream a-ind)
    (format stream "double radius = ~a~%" (usd-double r))
    (usd-write-indent stream a-ind)
    (format stream "float3[] extent = [(~a, ~a, ~a), (~a, ~a, ~a)]~%"
            (usd-number (- r)) (usd-number (- r)) (usd-number (- r))
            (usd-number r) (usd-number r) (usd-number r))
    (usd-write-indent stream a-ind)
    (format stream "rel material:binding = <~a>~%" mat-path)
    (usd-write-indent stream indent)
    (format stream "}~%")))

(defun usd-write-native-cylinder (stream indent name object)
  "Emit UsdGeomCylinder (axis Y in Gendl's cylinder local frame: front-to-rear = Y)."
  (let* ((r (coerce (the-object object radius-1) 'double-float))
         (h (coerce (the-object object length) 'double-float))
         (hh (* 0.5d0 h))
         (mat-path (usd-register-material object))
         (a-ind (1+ indent)))
    (usd-write-indent stream indent)
    (format stream "def Cylinder \"~a\" (~%" (usd-prim-name name "Cylinder"))
    (usd-write-indent stream a-ind)
    (format stream "prepend apiSchemas = [\"MaterialBindingAPI\"]~%")
    (usd-write-indent stream indent)
    (format stream ")~%")
    (usd-write-indent stream indent)
    (format stream "{~%")
    (usd-write-indent stream a-ind)
    (format stream "uniform token axis = \"Y\"~%")
    (usd-write-indent stream a-ind)
    (format stream "double height = ~a~%" (usd-double h))
    (usd-write-indent stream a-ind)
    (format stream "double radius = ~a~%" (usd-double r))
    (usd-write-indent stream a-ind)
    (format stream "float3[] extent = [(~a, ~a, ~a), (~a, ~a, ~a)]~%"
            (usd-number (- r)) (usd-number (- hh)) (usd-number (- r))
            (usd-number r) (usd-number hh) (usd-number r))
    (usd-write-indent stream a-ind)
    (format stream "rel material:binding = <~a>~%" mat-path)
    (usd-write-indent stream indent)
    (format stream "}~%")))

(defun usd-write-native-cone (stream indent name object)
  (let* ((r (coerce (the-object object radius-1) 'double-float))
         (h (coerce (the-object object length) 'double-float))
         (hh (* 0.5d0 h))
         (mat-path (usd-register-material object))
         (a-ind (1+ indent)))
    (usd-write-indent stream indent)
    (format stream "def Cone \"~a\" (~%" (usd-prim-name name "Cone"))
    (usd-write-indent stream a-ind)
    (format stream "prepend apiSchemas = [\"MaterialBindingAPI\"]~%")
    (usd-write-indent stream indent)
    (format stream ")~%")
    (usd-write-indent stream indent)
    (format stream "{~%")
    (usd-write-indent stream a-ind)
    (format stream "uniform token axis = \"Y\"~%")
    (usd-write-indent stream a-ind)
    (format stream "double height = ~a~%" (usd-double h))
    (usd-write-indent stream a-ind)
    (format stream "double radius = ~a~%" (usd-double r))
    (usd-write-indent stream a-ind)
    (format stream "float3[] extent = [(~a, ~a, ~a), (~a, ~a, ~a)]~%"
            (usd-number (- r)) (usd-number (- hh)) (usd-number (- r))
            (usd-number r) (usd-number hh) (usd-number r))
    (usd-write-indent stream a-ind)
    (format stream "rel material:binding = <~a>~%" mat-path)
    (usd-write-indent stream indent)
    (format stream "}~%")))


;;
;; Prototype instancing helpers.
;;

(defun usd-prototype-key-for (object)
  (when (format-slot instance-prototypes?)
    (let ((key (or (usd-optional-message object :usd-prototype-key)
                   (usd-optional-message object :step-part-number))))
      (when key (usd-prim-name (princ-to-string key) "Proto")))))

(defun usd-register-prototype (proto-key object)
  "Ensure PROTO-KEY is registered in %prototypes% with its rendered body string."
  (let ((table (format-slot %prototypes%)))
    (unless (gethash proto-key table)
      (let* ((saved-indent (format-slot %indent%))
             (saved-in-proto (format-slot %in-prototype?%))
             (saved-stack (format-slot %prim-path-stack%))
             (body (with-output-to-string (*stream*)
                     (set-format-slot %in-prototype?% t)
                     (set-format-slot %prim-path-stack% (list proto-key "_Prototypes"))
                     (set-format-slot %indent% 2)
                     (usd-write-object-metadata *stream* 2 object)
                     (if (null (the-object object children))
                         (write-the-object object shape)
                         (let ((used (make-hash-table :test #'equal)))
                           (dolist (child (the-object object children))
                             (write-the-object child (cad-output-tree :from-root? nil :used-names used))))))))
        (set-format-slot %indent% saved-indent)
        (set-format-slot %in-prototype?% saved-in-proto)
        (set-format-slot %prim-path-stack% saved-stack)
        (setf (gethash proto-key table) body)
        (set-format-slot %prototype-order% (append (format-slot %prototype-order%) (list proto-key)))))
    (format nil "/_Prototypes/~a" proto-key)))

(defun usd-write-prototypes (stream)
  "Write top-level class \"_Prototypes\" block for instanced parts."
  (let ((keys (format-slot %prototype-order%))
        (table (format-slot %prototypes%)))
    (when keys
      (format stream "~%class \"_Prototypes\"~%{~%")
      (dolist (key keys)
        (format stream "    def Xform \"~a\"~%    {~%" key)
        (write-string (gethash key table) stream)
        (format stream "    }~%"))
      (format stream "}~%"))))


;;
;; UsdPhysics: pure-CL 3x3 symmetric Jacobi eigensolver and quaternion conversion.
;;

(defun usd-jacobi-eigensolve-3x3 (j00 j01 j02 j11 j12 j22)
  "Vector and Matrix (Values). Diagonalize the 3x3 real symmetric matrix `((J00 J01 J02) (J01 J11 J12) (J02 J12 J22))` using cyclic Jacobi rotations, returning `(values eigenvalues eigenvectors)` where `eigenvalues` is a 3-element double-float vector and `eigenvectors` is a 3x3 right-handed orthogonal matrix (`det = +1`) whose columns are unit principal axes."
  (let ((a (make-array '(3 3) :element-type 'double-float :initial-element 0d0))
        (v (make-array '(3 3) :element-type 'double-float :initial-element 0d0)))
    (setf (aref a 0 0) (coerce j00 'double-float)
          (aref a 0 1) (coerce j01 'double-float)
          (aref a 0 2) (coerce j02 'double-float)
          (aref a 1 0) (coerce j01 'double-float)
          (aref a 1 1) (coerce j11 'double-float)
          (aref a 1 2) (coerce j12 'double-float)
          (aref a 2 0) (coerce j02 'double-float)
          (aref a 2 1) (coerce j12 'double-float)
          (aref a 2 2) (coerce j22 'double-float)
          (aref v 0 0) 1d0 (aref v 1 1) 1d0 (aref v 2 2) 1d0)
    (let ((scale (max 1d0
                      (abs (aref a 0 0)) (abs (aref a 1 1)) (abs (aref a 2 2))
                      (abs (aref a 0 1)) (abs (aref a 0 2)) (abs (aref a 1 2)))))
      (dotimes (sweep 50)
        (declare (ignorable sweep))
        (let* ((a01 (abs (aref a 0 1)))
               (a02 (abs (aref a 0 2)))
               (a12 (abs (aref a 1 2)))
               (max-off (max a01 a02 a12)))
          (when (<= max-off (* 1d-14 scale))
            (return))
          (multiple-value-bind (p q)
              (cond ((>= a01 (max a02 a12)) (values 0 1))
                    ((>= a02 a12)           (values 0 2))
                    (t                      (values 1 2)))
            (let* ((apq (aref a p q))
                   (app (aref a p p))
                   (aqq (aref a q q))
                   (tau (/ (- aqq app) (* 2d0 apq)))
                   (tt (if (>= tau 0d0)
                           (/ 1d0 (+ tau (sqrt (+ 1d0 (* tau tau)))))
                           (/ -1d0 (+ (- tau) (sqrt (+ 1d0 (* tau tau)))))))
                   (c (/ 1d0 (sqrt (+ 1d0 (* tt tt)))))
                   (s (* tt c)))
              (setf (aref a p p) (- app (* tt apq))
                    (aref a q q) (+ aqq (* tt apq))
                    (aref a p q) 0d0
                    (aref a q p) 0d0)
              (dotimes (r 3)
                (unless (or (= r p) (= r q))
                  (let ((arp (aref a r p))
                        (arq (aref a r q)))
                    (setf (aref a r p) (- (* c arp) (* s arq))
                          (aref a p r) (aref a r p)
                          (aref a r q) (+ (* s arp) (* c arq))
                          (aref a q r) (aref a r q)))))
              (dotimes (r 3)
                (let ((vrp (aref v r p))
                      (vrq (aref v r q)))
                  (setf (aref v r p) (- (* c vrp) (* s vrq))
                        (aref v r q) (+ (* s vrp) (* c vrq))))))))))
    ;; Ensure right-handed basis (det(V) = +1)
    (let ((det (+ (* (aref v 0 0) (- (* (aref v 1 1) (aref v 2 2)) (* (aref v 1 2) (aref v 2 1))))
                  (- (* (aref v 0 1) (- (* (aref v 1 0) (aref v 2 2)) (* (aref v 1 2) (aref v 2 0)))))
                  (* (aref v 0 2) (- (* (aref v 1 0) (aref v 2 1)) (* (aref v 1 1) (aref v 2 0)))))))
      (when (< det 0d0)
        (dotimes (r 3)
          (setf (aref v r 2) (- (aref v r 2))))))
    (let ((evals (make-array 3 :element-type 'double-float)))
      (setf (aref evals 0) (max 0d0 (aref a 0 0))
            (aref evals 1) (max 0d0 (aref a 1 1))
            (aref evals 2) (max 0d0 (aref a 2 2)))
      (values evals v))))

(defun usd-rotation-matrix-to-quat (r)
  "List of 4 Double-Floats. Convert a 3x3 proper rotation matrix R (columns = rotated axes) to a unit quaternion `(w x y z)` matching OpenUSD `GfQuatf`."
  (let* ((m00 (coerce (aref r 0 0) 'double-float))
         (m11 (coerce (aref r 1 1) 'double-float))
         (m22 (coerce (aref r 2 2) 'double-float))
         (m01 (coerce (aref r 0 1) 'double-float))
         (m10 (coerce (aref r 1 0) 'double-float))
         (m02 (coerce (aref r 0 2) 'double-float))
         (m20 (coerce (aref r 2 0) 'double-float))
         (m12 (coerce (aref r 1 2) 'double-float))
         (m21 (coerce (aref r 2 1) 'double-float))
         (tr (+ m00 m11 m22))
         w x y z)
    (cond
      ((> tr 0d0)
       (let ((s (* 2d0 (sqrt (+ tr 1d0)))))
         (setq w (* 0.25d0 s)
               x (/ (- m21 m12) s)
               y (/ (- m02 m20) s)
               z (/ (- m10 m01) s))))
      ((and (> m00 m11) (> m00 m22))
       (let ((s (* 2d0 (sqrt (+ 1d0 m00 (- m11) (- m22))))))
         (setq w (/ (- m21 m12) s)
               x (* 0.25d0 s)
               y (/ (+ m01 m10) s)
               z (/ (+ m02 m20) s))))
      ((> m11 m22)
       (let ((s (* 2d0 (sqrt (+ 1d0 m11 (- m00) (- m22))))))
         (setq w (/ (- m02 m20) s)
               x (/ (+ m01 m10) s)
               y (* 0.25d0 s)
               z (/ (+ m12 m21) s))))
      (t
       (let ((s (* 2d0 (sqrt (+ 1d0 m22 (- m00) (- m11))))))
         (setq w (/ (- m10 m01) s)
               x (/ (+ m02 m20) s)
               y (/ (+ m12 m21) s)
               z (* 0.25d0 s)))))
    (let ((norm (sqrt (+ (* w w) (* x x) (* y y) (* z z)))))
      (if (> norm 1d-12)
          (progn
            (setq w (/ w norm) x (/ x norm) y (/ y norm) z (/ z norm))
            (when (< w 0d0)
              (setq w (- w) x (- x) y (- y) z (- z)))
            (list w x y z))
          (list 1d0 0d0 0d0 0d0)))))

(defgeneric usd-object-physics-data (object)
  (:documentation "Plist or NIL. Return `(:mass M :center-of-mass (cx cy cz) :diagonal-inertia (i1 i2 i3) :principal-axes (w x y z))` in OBJECT's local coordinate frame, or `nil` if OBJECT has no mass properties.")
  (:method (object)
    (declare (ignore object))
    nil))

(defun usd-write-physics-attrs (stream indent phys)
  "Write UsdPhysics PhysicsMassAPI attributes from PHYS plist to STREAM."
  (when phys
    (let ((mass (getf phys :mass))
          (com (getf phys :center-of-mass))
          (diag (getf phys :diagonal-inertia))
          (axes (getf phys :principal-axes)))
      (when (and mass (numberp mass) (> mass 0d0))
        (usd-write-indent stream indent)
        (format stream "float physics:mass = ~a~%" (usd-number mass)))
      (when com
        (usd-write-indent stream indent)
        (format stream "point3f physics:centerOfMass = (~a, ~a, ~a)~%"
                (usd-number (first com)) (usd-number (second com)) (usd-number (third com))))
      (when diag
        (usd-write-indent stream indent)
        (format stream "float3 physics:diagonalInertia = (~a, ~a, ~a)~%"
                (usd-number (first diag)) (usd-number (second diag)) (usd-number (third diag))))
      (when axes
        (usd-write-indent stream indent)
        (format stream "quatf physics:principalAxes = (~a, ~a, ~a, ~a)~%"
                (usd-number (first axes)) (usd-number (second axes))
                (usd-number (third axes)) (usd-number (fourth axes)))))))


;;
;; Parametric variantSets helpers.
;;

(defun usd-normalize-variant-set (spec)
  "Normalize a variant-set SPEC into (values set-name default-name choices-alist).
Accepted forms:
  (set-name :default def-name :choices ((choice-name . object) ...))
  (set-name :default def-name ((choice-name . object) ...))
  (set-name ((choice-name . object) ...))"
  (let* ((raw-set (first spec))
         (rest-spec (rest spec))
         (set-name (usd-prim-name (if (symbolp raw-set) (string-downcase (symbol-name raw-set)) (princ-to-string raw-set))
                                  "VariantSet"))
         (default-raw nil)
         (choices nil))
    (loop while (and rest-spec (keywordp (first rest-spec)))
          do (let ((k (pop rest-spec))
                   (v (pop rest-spec)))
               (case k
                 (:default (setq default-raw v))
                 (:choices (setq choices v)))))
    (when (and (null choices) rest-spec)
      (setq choices (first rest-spec)))
    (let* ((norm-choices
             (mapcar #'(lambda (entry)
                         (let* ((k (car entry))
                                (cname (usd-prim-name
                                         (if (symbolp k) (string-downcase (symbol-name k)) (princ-to-string k))
                                         "Variant")))
                           (cons cname (cdr entry))))
                     choices))
           (default-name
             (if default-raw
                 (usd-prim-name
                   (if (symbolp default-raw) (string-downcase (symbol-name default-raw)) (princ-to-string default-raw))
                   "Variant")
                 (caar norm-choices))))
      (values set-name default-name norm-choices))))


;;
;; Stage header and cameras.
;;

(defun usd-write-stage-header (stream)
  (let ((root-prim (usd-prim-name (format-slot default-prim) "World"))
        (up (ecase (format-slot up-axis) (:z "Z") (:y "Y")))
        (mpu (coerce (format-slot meters-per-unit) 'double-float))
        (doc (format-slot doc)))
    (format stream "#usda 1.0~%(~%")
    (format stream "    defaultPrim = \"~a\"~%" root-prim)
    (when (and (stringp doc) (plusp (length doc)))
      (format stream "    doc = \"~a\"~%" (usd-escape-string doc)))
    (format stream "    kilogramsPerUnit = 1~%")
    (format stream "    metersPerUnit = ~a~%" (usd-double mpu))
    (format stream "    upAxis = \"~a\"~%" up)
    (format stream ")~%~%")))

(defun usd-write-camera (stream indent name position target up fov-degrees)
  "Write a UsdGeomCamera looking from POSITION toward TARGET with screen UP."
  (let* ((gaze (subtract-vectors target position))
         (gaze-len (length-vector gaze)))
    (when (> gaze-len 1d-9)
      (let* ((back (scalar*vector (/ -1d0 gaze-len) gaze)) ; camera looks down -Z, so +Z = -gaze
             (right-raw (cross-vectors up back))
             (right-len (length-vector right-raw))
             (right (if (> right-len 1d-9)
                        (scalar*vector (/ 1d0 right-len) right-raw)
                        (make-vector 1d0 0d0 0d0)))
             (cam-up (cross-vectors back right))
             (fov-rad (* (coerce (or fov-degrees 45d0) 'double-float) (/ pi 180d0)))
             (v-aperture 24d0)
             (h-aperture 36d0)
             (focal (/ (* 0.5d0 v-aperture) (max 1d-4 (tan (* 0.5d0 fov-rad)))))
             (a-ind (1+ indent)))
        (usd-write-indent stream indent)
        (format stream "def Camera \"~a\"~%" (usd-prim-name name "Camera"))
        (usd-write-indent stream indent)
        (format stream "{~%")
        (usd-write-indent stream a-ind)
        (format stream "float2 clippingRange = (0.1, 100000)~%")
        (usd-write-indent stream a-ind)
        (format stream "float focalLength = ~a~%" (usd-number focal))
        (usd-write-indent stream a-ind)
        (format stream "float horizontalAperture = ~a~%" (usd-number h-aperture))
        (usd-write-indent stream a-ind)
        (format stream "float verticalAperture = ~a~%" (usd-number v-aperture))
        (usd-write-indent stream a-ind)
        (format stream "matrix4d xformOp:transform = ( (~a, ~a, ~a, 0), (~a, ~a, ~a, 0), (~a, ~a, ~a, 0), (~a, ~a, ~a, 1) )~%"
                (usd-double (get-x right)) (usd-double (get-y right)) (usd-double (get-z right))
                (usd-double (get-x cam-up)) (usd-double (get-y cam-up)) (usd-double (get-z cam-up))
                (usd-double (get-x back)) (usd-double (get-y back)) (usd-double (get-z back))
                (usd-double (get-x position)) (usd-double (get-y position)) (usd-double (get-z position)))
        (usd-write-indent stream a-ind)
        (format stream "uniform token[] xformOpOrder = [\"xformOp:transform\"]~%")
        (usd-write-indent stream indent)
        (format stream "}~%")))))

(defun usd-node-name-hint (object)
  "Human-meaningful name hint for OBJECT's prim."
  (or (ignore-errors
        (let ((rp (the-object object root-path)))
          (when (and (consp rp) (first rp))
            (let ((head (first rp)))
              (if (and (consp head) (symbolp (first head)))
                  (format nil "~a_~a" (first head) (second head))
                  (princ-to-string head))))))
      (symbol-name (class-name (class-of object)))))


;;
;; Lenses.
;;

(define-lens (usd t) ()
  :output-functions
  ((cad-output (&key (header? t)) (declare (ignore header?)))
   (cad-output-tree (&key (from-root? t) used-names) (declare (ignore from-root? used-names)))
   (shape (&rest args) (declare (ignore args)))))


(defun usd-write-root-custom-attrs (stream indent)
  (let ((attrs (format-slot custom-attributes))
        (ns (usd-prim-name (format-slot custom-namespace) "gendl")))
    (when attrs
      (let ((pairs (if (and (consp (first attrs)) (not (keywordp (first attrs))))
                       attrs
                       (loop for (k v) on attrs by #'cddr collect (cons k v)))))
        (dolist (pair pairs)
          (let* ((raw-k (car pair))
                 (val (cdr pair))
                 (k-str (if (stringp raw-k)
                            raw-k
                            (usd-attr-name raw-k)))
                 (full-name (if (find #\: k-str)
                                k-str
                                (format nil "~a:~a" ns k-str))))
            (usd-write-custom-attr stream indent full-name val)))))))

(define-lens (usd base-object) ()
  :output-functions
  ((cad-output
    (&key (header? t))
    (let* ((root-prim (usd-prim-name (format-slot default-prim) "World"))
           (y-up? (eq (format-slot up-axis) :y))
           (vspecs (format-slot variants)))
      (if vspecs
          (let* ((norm-sets (mapcar #'(lambda (sp)
                                        (multiple-value-bind (sn dn ch) (usd-normalize-variant-set sp)
                                          (list sn dn ch)))
                                    vspecs))
                 (vbody (with-output-to-string (*stream*)
                          (dolist (vset norm-sets)
                            (destructuring-bind (set-name default-name choices) vset
                              (declare (ignore default-name))
                              (format *stream* "    variantSet \"~a\" = {~%" set-name)
                              (dolist (choice choices)
                                (let ((cname (car choice))
                                      (obj (cdr choice))
                                      (vused (make-hash-table :test #'equal)))
                                  (format *stream* "        \"~a\" {~%" cname)
                                  (when y-up?
                                    (format *stream* "            def Xform \"ZUpToYUp\"~%            {~%")
                                    (format *stream* "                float xformOp:rotateX = -90~%")
                                    (format *stream* "                uniform token[] xformOpOrder = [\"xformOp:rotateX\"]~%"))
                                  (set-format-slot %prim-path-stack% (if y-up? (list "ZUpToYUp" root-prim) (list root-prim)))
                                  (set-format-slot %indent% (if y-up? 4 3))
                                  (when obj
                                    (write-the-object obj (cad-output-tree :from-root? t :used-names vused)))
                                  (when y-up?
                                    (format *stream* "            }~%"))
                                  (format *stream* "        }~%")))
                              (format *stream* "    }~%"))))))
            (when header? (usd-write-stage-header *stream*))
            (usd-write-prototypes *stream*)
            (format *stream* "def Xform \"~a\" (~%" root-prim)
            (format *stream* "    variants = {~%")
            (dolist (vset norm-sets)
              (format *stream* "        string ~a = \"~a\"~%" (first vset) (second vset)))
            (format *stream* "    }~%")
            (format *stream* "    prepend variantSets = [~{\"~a\"~^, ~}]~%" (mapcar #'first norm-sets))
            (format *stream* ")~%{~%")
            (usd-write-root-custom-attrs *stream* 1)
            (write-string vbody *stream*)
            (usd-write-looks *stream* 1)
            (format *stream* "}~%"))
          (let* ((used (make-hash-table :test #'equal))
                 (body (with-output-to-string (*stream*)
                         (set-format-slot %prim-path-stack% (if y-up? (list "ZUpToYUp" root-prim) (list root-prim)))
                         (set-format-slot %indent% (if y-up? 2 1))
                         (write-the (cad-output-tree :from-root? t :used-names used)))))
            (when header? (usd-write-stage-header *stream*))
            (usd-write-prototypes *stream*)
            (format *stream* "def Xform \"~a\"~%{~%" root-prim)
            (usd-write-root-custom-attrs *stream* 1)
            (when y-up?
              ;; Turn Z-up model coordinates into Y-up stage coordinates (-90 deg about +X)
              (format *stream* "    def Xform \"ZUpToYUp\"~%    {~%")
              (format *stream* "        float xformOp:rotateX = -90~%")
              (format *stream* "        uniform token[] xformOpOrder = [\"xformOp:rotateX\"]~%"))
            (write-string body *stream*)
            (when y-up?
              (format *stream* "    }~%"))
            (usd-write-looks *stream* 1)
            (format *stream* "}~%")))))

   (cad-output-tree
    (&key (from-root? t) used-names)
    (let* ((indent (format-slot %indent%))
           (used (or used-names (make-hash-table :test #'equal)))
           (prim-name (usd-unique-child-name (usd-node-name-hint self) used))
           (center (if from-root? (the center) (the local-center*)))
           (orientation (if from-root? (the orientation*) (the local-orientation*)))
           (proto-key (usd-prototype-key-for self)))
      (cond
        (proto-key
         (let ((proto-path (usd-register-prototype proto-key self))
               (a-ind (1+ indent)))
           (usd-write-indent *stream* indent)
           (format *stream* "def Xform \"~a\" (~%" prim-name)
           (usd-write-indent *stream* a-ind)
           (format *stream* "instanceable = true~%")
           (usd-write-indent *stream* a-ind)
           (format *stream* "prepend references = <~a>~%" proto-path)
           (usd-write-indent *stream* indent)
           (format *stream* ")~%")
           (usd-write-indent *stream* indent)
           (format *stream* "{~%")
           (usd-write-xform-ops *stream* a-ind orientation center)
           (usd-write-indent *stream* indent)
           (format *stream* "}~%")))
        (t
         (let* ((child-ind (1+ indent))
                (child-used (make-hash-table :test #'equal))
                (phys (when (format-slot physics?) (usd-object-physics-data self)))
                (phys-apis (when phys
                             (if (format-slot physics-rigid-body?)
                                 '("PhysicsRigidBodyAPI" "PhysicsMassAPI")
                                 '("PhysicsMassAPI")))))
           (usd-write-indent *stream* indent)
           (if phys-apis
               (progn
                 (format *stream* "def Xform \"~a\" (~%" prim-name)
                 (usd-write-indent *stream* child-ind)
                 (format *stream* "prepend apiSchemas = [~{\"~a\"~^, ~}]~%" phys-apis)
                 (usd-write-indent *stream* indent)
                 (format *stream* ")~%"))
               (format *stream* "def Xform \"~a\"~%" prim-name))
           (usd-write-indent *stream* indent)
           (format *stream* "{~%")
           (usd-write-xform-ops *stream* child-ind orientation center)
           (when phys (usd-write-physics-attrs *stream* child-ind phys))
           (usd-write-object-metadata *stream* child-ind self)
           (let ((saved-stack (format-slot %prim-path-stack%)))
             (set-format-slot %prim-path-stack% (cons prim-name saved-stack))
             (set-format-slot %indent% child-ind)
             (if (null (the children))
                 (write-the shape)
                 (dolist (child (the children))
                   (write-the-object child (cad-output-tree :from-root? nil :used-names child-used))))
             (set-format-slot %indent% indent)
             (set-format-slot %prim-path-stack% saved-stack))
           (usd-write-indent *stream* indent)
           (format *stream* "}~%"))))))

   (shape
    ()
    (usd-write-welded-object-mesh *stream* (format-slot %indent%) "Mesh" self))))


(define-lens (usd base-drawing) ()
  :output-functions
  ((cad-output
    (&key (header? t))
    (let* ((root-prim (usd-prim-name (format-slot default-prim) "World"))
           (y-up? (eq (format-slot up-axis) :y))
           (used (make-hash-table :test #'equal))
           (body (with-output-to-string (*stream*)
                   (set-format-slot %prim-path-stack% (if y-up? (list "ZUpToYUp" root-prim) (list root-prim)))
                   (set-format-slot %indent% (if y-up? 2 1))
                   (dolist (view (the views))
                     (dolist (root (ensure-list (the-object view object-roots)))
                       (write-the-object root (cad-output-tree :from-root? t :used-names used)))
                     (dolist (leaf (ensure-list (the-object view objects)))
                       (write-the-object leaf (cad-output-tree :from-root? t :used-names used)))))))
      (when header? (usd-write-stage-header *stream*))
      (usd-write-prototypes *stream*)
      (format *stream* "def Xform \"~a\"~%{~%" root-prim)
      ;; Cameras from drawing viewpoints
      (let ((vps (ignore-errors (the viewpoints)))
            (center (or (ignore-errors (the 3d-box-center)) (make-point 0 0 0))))
        (when vps
          (format *stream* "    def Scope \"Cameras\"~%    {~%")
          (let ((cam-used (make-hash-table :test #'equal)))
            (mapc #'(lambda (key vp)
                      (let* ((pos (getf vp :point))
                             (vec (getf (ignore-errors (the view-vectors)) key))
                             (up (if (and vec
                                          (or (same-direction-vectors? vec *nominal-z-vector*)
                                              (same-direction-vectors? vec *nominal-z-vector-r*)))
                                     *nominal-y-vector*
                                     *nominal-z-vector*))
                             (pos (if y-up? (z-up->y-up pos) pos))
                             (tgt (if y-up? (z-up->y-up center) center))
                             (up (if y-up? (z-up->y-up up) up))
                             (fov (or (getf vp :field-of-view) 45d0))
                             (cname (usd-unique-child-name (format nil "View_~a" (string-upcase (string key))) cam-used)))
                        (usd-write-camera *stream* 2 cname pos tgt up fov)))
                  (plist-keys vps)
                  (plist-values vps)))
          (format *stream* "    }~%")))
      (when y-up?
        (format *stream* "    def Xform \"ZUpToYUp\"~%    {~%")
        (format *stream* "        float xformOp:rotateX = -90~%")
        (format *stream* "        uniform token[] xformOpOrder = [\"xformOp:rotateX\"]~%"))
      (write-string body *stream*)
      (when y-up?
        (format *stream* "    }~%"))
      (usd-write-looks *stream* 1)
      (format *stream* "}~%")))))


;;
;; Primitive specializations.
;;

(define-lens (usd box) ()
  :output-functions
  ((shape ()
    (if (format-slot native-primitives?)
        (usd-write-native-cube *stream* (format-slot %indent%) "Box" self)
        (usd-write-welded-object-mesh *stream* (format-slot %indent%) "Mesh" self)))))

(define-lens (usd sphere) ()
  :output-functions
  ((shape ()
    (if (and (format-slot native-primitives?) (the simple?))
        (usd-write-native-sphere *stream* (format-slot %indent%) "Sphere" self)
        (usd-write-welded-object-mesh *stream* (format-slot %indent%) "Mesh" self)))))

(define-lens (usd cylinder) ()
  :output-functions
  ((shape ()
    (if (and (format-slot native-primitives?) (the simple?))
        (usd-write-native-cylinder *stream* (format-slot %indent%) "Cylinder" self)
        (usd-write-welded-object-mesh *stream* (format-slot %indent%) "Mesh" self)))))

(define-lens (usd cone) ()
  :output-functions
  ((shape ()
    (if (and (format-slot native-primitives?) (the simple?) (zerop (the radius-2)))
        (usd-write-native-cone *stream* (format-slot %indent%) "Cone" self)
        (usd-write-welded-object-mesh *stream* (format-slot %indent%) "Mesh" self)))))


;;
;; 1D geometry (UsdGeomBasisCurves) and points.
;;

(define-lens (usd line) ()
  :output-functions
  ((shape ()
    (let ((pts (mapcar #'(lambda (p) (the (global-to-local* p)))
                       (list (the start) (the end)))))
      (usd-write-basis-curves-prim *stream* (format-slot %indent%) "Line" (list pts) self)))))

(define-lens (usd point) ()
  :output-functions
  ((shape ()
    (let* ((mat-path (usd-register-material self))
           (indent (format-slot %indent%))
           (a-ind (1+ indent)))
      (usd-write-indent *stream* indent)
      (format *stream* "def Points \"Point\" (~%")
      (usd-write-indent *stream* a-ind)
      (format *stream* "prepend apiSchemas = [\"MaterialBindingAPI\"]~%")
      (usd-write-indent *stream* indent)
      (format *stream* ")~%")
      (usd-write-indent *stream* indent)
      (format *stream* "{~%")
      (usd-write-indent *stream* a-ind)
      (format *stream* "float3[] extent = [(0, 0, 0), (0, 0, 0)]~%")
      (usd-write-indent *stream* a-ind)
      (format *stream* "point3f[] points = [(0, 0, 0)]~%")
      (usd-write-indent *stream* a-ind)
      (format *stream* "float[] widths = [~a]~%" (usd-number *usd-default-curve-width*))
      (usd-write-indent *stream* a-ind)
      (format *stream* "rel material:binding = <~a>~%" mat-path)
      (usd-write-indent *stream* indent)
      (format *stream* "}~%")))))

(define-lens (usd arc) ()
  :output-functions
  ((shape ()
    (let ((curves (mapcar #'(lambda (bezier)
                              (mapcar #'(lambda (pt) (the (global-to-local* pt)))
                                      (the-object bezier (equi-spaced-points *curve-chords*))))
                          (list-elements (the beziers)))))
      (usd-write-basis-curves-prim *stream* (format-slot %indent%) "Arc" curves self)))))

(define-lens (usd ellipse) ()
  :output-functions
  ((shape ()
    (let ((curves (mapcar #'(lambda (bezier)
                              (mapcar #'(lambda (pt) (the (global-to-local* pt)))
                                      (the-object bezier (equi-spaced-points *curve-chords*))))
                          (list-elements (the beziers)))))
      (usd-write-basis-curves-prim *stream* (format-slot %indent%) "Ellipse" curves self)))))

(define-lens (usd bezier-curve) ()
  :output-functions
  ((shape ()
    (let ((pts (mapcar #'(lambda (pt) (the (global-to-local* pt)))
                       (the (equi-spaced-points 17)))))
      (usd-write-basis-curves-prim *stream* (format-slot %indent%) "BezierCurve" (list pts) self)))))

(define-lens (usd global-polyline) ()
  :output-functions
  ((shape ()
    (let ((pts (mapcar #'(lambda (pt) (the (global-to-local* pt)))
                       (the vertex-list))))
      (usd-write-basis-curves-prim *stream* (format-slot %indent%) "Polyline" (list pts) self)))))

(define-lens (usd global-filleted-polyline) ()
  :output-functions
  ((shape ()
    (let ((pts (mapcar #'(lambda (pt) (the (global-to-local* pt)))
                       (the interpolated-points))))
      (usd-write-basis-curves-prim *stream* (format-slot %indent%) "FilletedPolyline" (list pts) self)))))


;;
;; Polygonal / Subdivision-cage IFS objects (ifs-output-mixin).
;;

(define-lens (usd ifs-output-mixin) ()
  :output-functions
  ((shape ()
    (let* ((scheme (usd-object-subdivision-scheme self))
           (dc (ignore-errors (the display-controls))))
      (if (string/= scheme "none")
          ;; Subdivision cage: preserve original n-gon / quad faces from ifs-array & ifs-indices!
          (let* ((raw-pts (the ifs-array))
                 (local-pts (map 'vector #'(lambda (pt) (the (global-to-local* pt))) raw-pts))
                 (raw-faces (the ifs-indices))
                 (counts (mapcar #'length raw-faces))
                 (indices (apply #'append raw-faces)))
            (usd-write-mesh-prim *stream* (format-slot %indent%) "SubdivMesh"
                                 local-pts counts indices self
                                 :subdivision-scheme scheme
                                 :crease-indices (getf dc :crease-indices)
                                 :crease-lengths (getf dc :crease-lengths)
                                 :crease-sharpnesses (getf dc :crease-sharpnesses)))
          ;; Polygonal mesh: weld and orient cleanly outward via stl-mesh
          (usd-write-welded-object-mesh *stream* (format-slot %indent%) "Mesh" self))))))


;;
;; High-level convenience API (.usda string, .usdz octets, and file writers).
;;

(defun usd-string (object &rest format-args)
  "String. Render OBJECT (a `base-object` or `base-drawing`) to an OpenUSD ASCII (`.usda`) string, passing FORMAT-ARGS to the `usd` format."
  (with-output-to-string (stream)
    (let ((*%format%* (apply #'make-object 'usd format-args))
          (*read-default-float-format* 'double-float)
          (*stream* stream))
      (write-the-object object cad-output))))

(defun usdz-octets (object &rest args &key (root-name "scene.usda") extra-entries &allow-other-keys)
  "Octet Vector. Render OBJECT to a 64-byte-aligned uncompressed USDZ archive byte vector. ROOT-NAME defaults to `\"scene.usda\"`; EXTRA-ENTRIES is an optional list of `(filename . data)` pairs packed after ROOT-NAME; remaining keywords pass to the `usd` format."
  (let ((format-args (copy-list args)))
    (remf format-args :root-name)
    (remf format-args :extra-entries)
    ;; Default to Y-up for .usdz unless caller explicitly specified :up-axis
    (unless (getf format-args :up-axis)
      (setq format-args (list* :up-axis :y format-args)))
    (let ((usda (apply #'usd-string object format-args)))
      (pack-usdz (cons (cons root-name usda) extra-entries)))))

(defun write-usdz (object file &rest args)
  "Pathname and Integer (Values). Write OBJECT as a 64-byte-aligned uncompressed USDZ archive to FILE, returning `(values pathname byte-count)`."
  (let ((octets (apply #'usdz-octets object args)))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8)
                              :if-exists :supersede :if-does-not-exist :create)
      (write-sequence octets out))
    (values (pathname file) (length octets))))

(defun write-usd (object file &rest args)
  "Pathname and Integer (Values). Write OBJECT to FILE as OpenUSD: emits a 64-byte-aligned `.usdz` archive when FILE has extension `.usdz`, otherwise ASCII `.usda`, returning `(values pathname size)`."
  (let* ((path (pathname file))
         (ext (string-downcase (or (pathname-type path) "usda"))))
    (if (string= ext "usdz")
        (apply #'write-usdz object path args)
        (let ((usda (apply #'usd-string object args)))
          (with-open-file (out path :direction :output :external-format :utf-8
                                    :if-exists :supersede :if-does-not-exist :create)
            (write-string usda out))
          (values path (length usda))))))
