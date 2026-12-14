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

(defparameter *usd-default-sections* nil
  "Integer or NIL. Optional override for OpenUSD circular facet count. When NIL (default), follows `*stl-sections*` (default 96).")

(defparameter *usd-default-min-sections* 12
  "Integer. Target facets around a full circle when an explicit `:max-triangles` budget steps down resolution.")

(defparameter *usd-default-max-triangles* nil
  "Integer or NIL. Optional scene-level soft triangle threshold for OpenUSD mesh emission (default NIL, unbounded). When non-nil, once unique emitted mesh triangles exceed this threshold, subsequent curved primitives step down to `(min sections min-sections)` — overriding an explicit `:sections` value — and emit a single warning.")

(defparameter *usd-dedup-min-triangles* 24
  "Integer. Minimum triangle count for automatic repeated-mesh prototype deduplication.")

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
          (sections (or *usd-default-sections* *stl-sections*)
           "Integer. Facets around a full circle when meshing curved primitives (defaults to `*usd-default-sections*` when non-nil, otherwise `*stl-sections*`).")
          (min-sections *usd-default-min-sections*
           "Integer. Target facets around a full circle when an explicit `:max-triangles` budget steps down resolution.")
          (max-triangles *usd-default-max-triangles*
           "Integer or NIL. Optional scene-level soft triangle threshold; when exceeded, subsequent curved primitives step down to `(min sections min-sections)` and emit one warning. NIL (default) disables the budget.")
          (deduplicate-meshes? t
           "Boolean. When true (default), identical repeated meshes exceeding `*usd-dedup-min-triangles*` share a prototype under `/_Prototypes` so each instance's composed mesh prim path is `/.../Mesh/Mesh` instead of `/.../Mesh`.")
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
          (%indent% 0)
          (%triangle-count% 0)
          (%budget-warned?% nil)
          (%class-info-cache% (make-hash-table :test #'eq))
          (%mesh-cache% (make-hash-table :test #'equal))
          (%mesh-dedup% (make-hash-table :test #'equal))
          (%mesh-proto-counter% 0)
          (%segments% nil)))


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

(defparameter *usd-indent-strings*
  (coerce (loop for i from 0 below 16
                collect (make-string (* 4 i) :initial-element #\Space))
          'simple-vector))

(defun usd-write-indent (stream level)
  (if (and (>= level 0) (< level 16))
      (write-string (svref *usd-indent-strings* level) stream)
      (dotimes (i (* 4 level))
        (declare (ignorable i))
        (write-char #\Space stream))))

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

(defun usd-write-escaped-string (stream str)
  "Write STR to STREAM escaped for placement inside a double-quoted .usda string literal."
  (dotimes (i (length str))
    (let* ((ch (char str i))
           (code (char-code ch)))
      (cond ((char= ch #\\) (write-string "\\\\" stream))
            ((char= ch #\") (write-string "\\\"" stream))
            ((char= ch #\Newline) (write-string "\\n" stream))
            ((char= ch #\Return) (write-string "\\r" stream))
            ((char= ch #\Tab) (write-string "\\t" stream))
            ((< code 32) (write-char #\Space stream))
            (t (write-char ch stream))))))

(defun usd-escape-string (str)
  "Escape STR for placement inside a double-quoted .usda string literal."
  (with-output-to-string (out)
    (usd-write-escaped-string out str)))

(defparameter *usd-pow10*
  #(1 10 100 1000 10000 100000 1000000 10000000 100000000 1000000000
    10000000000 100000000000 1000000000000))

(defun usd-write-uint (stream n)
  "Write non-negative integer N to STREAM without format overhead."
  (declare (type (integer 0) n))
  (multiple-value-bind (q r) (truncate n 10)
    (when (plusp q)
      (usd-write-uint stream q))
    (write-char (code-char (+ 48 r)) stream)))

(defun usd-write-int (stream n)
  "Write signed integer N to STREAM without format overhead."
  (declare (type integer n))
  (cond ((minusp n)
         (write-char #\- stream)
         (usd-write-uint stream (- n)))
        (t
         (usd-write-uint stream n))))

(defun %usd-write-scaled-decimal (stream negative-p scaled scale)
  "Write non-negative integer SCALED / SCALE to STREAM, stripping trailing fractional zeros."
  (declare (type integer scaled scale))
  (cond ((zerop scaled)
         (write-char #\0 stream))
        (t
         (when negative-p
           (write-char #\- stream))
         (multiple-value-bind (int-part frac-part) (truncate scaled scale)
           (usd-write-uint stream int-part)
           (when (plusp frac-part)
             (write-char #\. stream)
             (let ((div (truncate scale 10))
                   (rem frac-part))
               (loop while (plusp rem)
                     do (multiple-value-bind (q r) (truncate rem div)
                          (write-char (code-char (+ 48 q)) stream)
                          (setq rem r
                                div (truncate div 10))))))))))

(defun usd-write-fixed (stream d decimals)
  "Write finite double-float D rounded to DECIMALS fractional digits, stripping trailing zeros. Exact midpoint ties round half to even via `round` on `(rational (abs d))`."
  (declare (type double-float d) (type fixnum decimals))
  (let* ((scale (svref *usd-pow10* decimals))
         (scaled (round (* (rational (abs d)) scale))))
    (%usd-write-scaled-decimal stream (minusp d) scaled scale)))

(defun %usd-write-shortest-fixed (stream d max-decimals)
  "Write finite non-zero double-float D (1e-5 <= |D| < 1e9) using the fewest fractional digits up to MAX-DECIMALS whose decimal value lies within half an ulp of |D| under IEEE-754 ties-to-even; otherwise fall back to exact MAX-DECIMALS rounding."
  (declare (type double-float d) (type fixnum max-decimals))
  (let ((abs-d (abs d))
        (neg-p (minusp d)))
    (multiple-value-bind (sig exp sign) (integer-decode-float abs-d)
      (declare (ignore sign))
      (let* ((even-p (evenp sig))
             (lo-num (if (= sig #.(ash 1 52))
                         (1- (ash sig 2))
                         (* 2 (1- (ash sig 1)))))
             (hi-num (+ (ash sig 2) 2))
             (mid-num (ash sig 2))
             (pow2 (ash 1 (- 2 exp)))
             (lo-scaled lo-num)
             (hi-scaled hi-num)
             (mid-scaled mid-num))
        (loop for k fixnum from 0 to max-decimals
              do (let ((m-min (if even-p
                                  (ceiling lo-scaled pow2)
                                  (1+ (floor lo-scaled pow2))))
                       (m-max (if even-p
                                  (floor hi-scaled pow2)
                                  (1- (ceiling hi-scaled pow2)))))
                   (when (<= m-min m-max)
                     (let* ((m-mid (round mid-scaled pow2))
                            (m (min m-max (max m-min m-mid))))
                       (%usd-write-scaled-decimal stream neg-p m (svref *usd-pow10* k))
                       (return-from %usd-write-shortest-fixed nil))))
                 (unless (= k max-decimals)
                   (setq lo-scaled (* lo-scaled 10)
                         hi-scaled (* hi-scaled 10)
                         mid-scaled (* mid-scaled 10))))
        (usd-write-fixed stream d max-decimals)))))

(defun %usd-float-nan-p (x)
  "True when X is a floating-point NaN."
  (and (floatp x)
       #+sbcl (sb-ext:float-nan-p x)
       #+ccl (and (ccl::nan-or-infinity-p x) (not (ccl::infinity-p x)))
       #+allegro (and (excl:nanp x) t)
       #-(or sbcl ccl allegro) (not (= x x))))

(defun %usd-float-infinity-p (x)
  "True when X is a floating-point infinity."
  (and (floatp x)
       #+sbcl (sb-ext:float-infinity-p x)
       #+ccl (ccl::infinity-p x)
       #+allegro (and (excl:infinityp x) t)
       #-(or sbcl ccl allegro) (and (= x x) (= x (* x 2)) (/= x 0))))

(defun %usd-write-non-finite (stream number)
  "Write OpenUSD inf/-inf/nan when NUMBER is non-finite and return true."
  (cond ((%usd-float-nan-p number)
         (write-string "nan" stream)
         t)
        ((%usd-float-infinity-p number)
         (when (minusp number) (write-char #\- stream))
         (write-string "inf" stream)
         t)
        (t nil)))

(defun usd-write-sci (stream d)
  "Write D to STREAM in normalized OpenUSD scientific notation."
  (when (%usd-write-non-finite stream d)
    (return-from usd-write-sci nil))
  (let* ((*read-default-float-format* 'double-float)
         (*print-base* 10)
         (*print-radix* nil)
         (raw (prin1-to-string d))
         (len (length raw))
         (neg (and (> len 0) (char= (char raw 0) #\-)))
         (start (if (and (> len 0)
                         (let ((ch0 (char raw 0)))
                           (or (char= ch0 #\-) (char= ch0 #\+))))
                    1
                    0))
         (epos (position-if (lambda (ch)
                              (or (char= ch #\e) (char= ch #\E)
                                  (char= ch #\d) (char= ch #\D)))
                            raw :start start))
         (mend (or epos len))
         (exp (if epos (parse-integer raw :start (1+ epos)) 0))
         (digit-count 0)
         (dot-idx nil)
         (first-nz-idx nil)
         (first-nz-pos 0)
         (last-nz-pos 0))
    (loop for i from start below mend
          for ch = (char raw i)
          do (cond ((char= ch #\.)
                    (setq dot-idx digit-count))
                   ((digit-char-p ch)
                    (when (char/= ch #\0)
                      (unless first-nz-idx
                        (setq first-nz-idx digit-count
                              first-nz-pos i))
                      (setq last-nz-pos i))
                    (incf digit-count))))
    (if (null first-nz-idx)
        (write-string "0.0e+0" stream)
        (let* ((dot (or dot-idx digit-count))
               (new-exp (+ exp (- dot first-nz-idx 1))))
          (when neg (write-char #\- stream))
          (write-char (char raw first-nz-pos) stream)
          (write-char #\. stream)
          (if (= first-nz-pos last-nz-pos)
              (write-char #\0 stream)
              (loop for i from (1+ first-nz-pos) to last-nz-pos
                    for ch = (char raw i)
                    when (digit-char-p ch)
                      do (write-char ch stream)))
          (write-char #\e stream)
          (write-char (if (minusp new-exp) #\- #\+) stream)
          (format stream "~d" (abs new-exp))))))

(defun usd-write-number (stream number &optional (decimals 7))
  "Write NUMBER to STREAM as a compact OpenUSD ASCII numeric literal
(emitting inf, -inf, or nan for non-finite floats)."
  (when (%usd-write-non-finite stream number)
    (return-from usd-write-number nil))
  (let ((d (coerce number 'double-float)))
    (when (%usd-write-non-finite stream d)
      (return-from usd-write-number nil))
    (let ((abs-d (abs d)))
      (cond ((< abs-d 1d-12)
             (write-char #\0 stream))
            ((and (>= abs-d 1d-5) (< abs-d 1d9))
             (usd-write-fixed stream d decimals))
            (t
             (usd-write-sci stream d))))))

(defun usd-write-double (stream number)
  "Write NUMBER to STREAM with shortest round-tripping fixed-point
decimals up to band caps in [1e-5, 1e9) and normalized scientific
notation outside that range.
Non-finite floats write inf, -inf, or nan.  Finite values with
|NUMBER| < 1e-15 emit 0; [1e-15, 1e-5) and >= 1e9 emit normalized
scientific notation (one nonzero digit before the point, e+/e-).
For identical IEEE-754 doubles, CCL and Allegro emit identical
scientific output; SBCL matches on [1e-15, 1e-5) and can differ on
>= 1e9 at exact decimal midpoint ties (by 1 in the last digit or a
shorter tie form such as 1.0e+23 vs 9.999999999999999e+22), each
reading back on its own Lisp.  [1e-5, 1e5) caps at 12 fractional
digits (below 1e4 only values with <=12 decimal places read back;
others round half to even at 12 places), and [1e5, 1e9) caps at 11,
10, 9, and 8 fractional digits (within 17 significant digits).
Guarantees exact IEEE-754 double round-trip on [1e4, 1e9) and
identical SBCL/CCL/Allegro output on [1e-5, 1e9)."
  (when (%usd-write-non-finite stream number)
    (return-from usd-write-double nil))
  (let ((d (coerce number 'double-float)))
    (when (%usd-write-non-finite stream d)
      (return-from usd-write-double nil))
    (let ((abs-d (abs d)))
      (cond ((< abs-d 1d-15)
             (write-char #\0 stream))
            ((< abs-d 1d-5)
             (usd-write-sci stream d))
            ((< abs-d 1d5)
             (%usd-write-shortest-fixed stream d 12))
            ((< abs-d 1d6)
             (%usd-write-shortest-fixed stream d 11))
            ((< abs-d 1d7)
             (%usd-write-shortest-fixed stream d 10))
            ((< abs-d 1d8)
             (%usd-write-shortest-fixed stream d 9))
            ((< abs-d 1d9)
             (%usd-write-shortest-fixed stream d 8))
            (t
             (usd-write-sci stream d))))))

(defun usd-write-vec3-scalars (stream x y z &optional (decimals 7))
  (write-char #\( stream)
  (usd-write-number stream x decimals)
  (write-string ", " stream)
  (usd-write-number stream y decimals)
  (write-string ", " stream)
  (usd-write-number stream z decimals)
  (write-char #\) stream))

(defun usd-write-vec3 (stream pt &optional (decimals 7))
  (usd-write-vec3-scalars stream (get-x pt) (get-y pt) (get-z pt) decimals))

(defun usd-number (number &optional (decimals 7))
  "Format NUMBER as an OpenUSD ASCII numeric literal (never Lisp d0/s0 exponents)."
  (with-output-to-string (out)
    (usd-write-number out number decimals)))

(defun usd-double (number)
  "Format NUMBER as an OpenUSD ASCII double literal via `usd-write-double' (0 below 1e-15, scientific notation on [1e-15, 1e-5) and >= 1e9, up to 12 fractional places on [1e-5, 1e4), and shortest round-tripping fixed decimals on [1e4, 1e9))."
  (with-output-to-string (out)
    (usd-write-double out number)))

(defun usd-vec3 (pt &optional (decimals 7))
  (with-output-to-string (out)
    (usd-write-vec3 out pt decimals)))

(defun usd-rgb-tuple (r g b)
  (with-output-to-string (out)
    (usd-write-vec3-scalars out r g b 4)))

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
      (write-string "matrix4d xformOp:transform = ( (" stream)
      (usd-write-double stream m00) (write-string ", " stream)
      (usd-write-double stream m01) (write-string ", " stream)
      (usd-write-double stream m02) (write-string ", 0), (" stream)
      (usd-write-double stream m10) (write-string ", " stream)
      (usd-write-double stream m11) (write-string ", " stream)
      (usd-write-double stream m12) (write-string ", 0), (" stream)
      (usd-write-double stream m20) (write-string ", " stream)
      (usd-write-double stream m21) (write-string ", " stream)
      (usd-write-double stream m22) (write-string ", 0), (" stream)
      (usd-write-double stream cx) (write-string ", " stream)
      (usd-write-double stream cy) (write-string ", " stream)
      (usd-write-double stream cz) (write-string ", 1) )" stream)
      (terpri stream)
      (usd-write-indent stream indent)
      (write-string "uniform token[] xformOpOrder = [\"xformOp:transform\"]" stream)
      (terpri stream))))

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

(defun usd-build-class-info (object)
  (let* ((cls (class-of object))
         (cname (string-downcase (symbol-name (class-name cls))))
         (all-msgs (ignore-errors (the-object object (message-list))))
         (meta-msgs nil)
         (local-seen (make-hash-table :test #'equal))
         (local-inputs nil))
    (dolist (m *usd-metadata-messages*)
      (when (member m all-msgs)
        (push m meta-msgs)))
    (dolist (category *usd-input-categories*)
      (dolist (slot (ignore-errors (the-object object (message-list :category category :message-type :local))))
        (unless (member slot *usd-metadata-messages*)
          (let ((aname (concatenate 'string "input_" (usd-attr-name slot))))
            (unless (gethash aname local-seen)
              (setf (gethash aname local-seen) t)
              (push (cons slot aname) local-inputs))))))
    (list :class-name cname
          :metadata-msgs meta-msgs
          :local-inputs (nreverse local-inputs))))

(defun usd-class-info (object)
  (let ((cache (and (boundp '*%format%*) *%format%* (format-slot %class-info-cache%))))
    (if cache
        (let ((cls (class-of object)))
          (or (gethash cls cache)
              (setf (gethash cls cache) (usd-build-class-info object))))
        (usd-build-class-info object))))

(defun usd-optional-message (object message)
  "Evaluate MESSAGE on OBJECT only if OBJECT's class defines it; else nil."
  (when (typep object 'base-object)
    (let ((info (usd-class-info object)))
      (when (member message (getf info :metadata-msgs))
        (ignore-errors (the-object object (evaluate message)))))))

(defun usd-write-custom-attr (stream indent attr-name value)
  "Emit a single typed custom USD attribute under gendl: (or explicit namespace)."
  (let ((has-ns? (find #\: attr-name)))
    (flet ((write-prefix (type-str)
             (usd-write-indent stream indent)
             (write-string "custom " stream)
             (write-string type-str stream)
             (write-char #\Space stream)
             (unless has-ns? (write-string "gendl:" stream))
             (write-string attr-name stream)
             (write-string " = " stream)))
      (cond ((eq value t)
             (write-prefix "bool")
             (write-string "true" stream)
             (terpri stream))
            ((null value)
             (write-prefix "bool")
             (write-string "false" stream)
             (terpri stream))
            ((integerp value)
             (write-prefix "int")
             (usd-write-int stream value)
             (terpri stream))
            ((realp value)
             (write-prefix "double")
             (usd-write-double stream value)
             (terpri stream))
            ((stringp value)
             (write-prefix "string")
             (write-char #\" stream)
             (usd-write-escaped-string stream value)
             (write-char #\" stream)
             (terpri stream))
            ((symbolp value)
             (write-prefix "string")
             (write-char #\" stream)
             (usd-write-escaped-string stream (string-downcase (symbol-name value)))
             (write-char #\" stream)
             (terpri stream))
            ((and (or (listp value) (vectorp value))
                  (every #'(lambda (v) (typep v '(or number string symbol))) value))
             (write-prefix "string")
             (write-char #\" stream)
             (usd-write-escaped-string stream (format nil "~{~a~^, ~}" (coerce value 'list)))
             (write-char #\" stream)
             (terpri stream))))))

(defun usd-write-object-metadata (stream indent object)
  "Emit gendl:* design-intent custom attributes for OBJECT when include-inputs? is true."
  (when (and (format-slot include-inputs?) (typep object 'base-object))
    (let* ((info (usd-class-info object))
           (meta (getf info :metadata-msgs))
           (class-name (getf info :class-name))
           (root-path (when (ignore-errors (the-object object root-path))
                        (ignore-errors (the-object object root-path-string))))
           (part-num (or (when (member :usd-part-number meta)
                           (ignore-errors (the-object object (evaluate :usd-part-number))))
                         (when (member :step-part-number meta)
                           (ignore-errors (the-object object (evaluate :step-part-number))))))
           (desc (or (when (member :usd-description meta)
                       (ignore-errors (the-object object (evaluate :usd-description))))
                     (when (member :step-description meta)
                       (ignore-errors (the-object object (evaluate :step-description))))))
           (extra-attrs (or (when (member :usd-attributes meta)
                              (ignore-errors (the-object object (evaluate :usd-attributes))))
                            (when (member :step-attributes meta)
                              (ignore-errors (the-object object (evaluate :step-attributes))))))
           (seen (when extra-attrs (make-hash-table :test #'equal))))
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
      (dolist (entry (getf info :local-inputs))
        (let ((slot (car entry))
              (aname (cdr entry)))
          (unless (and seen (gethash aname seen))
            (let ((val (ignore-errors (the-object object (evaluate slot)))))
              (when (or (typep val '(or number string symbol))
                        (and (or (listp val) (vectorp val))
                             (<= (length val) 16)
                             (every #'(lambda (v) (typep v '(or number string symbol))) val)))
                (when seen (setf (gethash aname seen) t))
                (usd-write-custom-attr stream indent aname val)))))))))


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

(defun %usd-write-face-normal-coords (stream p0 p1 p2)
  (let* ((x0 (coerce (get-x p0) 'double-float))
         (y0 (coerce (get-y p0) 'double-float))
         (z0 (coerce (get-z p0) 'double-float))
         (e1x (- (coerce (get-x p1) 'double-float) x0))
         (e1y (- (coerce (get-y p1) 'double-float) y0))
         (e1z (- (coerce (get-z p1) 'double-float) z0))
         (e2x (- (coerce (get-x p2) 'double-float) x0))
         (e2y (- (coerce (get-y p2) 'double-float) y0))
         (e2z (- (coerce (get-z p2) 'double-float) z0))
         (nx (- (* e1y e2z) (* e1z e2y)))
         (ny (- (* e1z e2x) (* e1x e2z)))
         (nz (- (* e1x e2y) (* e1y e2x)))
         (len (sqrt (+ (* nx nx) (* ny ny) (* nz nz)))))
    (if (> len 1d-12)
        (let ((inv (/ 1d0 len)))
          (usd-write-vec3-scalars stream (* nx inv) (* ny inv) (* nz inv) 4))
        (write-string "(0, 0, 1)" stream))))

(defun %usd-write-int-sequence (stream seq)
  (let ((first? t))
    (if (typep seq 'simple-vector)
        (dotimes (i (length seq))
          (if first? (setq first? nil) (write-string ", " stream))
          (usd-write-int stream (svref seq i)))
        (map nil #'(lambda (v)
                     (if first? (setq first? nil) (write-string ", " stream))
                     (usd-write-int stream v))
                 seq))))

(defun %usd-flush-stream (stream)
  (when (and (boundp '*%format%*) *%format%*)
    (let ((segs (format-slot %segments%)))
      (when (consp segs)
        (let ((txt (get-output-stream-string stream)))
          (when (plusp (length txt))
            (set-format-slot %segments% (cons txt segs))))))))

(defun %usd-mesh-extent-scalars (pts-vec)
  (let* ((p0 (svref pts-vec 0))
         (min-x (coerce (get-x p0) 'double-float))
         (min-y (coerce (get-y p0) 'double-float))
         (min-z (coerce (get-z p0) 'double-float))
         (max-x min-x) (max-y min-y) (max-z min-z))
    (loop for i from 1 below (length pts-vec)
          do (let* ((pt (svref pts-vec i))
                    (x (coerce (get-x pt) 'double-float))
                    (y (coerce (get-y pt) 'double-float))
                    (z (coerce (get-z pt) 'double-float)))
               (when (< x min-x) (setq min-x x))
               (when (< y min-y) (setq min-y y))
               (when (< z min-z) (setq min-z z))
               (when (> x max-x) (setq max-x x))
               (when (> y max-y) (setq max-y y))
               (when (> z max-z) (setq max-z z))))
    (values min-x min-y min-z max-x max-y max-z)))

(defun %usd-emit-mesh-prim-body (stream indent prim-name pts-vec face-counts face-indices triangles
                                 mat-path purpose physics-collision? subdivision-scheme
                                 crease-indices crease-lengths crease-sharpnesses
                                 brep-source-rel extra-attrs)
  (let ((a-ind (1+ indent))
        (flat-mesh? (string= subdivision-scheme "none")))
    (usd-write-indent stream indent)
    (write-string "def Mesh \"" stream)
    (write-string prim-name stream)
    (write-string "\" (" stream) (terpri stream)
    (usd-write-indent stream a-ind)
    (if physics-collision?
        (write-string "prepend apiSchemas = [\"MaterialBindingAPI\", \"PhysicsCollisionAPI\"]" stream)
        (write-string "prepend apiSchemas = [\"MaterialBindingAPI\"]" stream))
    (terpri stream)
    (usd-write-indent stream indent)
    (write-char #\) stream) (terpri stream)
    (usd-write-indent stream indent)
    (write-char #\{ stream) (terpri stream)
    (when brep-source-rel
      (usd-write-indent stream a-ind)
      (format stream "custom rel BrepSource = <~a>~%" brep-source-rel))
    (unless (eq purpose :default)
      (usd-write-indent stream a-ind)
      (format stream "uniform token purpose = \"~(~a~)\"~%" purpose))
    (usd-write-indent stream a-ind)
    (write-string "uniform token orientation = \"rightHanded\"" stream) (terpri stream)
    (usd-write-indent stream a-ind)
    (write-string "uniform token subdivisionScheme = \"" stream)
    (write-string subdivision-scheme stream)
    (write-char #\" stream) (terpri stream)
    (multiple-value-bind (min-x min-y min-z max-x max-y max-z) (%usd-mesh-extent-scalars pts-vec)
      (usd-write-indent stream a-ind)
      (write-string "float3[] extent = [" stream)
      (usd-write-vec3-scalars stream min-x min-y min-z 5)
      (write-string ", " stream)
      (usd-write-vec3-scalars stream max-x max-y max-z 5)
      (write-char #\] stream) (terpri stream))
    ;; faceVertexCounts
    (usd-write-indent stream a-ind)
    (write-string "int[] faceVertexCounts = [" stream)
    (if triangles
        (dotimes (i (length triangles))
          (when (plusp i) (write-string ", " stream))
          (write-char #\3 stream))
        (%usd-write-int-sequence stream face-counts))
    (write-char #\] stream) (terpri stream)
    ;; faceVertexIndices
    (usd-write-indent stream a-ind)
    (write-string "int[] faceVertexIndices = [" stream)
    (if triangles
        (dotimes (i (length triangles))
          (when (plusp i) (write-string ", " stream))
          (let ((tri (svref triangles i)))
            (usd-write-uint stream (first tri))
            (write-string ", " stream)
            (usd-write-uint stream (second tri))
            (write-string ", " stream)
            (usd-write-uint stream (third tri))))
        (%usd-write-int-sequence stream face-indices))
    (write-char #\] stream) (terpri stream)
    ;; points
    (usd-write-indent stream a-ind)
    (write-string "point3f[] points = [" stream)
    (dotimes (i (length pts-vec))
      (when (plusp i) (write-string ", " stream))
      (usd-write-vec3 stream (svref pts-vec i) 5))
    (write-char #\] stream) (terpri stream)
    ;; Uniform per-face normals for polygonal meshes (subdivisionScheme = none)
    (when flat-mesh?
      (usd-write-indent stream a-ind)
      (write-string "normal3f[] normals = [" stream)
      (if triangles
          (dotimes (i (length triangles))
            (when (plusp i) (write-string ", " stream))
            (let ((tri (svref triangles i)))
              (%usd-write-face-normal-coords stream
                                             (svref pts-vec (first tri))
                                             (svref pts-vec (second tri))
                                             (svref pts-vec (third tri)))))
          (let ((idx-vec (if (typep face-indices 'simple-vector)
                             face-indices
                             (coerce face-indices 'simple-vector)))
                (cursor 0)
                (first-n? t))
            (map nil #'(lambda (cnt)
                         (if first-n? (setq first-n? nil) (write-string ", " stream))
                         (if (>= cnt 3)
                             (%usd-write-face-normal-coords stream
                                                            (svref pts-vec (svref idx-vec cursor))
                                                            (svref pts-vec (svref idx-vec (+ cursor 1)))
                                                            (svref pts-vec (svref idx-vec (+ cursor 2))))
                             (write-string "(0, 0, 1)" stream))
                         (incf cursor cnt))
                 face-counts)))
      (write-string "] (" stream) (terpri stream)
      (usd-write-indent stream (+ a-ind 1))
      (write-string "interpolation = \"uniform\"" stream) (terpri stream)
      (usd-write-indent stream a-ind)
      (write-char #\) stream) (terpri stream))
    ;; Optional OpenSubdiv crease attributes
    (when (and (not flat-mesh?) crease-indices crease-lengths crease-sharpnesses)
      (usd-write-indent stream a-ind)
      (write-string "int[] creaseIndices = [" stream)
      (%usd-write-int-sequence stream crease-indices)
      (write-char #\] stream) (terpri stream)
      (usd-write-indent stream a-ind)
      (write-string "int[] creaseLengths = [" stream)
      (%usd-write-int-sequence stream crease-lengths)
      (write-char #\] stream) (terpri stream)
      (usd-write-indent stream a-ind)
      (write-string "float[] creaseSharpnesses = [" stream)
      (let ((first? t))
        (map nil #'(lambda (s)
                     (if first? (setq first? nil) (write-string ", " stream))
                     (usd-write-number stream s))
                 crease-sharpnesses))
      (write-char #\] stream) (terpri stream))
    (dolist (pair extra-attrs)
      (usd-write-custom-attr stream a-ind (car pair) (cdr pair)))
    (usd-write-indent stream a-ind)
    (write-string "rel material:binding = <" stream)
    (write-string mat-path stream)
    (write-char #\> stream) (terpri stream)
    (usd-write-indent stream indent)
    (write-char #\} stream) (terpri stream)))

(defun %usd-mesh-dedup-lookup (dedup-table key pts-vec face-counts face-indices triangles)
  (dolist (entry (gethash key dedup-table))
    (when (and (= (length pts-vec) (length (getf entry :pts)))
               (if triangles
                   (and (getf entry :triangles)
                        (= (length triangles) (length (getf entry :triangles)))
                        (equalp pts-vec (getf entry :pts))
                        (equalp triangles (getf entry :triangles)))
                   (and (null (getf entry :triangles))
                        (equalp pts-vec (getf entry :pts))
                        (equalp face-counts (getf entry :face-counts))
                        (equalp face-indices (getf entry :face-indices)))))
      (return entry))))

(defun %usd-next-mesh-proto-name ()
  (let ((protos (format-slot %prototypes%)))
    (loop
      (let ((candidate (format nil "_AutoMesh_~d" (set-format-slot %mesh-proto-counter%
                                                                    (1+ (format-slot %mesh-proto-counter%))))))
        (unless (gethash candidate protos)
          (return candidate))))))

(defun usd-write-mesh-prim (stream indent name points face-counts face-indices object
                            &key (subdivision-scheme "none")
                                 crease-indices crease-lengths crease-sharpnesses
                                 brep-source-rel extra-attrs
                                 triangles mesh-cache-key)
  "Write a complete UsdGeomMesh prim to STREAM."
  (when (and points (plusp (length points))
             (or (and triangles (plusp (length triangles)))
                 (and face-counts (plusp (length face-counts))
                      face-indices (plusp (length face-indices)))))
    (let* ((mat-path (usd-register-material object))
           (purpose (format-slot mesh-purpose))
           (prim-name (usd-prim-name name "Mesh"))
           (physics-col? (and (format-slot physics?) (format-slot physics-collision?)))
           (pts-vec (if (typep points 'simple-vector) points (coerce points 'simple-vector)))
           (tris-vec (when triangles
                       (if (typep triangles 'simple-vector) triangles (coerce triangles 'simple-vector))))
           (face-cnt (if tris-vec (length tris-vec) (length face-counts))))
      (let ((can-dedup? (and (boundp '*%format%*) *%format%*
                             (consp (format-slot %segments%))
                             (format-slot deduplicate-meshes?)
                             (format-slot instance-prototypes?)
                             (not (format-slot %in-prototype?%))
                             (null brep-source-rel)
                             (null crease-indices)
                             (> face-cnt *usd-dedup-min-triangles*))))
        (if can-dedup?
            (let* ((p0 (svref pts-vec 0))
                   (pn (svref pts-vec (1- (length pts-vec))))
                   (sig-key (if mesh-cache-key
                                (list :prim mesh-cache-key mat-path purpose physics-col? subdivision-scheme extra-attrs)
                                (list :geom (length pts-vec) face-cnt
                                      (round (* (coerce (get-x p0) 'double-float) 1000))
                                      (round (* (coerce (get-y p0) 'double-float) 1000))
                                      (round (* (coerce (get-z p0) 'double-float) 1000))
                                      (round (* (coerce (get-x pn) 'double-float) 1000))
                                      (round (* (coerce (get-y pn) 'double-float) 1000))
                                      (round (* (coerce (get-z pn) 'double-float) 1000))
                                      mat-path purpose physics-col? subdivision-scheme extra-attrs)))
                   (dedup-table (format-slot %mesh-dedup%))
                   (entry (if mesh-cache-key
                              (first (gethash sig-key dedup-table))
                              (%usd-mesh-dedup-lookup dedup-table sig-key pts-vec face-counts face-indices tris-vec))))
              (%usd-flush-stream stream)
              (cond
                (entry
                 (incf (getf entry :count))
                 (when (= (getf entry :count) 2)
                   (let* ((proto-name (%usd-next-mesh-proto-name))
                          (proto-body (with-output-to-string (ps)
                                        (funcall (getf entry :render-fn) ps 2 "Mesh"))))
                     (setf (getf entry :proto-name) proto-name)
                     (setf (gethash proto-name (format-slot %prototypes%)) proto-body)
                     (set-format-slot %prototype-order%
                                      (append (format-slot %prototype-order%) (list proto-name)))))
                 (set-format-slot %segments%
                                  (cons (list :pending-mesh entry indent prim-name)
                                        (format-slot %segments%))))
                (t
                 (set-format-slot %triangle-count% (+ (or (format-slot %triangle-count%) 0) face-cnt))
                 (let* ((render-fn (lambda (s ind &optional (pname "Mesh"))
                                     (%usd-emit-mesh-prim-body
                                      s ind pname pts-vec face-counts face-indices tris-vec
                                      mat-path purpose physics-col? subdivision-scheme
                                      crease-indices crease-lengths crease-sharpnesses
                                      brep-source-rel extra-attrs)))
                        (new-entry (list :count 1
                                         :proto-name nil
                                         :pts pts-vec
                                         :face-counts face-counts
                                         :face-indices face-indices
                                         :triangles tris-vec
                                         :render-fn render-fn)))
                   (push new-entry (gethash sig-key dedup-table))
                   (set-format-slot %segments%
                                    (cons (list :pending-mesh new-entry indent prim-name)
                                          (format-slot %segments%)))))))
            (progn
              (when (and (boundp '*%format%*) *%format%*)
                (set-format-slot %triangle-count% (+ (or (format-slot %triangle-count%) 0) face-cnt)))
              (%usd-emit-mesh-prim-body
               stream indent prim-name pts-vec face-counts face-indices tris-vec
               mat-path purpose physics-col? subdivision-scheme
               crease-indices crease-lengths crease-sharpnesses
               brep-source-rel extra-attrs)))))))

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
        (write-string "int[] curveVertexCounts = [" stream)
        (%usd-write-int-sequence stream counts)
        (write-char #\] stream) (terpri stream)
        (usd-write-indent stream a-ind)
        (write-string "point3f[] points = [" stream)
        (let ((first? t))
          (dolist (pt all-pts)
            (if first? (setq first? nil) (write-string ", " stream))
            (usd-write-vec3 stream pt)))
        (write-char #\] stream) (terpri stream)
        (usd-write-indent stream a-ind)
        (write-string "float[] widths = [" stream)
        (usd-write-number stream w)
        (write-string "] (" stream) (terpri stream)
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
      (write-string "double[] uKnots = [" stream)
      (let ((first? t))
        (dolist (k u-knots)
          (if first? (setq first? nil) (write-string ", " stream))
          (usd-write-double stream k)))
      (write-char #\] stream) (terpri stream)
      (usd-write-indent stream a-ind)
      (write-string "double[] vKnots = [" stream)
      (let ((first? t))
        (dolist (k v-knots)
          (if first? (setq first? nil) (write-string ", " stream))
          (usd-write-double stream k)))
      (write-char #\] stream) (terpri stream)
      (usd-write-indent stream a-ind)
      (write-string "double2 uRange = (" stream)
      (usd-write-double stream u-min) (write-string ", " stream) (usd-write-double stream u-max)
      (write-char #\) stream) (terpri stream)
      (usd-write-indent stream a-ind)
      (write-string "double2 vRange = (" stream)
      (usd-write-double stream v-min) (write-string ", " stream) (usd-write-double stream v-max)
      (write-char #\) stream) (terpri stream)
      (usd-write-indent stream a-ind)
      (write-string "point3f[] points = [" stream)
      (let ((first? t))
        (dolist (pt flat-pts)
          (if first? (setq first? nil) (write-string ", " stream))
          (usd-write-vec3 stream pt)))
      (write-char #\] stream) (terpri stream)
      (when rational?
        (usd-write-indent stream a-ind)
        (write-string "double[] pointWeights = [" stream)
        (let ((first? t))
          (dolist (w flat-wts)
            (if first? (setq first? nil) (write-string ", " stream))
            (usd-write-double stream w)))
        (write-char #\] stream) (terpri stream))
      (usd-write-indent stream a-ind)
      (format stream "rel material:binding = <~a>~%" mat-path)
      (usd-write-indent stream indent)
      (format stream "}~%"))))

(defun usd-effective-sections ()
  "Return the active facet count per full turn. When `max-triangles` is non-nil
and the emitted unique triangle count exceeds it, step down to `(min sections
min-sections)` (overriding an explicit `:sections`) and warn once."
  (let ((sec (or (format-slot sections) *usd-default-sections* *stl-sections*))
        (budget (format-slot max-triangles))
        (used (or (format-slot %triangle-count%) 0)))
    (if (and budget (> used budget))
        (let ((stepped (min sec (or (format-slot min-sections) *usd-default-min-sections*))))
          (when (and (< stepped sec) (not (format-slot %budget-warned?%)))
            (set-format-slot %budget-warned?% t)
            (warn "OpenUSD mesh triangle count (~d) exceeded :max-triangles threshold (~d); stepping subsequent curved primitives down from ~d to ~d sections."
                  used budget sec stepped))
          stepped)
        sec)))

(defun usd-primitive-mesh-cache-key (object sections)
  "Return a canonical geometry key for exact primitive classes, or NIL."
  (let* ((cls (class-of object))
         (cname (class-name cls)))
    (case cname
      (box
       (when (eq cls (find-class 'box nil))
         (list :box
               (coerce (the-object object width) 'double-float)
               (coerce (the-object object length) 'double-float)
               (coerce (the-object object height) 'double-float))))
      (sphere
       (when (and (eq cls (find-class 'sphere nil))
                  (ignore-errors (the-object object simple?)))
         (list :sphere
               (coerce (the-object object radius) 'double-float)
               sections)))
      ((cylinder cone)
       (when (and (or (eq cls (find-class 'cylinder nil))
                      (eq cls (find-class 'cone nil)))
                  (ignore-errors (the-object object simple?)))
         (list cname
               (coerce (the-object object radius-1) 'double-float)
               (coerce (the-object object radius-2) 'double-float)
               (coerce (the-object object length) 'double-float)
               (the-object object bottom-cap?)
               (the-object object top-cap?)
               sections)))
      (torus
       (when (eq cls (find-class 'torus nil))
         (list :torus
               (coerce (the-object object major-radius) 'double-float)
               (coerce (the-object object minor-radius) 'double-float)
               (coerce (the-object object end-angle-normalized) 'double-float)
               (let ((imr (the-object object inner-minor-radius)))
                 (when imr (coerce imr 'double-float)))
               (the-object object number-of-longitudinal-sections)
               (the-object object number-of-transverse-sections)
               (the-object object end-caps?)
               sections))))))

(defun usd-write-welded-object-mesh (stream indent name object &key extra-attrs)
  "Mesh OBJECT via welded-object-mesh, convert vertices to OBJECT's local frame,
and emit a UsdGeomMesh prim. Cached primitive meshes and deduplicated prototypes
share local-frame triangles across instances, assuming canonical outward winding
stays valid on rotated or transformed copies of open-sheet or asymmetric meshes."
  (let* ((eff-sec (usd-effective-sections))
         (cache-key (usd-primitive-mesh-cache-key object eff-sec))
         (mesh-cache (and cache-key (format-slot %mesh-cache%)))
         (cached (and mesh-cache (gethash cache-key mesh-cache))))
    (if cached
        (let ((local-pts (car cached))
              (triangles (cdr cached)))
          (when (plusp (length triangles))
            (usd-write-mesh-prim stream indent name local-pts nil nil object
                                 :triangles triangles
                                 :mesh-cache-key cache-key
                                 :subdivision-scheme (usd-object-subdivision-scheme object)
                                 :extra-attrs extra-attrs)))
        (multiple-value-bind (vertices triangles report)
            (welded-object-mesh (list object) eff-sec)
          (declare (ignore report))
          (when (plusp (length triangles))
            (let ((local-pts (map 'simple-vector #'(lambda (pt) (the-object object (global-to-local* pt))) vertices)))
              (when mesh-cache
                (setf (gethash cache-key mesh-cache) (cons local-pts triangles)))
              (usd-write-mesh-prim stream indent name local-pts nil nil object
                                   :triangles triangles
                                   :mesh-cache-key cache-key
                                   :subdivision-scheme (usd-object-subdivision-scheme object)
                                   :extra-attrs extra-attrs)))))))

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

(defun %usd-write-segments (stream segments)
  "Replay SEGMENTS (accumulated in reverse order in %segments%) onto STREAM."
  (dolist (seg (nreverse segments))
    (cond
      ((eq seg :start))
      ((stringp seg)
       (write-string seg stream))
      ((and (consp seg) (eq (first seg) :pending-mesh))
       (destructuring-bind (tag entry indent prim-name) seg
         (declare (ignore tag))
         (let ((proto-name (getf entry :proto-name)))
           (if proto-name
               (progn
                 (usd-write-indent stream indent)
                 (write-string "def Xform \"" stream)
                 (write-string prim-name stream)
                 (write-string "\" (" stream) (terpri stream)
                 (usd-write-indent stream (1+ indent))
                 (write-string "instanceable = true" stream) (terpri stream)
                 (usd-write-indent stream (1+ indent))
                 (write-string "prepend references = </_Prototypes/" stream)
                 (write-string proto-name stream)
                 (write-char #\> stream) (terpri stream)
                 (usd-write-indent stream indent)
                 (write-char #\) stream) (terpri stream)
                 (usd-write-indent stream indent)
                 (write-string "{}" stream) (terpri stream))
               (funcall (getf entry :render-fn) stream indent prim-name))))))))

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
          (let ((used (make-hash-table :test #'equal))
                (segments nil)
                (tail nil))
            (set-format-slot %segments% (list :start))
            (unwind-protect
                 (let ((*stream* (make-string-output-stream)))
                   (set-format-slot %prim-path-stack% (if y-up? (list "ZUpToYUp" root-prim) (list root-prim)))
                   (set-format-slot %indent% (if y-up? 2 1))
                   (write-the (cad-output-tree :from-root? t :used-names used))
                   (setq tail (get-output-stream-string *stream*))
                   (setq segments (format-slot %segments%)))
              (set-format-slot %segments% nil))
            (when header? (usd-write-stage-header *stream*))
            (usd-write-prototypes *stream*)
            (format *stream* "def Xform \"~a\"~%{~%" root-prim)
            (usd-write-root-custom-attrs *stream* 1)
            (when y-up?
              ;; Turn Z-up model coordinates into Y-up stage coordinates (-90 deg about +X)
              (format *stream* "    def Xform \"ZUpToYUp\"~%    {~%")
              (format *stream* "        float xformOp:rotateX = -90~%")
              (format *stream* "        uniform token[] xformOpOrder = [\"xformOp:rotateX\"]~%"))
            (%usd-write-segments *stream* segments)
            (when (and tail (plusp (length tail)))
              (write-string tail *stream*))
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
           (segments nil)
           (tail nil))
      (set-format-slot %segments% (list :start))
      (unwind-protect
           (let ((*stream* (make-string-output-stream)))
             (set-format-slot %prim-path-stack% (if y-up? (list "ZUpToYUp" root-prim) (list root-prim)))
             (set-format-slot %indent% (if y-up? 2 1))
             (dolist (view (the views))
               (dolist (root (ensure-list (the-object view object-roots)))
                 (write-the-object root (cad-output-tree :from-root? t :used-names used)))
               (dolist (leaf (ensure-list (the-object view objects)))
                 (write-the-object leaf (cad-output-tree :from-root? t :used-names used))))
             (setq tail (get-output-stream-string *stream*))
             (setq segments (format-slot %segments%)))
        (set-format-slot %segments% nil))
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
      (%usd-write-segments *stream* segments)
      (when (and tail (plusp (length tail)))
        (write-string tail *stream*))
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
  "Pathname and Integer (Values). Write OBJECT to FILE as OpenUSD: emits a 64-byte-aligned `.usdz` archive when FILE has extension `.usdz`, otherwise UTF-8 ASCII `.usda`, returning `(values pathname byte-count)` (where BYTE-COUNT is UTF-8 byte count for `.usda` and archive byte count for `.usdz`)."
  (let* ((path (pathname file))
         (ext (string-downcase (or (pathname-type path) "usda"))))
    (if (string= ext "usdz")
        (apply #'write-usdz object path args)
        (let ((bytes 0))
          (with-open-file (out path :direction :output :external-format :utf-8
                                    :if-exists :supersede :if-does-not-exist :create)
            (let ((*%format%* (apply #'make-object 'usd args))
                  (*read-default-float-format* 'double-float)
                  (*stream* out))
              (write-the-object object cad-output))
            (finish-output out)
            (setq bytes (file-position out)))
          (values path bytes)))))
