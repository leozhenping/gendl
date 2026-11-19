;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

;;
;; Vector hidden-line removal for base-view.
;;
;; A base-view whose `hidden-lines' input is :remove or :dashed hands
;; its objects to a hidden-line-remover instead of drawing their
;; wireframes.  The remover meshes every solid primitive (box,
;; cylinder, cone, sphere, torus, spherical-cap, polygon projections,
;; anything with polygons-for-ifs, and breps by their tessellation),
;; takes the mesh's crease, silhouette and boundary edges as the
;; candidate lines, projects meshes and lines along the view's
;; projection-vector, splits every line where it crosses a projected
;; triangle edge or pierces a triangle, and classifies each piece by
;; casting its midpoint toward the eye against the nearer triangles.
;; Objects with no faces (curves, polylines, arcs) are clipped but never
;; occlude.
;;
;; The analytic primitives get an exact pass on top of that.  For a
;; full cylinder or cone, a full sphere and a full torus the mesh is
;; only the coarse filter and the source of split points: "is this
;; point hidden by that object" is answered by intersecting the ray
;; from the point toward the eye with the analytic solid, every
;; visibility transition near such an object is refined by bisection
;; on the true edge or curve, and the candidates themselves are exact
;; -- the two silhouette generators of a cylinder or frustum from the
;; tangency condition, the sphere's limb as a true circle, the cap
;; circles as the wireframe's own beziers.  Curves are clipped as
;; curves and emitted as exact sub-beziers (de Casteljau), so the
;; drawing keeps smooth circles.
;;
;; The result is a set of hidden-line-segments objects, one visible and
;; (for :dashed) one hidden bundle per source object, which the view
;; draws through its ordinary object-caches -- so the SVG, PDF and DXF
;; lenses all get hidden-line output from the same view-object with no
;; changes of their own.
;;
;; Everything is computed in view space: the 2D point is the view's
;; own projection (project-to-plane at scale 1) and the depth is the
;; distance toward the eye along the projection-vector, which in Gendl
;; points from the model toward the camera.
;;

(defparameter *hidden-line-sections* 36
  "Integer. Facets around a full circle when the hidden-line remover meshes a
cylinder, cone, sphere or torus.  Independent of the primitives' own
number-of-sections, which only shape the wireframe.  For the full (analytic)
primitives the mesh only supplies split points, so this sets how finely the
visibility transitions are bracketed before bisection, not where they land.")

(defparameter *hidden-line-crease-angle* (* 30 (/ pi 180))
  "Angle in radians. Edges between two faces meeting at more than this angle
are drawn as creases by the hidden-line remover.  Objects carrying their own
crease-angle (the ifs-output-mixin family) use that instead, with X3D's
sense: edges sharper than the crease angle are creases.")

(defparameter *hidden-line-curve-chords* 12
  "Integer. Chords per cubic bezier segment when the hidden-line remover
brackets a curve's visibility transitions (they are then refined by bisection
on the curve itself).")

(defparameter *hidden-line-dash-pattern* (list 4 2)
  "List of two numbers. Dash pattern (dash, gap) given to the hidden edges when
a view's hidden-lines is :dashed.")

(defparameter *hidden-line-vertex-quantum* 1d-9
  "Number. Points closer than this (per coordinate) are one mesh vertex to the
hidden-line remover, so a seam or a pole computed twice with floating-point
noise between the copies still closes up instead of reading as a boundary.")

(defparameter *hidden-line-bisections* 40
  "Integer. Bisection steps when refining a visibility transition on the true
edge or curve against an analytic occluder; 40 halvings of a unit parameter
reach 1e-12.")

(defparameter *hidden-line-threads* 1
  "Integer. Threads the hidden-line remover works with: the objects' meshes
are made, and the edges classified, that many at a time.  1 (the default)
runs everything in the calling thread.  The drawing is the same either way:
each edge's pieces are recorded in the order a single thread records them.
Meshes come from the objects' own cached slots, which structural thread
safety lets several threads fill at once; a kernel that serializes its entry
(SMLib) gains nothing from the threads but loses nothing either.")


;;
;; Working in several threads.  A new thread does not see the caller's
;; dynamic bindings, so each worker starts with the caller's values of the
;; specials the remover and the geometry it asks for depend on.
;;

(defun hlr-special-bindings ()
  "Alist (symbol . value) of the caller's bindings a worker should share."
  (let ((symbols (list* '*hidden-line-sections* '*hidden-line-crease-angle* '*hidden-line-curve-chords*
                        '*hidden-line-vertex-quantum* '*hidden-line-bisections* '*read-default-float-format*
                        (remove nil (mapcar #'(lambda (name) (and (find-package :surf) (find-symbol name :surf)))
                                            (list (string '#:*geometry-kernel*)
                                                  (string '#:*convert-natives-across-kernels?*)))))))
    (mapcar #'(lambda (symbol) (cons symbol (symbol-value symbol)))
            (remove-if-not #'boundp symbols))))

(defparameter *drawing-threads* 1
  "Integer. Threads a view uses to have its objects' display geometry (their
%lines-to-draw% and %curves-to-draw%, kept in their own slots) made before it
draws them.  1 (the default) leaves each to be made as the drawing reaches
it.  The drawing is the same either way.")

(defun prefetch-display-geometry (objects &key (threads *drawing-threads*))
  "Have OBJECTS' display lines and curves made, THREADS objects at a time, so
that drawing them finds them made.  A failure is left for the drawing to meet
and report as usual."
  (when (> threads 1)
    (let ((objects (coerce (remove-if-not #'(lambda (object) (typep object 'base-object)) objects) 'vector)))
      (ignore-errors
       (hlr-parallel-indices (length objects)
                             #'(lambda (index worker)
                                 (declare (ignore worker))
                                 (let ((object (aref objects index)))
                                   (ignore-errors (the-object object %lines-to-draw%))
                                   (ignore-errors (the-object object %curves-to-draw%))))
                             :threads threads)))))

(defun hlr-parallel-indices (count function &key (threads *hidden-line-threads*))
  "Call FUNCTION on each index below COUNT, spread over THREADS threads (the
calling one among them), each taking every THREADS-th index.  FUNCTION gets
the index and the worker's number.  The first error a worker meets is
signaled in the calling thread once all have finished."
  (let* ((threads (max 1 (min threads count)))
         (bindings (hlr-special-bindings))
         (failure nil)
         (lock (bt:make-lock "hidden-line workers")))
    (flet ((work (worker)
             (handler-case
                 (do ((index worker (+ index threads))) ((>= index count))
                   (funcall function index worker))
               (error (e) (bt:with-lock-held (lock) (unless failure (setq failure e)))))))
      (let ((others (let (made)
                      (dotimes (worker (1- threads) (nreverse made))
                        (let ((worker (1+ worker)))
                          (push (bt:make-thread
                                 #'(lambda ()
                                     (progv (mapcar #'car bindings) (mapcar #'cdr bindings)
                                       (work worker)))
                                 :name (format nil "hidden-line ~d" worker))
                                made))))))
        (work 0)
        (mapc #'bt:join-thread others)
        (when failure (error failure))))))


;;
;; The GDL side: the segment bundles and the remover that holds them.
;;

(define-object hidden-line-segments (base-object)

  :documentation
  (:description "A bundle of straight segments and cubic bezier arcs standing
in for one source object in a hidden-line view: its visible edges, or (hidden?
t) its hidden ones, drawn dashed.  Carries the source's display-controls, and
the source's own wireframe vertices in its vertex array so the view scales
exactly as it would for the wireframe."
   :author "Genworks International")

  :input-slots
  (source
   ("List of lists of two 3D points." segments nil)
   ("List of lists of four 3D points, cubic bezier control polygons." curves nil)
   (hidden? nil))

  :computed-slots
  ((display-controls
    (let ((controls (copy-list (the source display-controls))))
      (remf controls :fill-color)
      (if (the hidden?)
          (list* :dash-pattern *hidden-line-dash-pattern* controls)
          controls)))

   (%vertex-array%
    (append (flatten-lines (the segments))
            (flatten-curves (the curves))
            ;; only a base-object has these; any other source adds nothing
            (when (typep (the source) 'base-object)
              (coerce (let ((array (the source %vertex-array%)))
                        (or array (the source %corners%)))
                      'list))))

   (%line-vertex-indices%
    (loop for index from 0 below (length (the segments))
          collect (list (* 2 index) (1+ (* 2 index)))))

   (%curve-vertex-indices%
    (let ((base (* 2 (length (the segments)))))
      (loop for index from 0 below (length (the curves))
            collect (let ((start (+ base (* 4 index))))
                      (list start (1+ start) (+ start 2) (+ start 3))))))

   (%corners% nil)
   (fill-color-decimal nil)))


(define-object hidden-line-remover ()

  :documentation
  (:description "Computes hidden-line removal for a list of objects seen along
a projection-vector, and holds one hidden-line-segments bundle per source
object (two when mode is :dashed).  base-view instantiates one of these when
its hidden-lines input is :remove or :dashed; it is not normally used
directly."
   :author "Genworks International")

  :input-slots
  ("List of GDL objects. The objects of the view, leaves and all."
   objects

   "3D Vector. The view's projection-vector (pointing from the model toward the eye)."
   projection-vector

   "Matrix or keyword. The view's view-transform."
   view-transform

   ("3D Vector. The view's snap-to." snap-to *nominal-y-vector*)

   ("Keyword, :remove or :dashed." mode :remove)

   ("List of GDL objects. Passed through untouched, never occluding and never clipped."
    immune-objects nil))

  :computed-slots
  ((results (compute-hidden-lines (the objects)
                                  (the projection-vector)
                                  (the view-transform)
                                  (the snap-to)
                                  :immune-objects (the immune-objects)))

   ;; Each spec is (source segments curves hidden?).  Hidden bundles
   ;; only exist in :dashed mode.
   (bundle-specs (let (specs)
                   (dolist (entry (getf (the results) :clipped) (nreverse specs))
                     (destructuring-bind (source visible hidden visible-curves hidden-curves) entry
                       (push (list source visible visible-curves nil) specs)
                       (when (eql (the mode) :dashed)
                         (push (list source hidden hidden-curves t) specs))))))

   ("Vector. What the view draws in place of its objects: the pass-through
objects followed by the segment bundles."
    segment-array (coerce (append (getf (the results) :pass-through)
                                  (list-elements (the segments)))
                          'vector)))

  :hidden-objects
  ((segments :type 'hidden-line-segments
             :sequence (:size (length (the bundle-specs)))
             :source (first (nth (the-child index) (the bundle-specs)))
             :segments (second (nth (the-child index) (the bundle-specs)))
             :curves (third (nth (the-child index) (the bundle-specs)))
             :hidden? (fourth (nth (the-child index) (the bundle-specs))))))


;;
;; Meshing: polygons per primitive type.  Each polygon is a list of
;; 3D global points; orientation need not be consistent, the remover
;; orients the triangles itself.
;;

(defun hidden-line-polygons (object)
  "List of polygons (lists of 3D points) meshing OBJECT's faces, or nil for an
object with no faces.  A base-object keeps its mesh (%hidden-line-polygons%)
until its inputs change; asked at another *hidden-line-sections* than the one
it was made at, the mesh is made afresh and not kept."
  (if (typep object 'base-object)
      (let ((kept (the-object object %hidden-line-polygons%)))
        (if (eql (car kept) *hidden-line-sections*)
            (cdr kept)
            (mesh-polygons object)))
      (mesh-polygons object)))

;; The mesh is in global coordinates, so one serves every view.  As a
;; computed slot it is dropped by the dependency tracker whenever
;; something it was made from changes, a set-slot! from the browser
;; included.  Meshing a sphere or torus is the costly part of a
;; hidden-line drawing on an implementation that runs this code slowly.
(define-object-amendment base-object ()
  :computed-slots
  ((%hidden-line-polygons% (cons *hidden-line-sections* (mesh-polygons self)))))

(defun mesh-polygons (object)
  "List of polygons meshing OBJECT's faces at *hidden-line-sections*, made
afresh; see hidden-line-polygons."
  (cond ((not (typep object 'gdl::gdl-basis)) nil)
        ((typep object 'box) (box-polygons object))
        ((typep object 'cylinder) (cylinder-polygons object))
        ((typep object 'sphere) (sphere-polygons object))
        ((typep object 'torus) (torus-polygons object))
        ;; Breps before the ifs-output-mixin family: a surf:brep is one
        ;; too, but answers ifs-array/ifs-indices, not polygons-for-ifs.
        ((brep-object? object) (brep-polygons object))
        ((typep object 'ifs-output-mixin) (the-object object polygons-for-ifs))
        (t nil)))

(defun object-crease-angle (object)
  (if (typep object 'ifs-output-mixin)
      (the-object object crease-angle)
      *hidden-line-crease-angle*))

(defun box-polygons (box)
  (mapcar #'(lambda (face) (the-object box (face-vertices face)))
          '(:top :bottom :front :rear :right :left)))

(defun arc-sections (arc)
  "Facet count for an arc of ARC radians at *hidden-line-sections* per turn."
  (max 3 (ceiling (* *hidden-line-sections* (/ (min arc 2pi) 2pi)))))

(defun cylinder-polygons (cylinder)
  "Faces of a cylinder or cone (partial, hollow, capped as the object says)
at *hidden-line-sections* resolution, following the polygons-for-ifs layout."
  (let* ((n (arc-sections (the-object cylinder arc)))
         (top (the-object cylinder (end-arcs 1) (equi-spaced-points (1+ n))))
         (bottom (the-object cylinder (end-arcs 0) (equi-spaced-points (1+ n))))
         (hollow? (the-object cylinder hollow?))
         (inner? (the-object cylinder inner?))
         (inner (unless (typep (the-object cylinder inner-cylinder) 'null-part)
                  (the-object cylinder inner-cylinder)))
         (inner-top (when inner (the-object inner (end-arcs 1) (equi-spaced-points (1+ n)))))
         (inner-bottom (when inner (the-object inner (end-arcs 0) (equi-spaced-points (1+ n))))))
    (append (mapcar #'(lambda (p1 p2 p3 p4) (list p1 p2 p4 p3))
                    top bottom (rest top) (rest bottom))
            (when (and (the-object cylinder top-cap?) (not (or hollow? inner?)))
              (list top))
            (when (and (the-object cylinder bottom-cap?) (not (or hollow? inner?)))
              (list bottom))
            (when (and (the-object cylinder closed?) (not (or hollow? inner?)))
              (list (list (first top) (first bottom) (lastcar bottom) (lastcar top))))
            (when (and hollow? (not inner?))
              (append (mapcar #'list top (rest top) (rest inner-top) inner-top)
                      (mapcar #'list bottom (rest bottom) (rest inner-bottom) inner-bottom)
                      (list (list (first top) (first inner-top)
                                  (first inner-bottom) (first bottom))
                            (list (lastcar top) (lastcar inner-top)
                                  (lastcar inner-bottom) (lastcar bottom)))))
            (when (and hollow? inner) (cylinder-polygons inner)))))

(defun sphere-polygons (sphere)
  "Faces of a (possibly partial or hollow) sphere at *hidden-line-sections*
resolution, on the sphere's own parameterization."
  (let* ((right (the-object sphere (face-normal-vector :right)))
         (top (the-object sphere (face-normal-vector :top)))
         (center (the-object sphere center))
         (radius (the-object sphere radius))
         (h-start (the-object sphere start-horizontal-arc))
         (h-span (the-object sphere horizontal-start-to-end-angle))
         (v-start (the-object sphere start-vertical-arc))
         (v-span (the-object sphere vertical-start-to-end-angle))
         (m (arc-sections h-span))
         (n (max 2 (arc-sections v-span)))
         (full-turn? (near-to? h-span 2pi))
         (south (when (near-to? v-start (- pi/2))
                  (translate-along-vector center top (- radius))))
         (north (when (near-to? (+ v-start v-span) pi/2)
                  (translate-along-vector center top radius)))
         (rings (let (rings)
                  ;; The seam ring is the first ring again on a full
                  ;; turn, and the poles are one point each, so the
                  ;; mesh closes without boundary edges.
                  (dotimes (i (1+ m) (nreverse rings))
                    (if (and full-turn? (= i m))
                        (push (first (last rings)) rings)
                        (let* ((tangent (rotate-vector right (+ h-start (* i (/ h-span m))) top))
                               (normal (cross-vectors tangent top))
                               ring)
                          (dotimes (j (1+ n))
                            (push (cond ((and (= j 0) south) south)
                                        ((and (= j n) north) north)
                                        (t (let ((ray (rotate-vector tangent (+ v-start (* j (/ v-span n))) normal)))
                                             (translate-along-vector center ray radius))))
                                  ring))
                          (push (nreverse ring) rings)))))))
    (append (apply #'append
                   (mapcar #'(lambda (ring-1 ring-2)
                               (mapcar #'(lambda (p1 p2 p3 p4) (list p1 p2 p4 p3))
                                       ring-1 (rest ring-1) ring-2 (rest ring-2)))
                           rings (rest rings)))
            (when (and (the-object sphere inner-radius) (not (the-object sphere inner?)))
              (sphere-polygons (the-object sphere inner-sphere))))))

(defun torus-polygons (torus)
  "Faces of a (possibly partial) torus at *hidden-line-sections* resolution."
  (let* ((center (the-object torus center))
         (right (the-object torus (face-normal-vector :right)))
         (top (the-object torus (face-normal-vector :top)))
         (major (the-object torus major-radius))
         (minor (the-object torus minor-radius))
         (arc (the-object torus end-angle-normalized))
         (m (arc-sections arc))
         (n *hidden-line-sections*)
         (full-turn? (near-to? arc 2pi))
         (rings (let (rings)
                  ;; Each tube ring closes on its own first point, and
                  ;; a full ring of the torus closes on its first tube ring.
                  (dotimes (i (1+ m) (nreverse rings))
                    (if (and full-turn? (= i m))
                        (push (first (last rings)) rings)
                        (let* ((radial (rotate-vector right (* i (/ arc m)) top))
                               (ring-center (translate-along-vector center radial major))
                               ring)
                          (dotimes (j n)
                            (let ((angle (* j (/ 2pi n))))
                              (push (translate-along-vector
                                     (translate-along-vector ring-center radial (* minor (cos angle)))
                                     top (* minor (sin angle)))
                                    ring)))
                          (setq ring (nreverse ring))
                          (push (append ring (list (first ring))) rings)))))))
    (append (apply #'append
                   (mapcar #'(lambda (ring-1 ring-2)
                               (mapcar #'(lambda (p1 p2 p3 p4) (list p1 p2 p4 p3))
                                       ring-1 (rest ring-1) ring-2 (rest ring-2)))
                           rings (rest rings)))
            (when (and (< arc 2pi) (the-object torus end-caps?))
              (list (first rings) (lastcar rings)))
            (when (the-object torus inner-minor-radius)
              (torus-polygons (the-object torus inner-torus))))))

(defun brep-object? (object)
  "True for a surf:brep or surf:surface: an object whose display mesh
(ifs-array, ifs-indices) occludes and gives the silhouettes of its curved
faces, and whose own wireframe (edges, iso-curves) is its lines."
  ;; (string '#:brep) so the name folds the way the running image does
  ;; (lower case in modern-mode Allegro).
  (some #'(lambda (name)
            (let ((type (find-symbol name :surf)))
              (and type (gdl::gdl-object-symbol? type) (typep object type))))
        (list (string '#:brep) (string '#:surface))))

(defun brep-polygons (brep)
  "The brep's (or surface's) display tessellation as triangles, from its
ifs-array and ifs-indices (present on every surf:brep and surf:surface)."
  (let ((array (the-object brep ifs-array)))
    (mapcar #'(lambda (indices) (mapcar #'(lambda (index) (aref array index)) indices))
            (the-object brep ifs-indices))))


;;
;; Cubic beziers.
;;

(defun bezier-at (control-points u)
  "Point on the cubic bezier through CONTROL-POINTS at parameter U."
  (destructuring-bind (p0 p1 p2 p3) control-points
    (let* ((v (- 1 u))
           (a (* v v v)) (b (* 3 v v u)) (c (* 3 v u u)) (d (* u u u)))
      (make-point (+ (* a (get-x p0)) (* b (get-x p1)) (* c (get-x p2)) (* d (get-x p3)))
                  (+ (* a (get-y p0)) (* b (get-y p1)) (* c (get-y p2)) (* d (get-y p3)))
                  (+ (* a (get-z p0)) (* b (get-z p1)) (* c (get-z p2)) (* d (get-z p3)))))))

(defun bezier-split (control-points u)
  "The two cubic beziers into which the one through CONTROL-POINTS splits at U
(de Casteljau); values LEFT and RIGHT, each a list of four points."
  (flet ((lerp (p q) (add-vectors p (scalar*vector u (subtract-vectors q p)))))
    (destructuring-bind (p0 p1 p2 p3) control-points
      (let* ((q0 (lerp p0 p1)) (q1 (lerp p1 p2)) (q2 (lerp p2 p3))
             (r0 (lerp q0 q1)) (r1 (lerp q1 q2))
             (s (lerp r0 r1)))
        (values (list p0 q0 r0 s) (list s r1 q2 p3))))))

(defun bezier-sub (control-points u0 u1)
  "The cubic bezier that is the piece of the one through CONTROL-POINTS between
parameters U0 and U1, or nil when the piece is empty."
  (cond ((>= u0 u1) nil)
        ((and (<= u0 0) (>= u1 1)) control-points)
        (t (let ((right (if (> u0 0) (nth-value 1 (bezier-split control-points u0)) control-points)))
             (if (< u1 1)
                 (nth-value 0 (bezier-split right (/ (- u1 u0) (- 1 u0))))
                 right)))))

(defun degenerate-bezier? (control-points)
  (let ((first (first control-points)))
    (every #'(lambda (point) (coincident-point? point first)) (rest control-points))))


;;
;; Triangulation.
;;

(defun polygon-normal (points)
  "Newell normal of a planar polygon, not unitized."
  (let ((nx 0d0) (ny 0d0) (nz 0d0))
    (loop for (p q) on points
          do (let ((q (or q (first points))))
               (incf nx (* (- (get-y p) (get-y q)) (+ (get-z p) (get-z q))))
               (incf ny (* (- (get-z p) (get-z q)) (+ (get-x p) (get-x q))))
               (incf nz (* (- (get-x p) (get-x q)) (+ (get-y p) (get-y q))))))
    (make-vector nx ny nz)))

(defun clean-polygon (points)
  "POINTS without consecutive duplicates and without a closing repeat."
  (let (result)
    (dolist (point points)
      (unless (and result (coincident-point? point (first result)))
        (push point result)))
    (setq result (nreverse result))
    (if (and (> (length result) 1) (coincident-point? (first result) (lastcar result)))
        (butlast result)
        result)))

;; The ear clipper proper works on the ring as three parallel vectors (the
;; points, and their two coordinates in the polygon's plane) holding the
;; live ring in elements 0 to n-1.  It is written once and compiled twice:
;; for coordinates that are all double-floats, with the arithmetic declared,
;; and for any other numbers.  Both clip the same ears in the same order.
(macrolet ((define-ear-clipper (name vector-type number-type plus-one minus-one)
             `(defun ,name (objects us vs count)
                (declare (simple-vector objects) (type ,vector-type us vs) (fixnum count)
                         (optimize (speed 3) (safety 1) (debug 0)))
                (let ((n count)
                      (sign (let ((total 0d0))
                              (dotimes (i count)
                                (let ((j (if (= i (1- count)) 0 (1+ i))))
                                  (incf total (- (* (aref us i) (aref vs j))
                                                 (* (aref us j) (aref vs i))))))
                              (if (minusp total) ,minus-one ,plus-one)))
                      (triangles nil))
                  (declare (fixnum n) (type ,number-type sign))
                  (flet ((area2 (ua va ub vb uc vc)
                           (declare (type ,number-type ua va ub vb uc vc))
                           (- (* (- ub ua) (- vc va)) (* (- uc ua) (- vb va)))))
                    (declare (inline area2))
                    (loop while (> n 3)
                          do (let ((ear
                                     (dotimes (i n nil)
                                       (let* ((ia (if (zerop i) (1- n) (1- i)))
                                              (ic (if (= i (1- n)) 0 (1+ i)))
                                              (a (aref objects ia)) (b (aref objects i)) (c (aref objects ic))
                                              (ua (aref us ia)) (va (aref vs ia))
                                              (ub (aref us i)) (vb (aref vs i))
                                              (uc (aref us ic)) (vc (aref vs ic)))
                                         (when (and (> (* sign (area2 ua va ub vb uc vc)) 0)
                                                    ;; no other point of the ring in the ear
                                                    (dotimes (k n t)
                                                      (let ((p (aref objects k)))
                                                        (when (and (not (eq p a)) (not (eq p b)) (not (eq p c))
                                                                   (let ((up (aref us k)) (vp (aref vs k)))
                                                                     (and (>= (* sign (area2 ua va ub vb up vp)) 0)
                                                                          (>= (* sign (area2 ub vb uc vc up vp)) 0)
                                                                          (>= (* sign (area2 uc vc ua va up vp)) 0))))
                                                          (return nil)))))
                                           (return i))))))
                               (if ear
                                   (let* ((ia (if (zerop ear) (1- n) (1- ear)))
                                          (ic (if (= ear (1- n)) 0 (1+ ear)))
                                          (b (aref objects ear)))
                                     (push (list (aref objects ia) b (aref objects ic)) triangles)
                                     ;; the first element that is this point
                                     ;; leaves the ring, as (remove b ring
                                     ;; :count 1) took it
                                     (let ((gone (or (position b objects :end n :test #'eq) ear)))
                                       (declare (fixnum gone))
                                       (loop for k of-type fixnum from gone below (1- n)
                                             do (setf (aref objects k) (aref objects (1+ k))
                                                      (aref us k) (aref us (1+ k))
                                                      (aref vs k) (aref vs (1+ k))))
                                       (decf n)))
                                   ;; No ear: degenerate ring, fan the rest.
                                   (progn
                                     (loop for k of-type fixnum from 1 below (1- n)
                                           do (push (list (aref objects 0) (aref objects k) (aref objects (1+ k)))
                                                    triangles))
                                     (setq n 0)))))
                    (when (= n 3)
                      (push (list (aref objects 0) (aref objects 1) (aref objects 2)) triangles))
                    triangles)))))
  (define-ear-clipper ear-clip-doubles (simple-array double-float (*)) double-float 1d0 -1d0)
  (define-ear-clipper ear-clip-numbers simple-vector real 1 -1))

(defun triangulate-polygon (points)
  "List of triangles (lists of three 3D points) covering the planar polygon
POINTS, by ear clipping in the polygon's plane; falls back to a fan for a
polygon it cannot clip."
  (let* ((points (clean-polygon points))
         (count (length points)))
    (cond ((< count 3) nil)
          ((= count 3) (list points))
          (t
           (let* ((normal (polygon-normal points))
                  (ax (abs (get-x normal))) (ay (abs (get-y normal))) (az (abs (get-z normal)))
                  (u (if (and (>= ax ay) (>= ax az)) #'get-y #'get-x))
                  (v (cond ((and (>= ax ay) (>= ax az)) #'get-z)
                           ((>= ay az) #'get-z)
                           (t #'get-y)))
                  (objects (coerce points 'simple-vector))
                  (objects (if (eq objects points) (copy-seq objects) objects)) ; the clipper shifts it
                  (us (map 'simple-vector u points))
                  (vs (map 'simple-vector v points)))
             (if (and (every #'(lambda (number) (typep number 'double-float)) us)
                      (every #'(lambda (number) (typep number 'double-float)) vs))
                 (ear-clip-doubles objects
                                   (coerce us '(simple-array double-float (*)))
                                   (coerce vs '(simple-array double-float (*)))
                                   count)
                 (ear-clip-numbers objects us vs count)))))))


;;
;; The scene: projected vertices, triangles with their view-space
;; planes, the candidates and the exact occluders.
;;

(defstruct (hlr-scene (:constructor %make-hlr-scene))
  (vertex-ids (make-hash-table :test #'equal))          ; quantized coordinates -> id
  (points (make-array 0 :adjustable t :fill-pointer t))   ; 3D points
  (xs (make-array 0 :adjustable t :fill-pointer t))       ; view x
  (ys (make-array 0 :adjustable t :fill-pointer t))       ; view y
  (ds (make-array 0 :adjustable t :fill-pointer t))       ; depth toward the eye
  (triangles (make-array 0 :adjustable t :fill-pointer t)) ; hlr-triangle structs
  (candidates nil)                                          ; hlr-candidate structs
  (occluders nil)                                           ; hlr-occluder structs
  projection-vector view-transform snap-to)

;; The triangle's corners in view space are kept on it, typed, so that
;; the tests run on every point and every candidate (triangle-contains?,
;; the depth comparison) read unboxed doubles from the triangle itself
;; and do the same arithmetic as before without consing.
(defstruct hlr-triangle
  (a 0 :type fixnum) (b 0 :type fixnum) (c 0 :type fixnum) ; vertex ids
  (x0 0d0 :type double-float) (y0 0d0 :type double-float)
  (x1 0d0 :type double-float) (y1 0d0 :type double-float)
  (x2 0d0 :type double-float) (y2 0d0 :type double-float)
  (xmin 0d0 :type double-float) (xmax 0d0 :type double-float)
  (ymin 0d0 :type double-float) (ymax 0d0 :type double-float)
  (pa 0d0 :type double-float) (pb 0d0 :type double-float) (pc 0d0 :type double-float) ; depth plane: d = pa x + pb y + pc
  (occludes? t))   ; nil for the mesh of an analytic object: splits only, the exact test hides

(defstruct hlr-candidate
  kind             ; :line (points = two endpoints) or :bezier (points = four control points)
  points
  object
  self-visible?    ; never hidden by its own object's exact test (it lies on the limb)
  snap)            ; nil, or a function taking a point back onto the owner's surface for the self test

(defstruct hlr-occluder
  object xmin xmax ymin ymax
  hidden-fn)       ; 3D point -> true when the ray from it toward the eye enters the solid

(defun hlr-vertex-key (point)
  (let ((quantum *hidden-line-vertex-quantum*))
    (list (round (get-x point) quantum)
          (round (get-y point) quantum)
          (round (get-z point) quantum))))

(defun hlr-project (scene point)
  "Values X Y DEPTH of POINT in SCENE's view space."
  (let ((projected (project-to-plane point 1 (hlr-scene-projection-vector scene)
                                     (hlr-scene-view-transform scene)
                                     :snap-to (hlr-scene-snap-to scene))))
    (values (to-double-float (get-x projected))
            (to-double-float (get-y projected))
            (to-double-float (dot-vectors point (hlr-scene-projection-vector scene))))))

(defun hlr-vertex-id (scene point)
  "Index of POINT in SCENE, projecting it on first sight."
  (let ((key (hlr-vertex-key point)))
    (or (gethash key (hlr-scene-vertex-ids scene))
        (multiple-value-bind (x y d) (hlr-project scene point)
          (let ((id (vector-push-extend point (hlr-scene-points scene))))
            (vector-push-extend x (hlr-scene-xs scene))
            (vector-push-extend y (hlr-scene-ys scene))
            (vector-push-extend d (hlr-scene-ds scene))
            (setf (gethash key (hlr-scene-vertex-ids scene)) id))))))

(defun edge-key (a b) (if (< a b) (cons a b) (cons b a)))

(defun hlr-push-triangle (scene ids occludes?)
  (let ((triangle (hlr-make-triangle scene ids occludes?)))
    (when triangle (vector-push-extend triangle (hlr-scene-triangles scene)))))

(defun hlr-make-triangle (scene ids occludes?)
  "The scene triangle for vertex IDS, or nil for one seen edge-on."
  (let* ((xs (hlr-scene-xs scene)) (ys (hlr-scene-ys scene)) (ds (hlr-scene-ds scene))
         (a (aref ids 0)) (b (aref ids 1)) (c (aref ids 2))
         (x0 (aref xs a)) (y0 (aref ys a)) (d0 (aref ds a))
         (x1 (aref xs b)) (y1 (aref ys b)) (d1 (aref ds b))
         (x2 (aref xs c)) (y2 (aref ys c)) (d2 (aref ds c))
         (det (- (* (- x1 x0) (- y2 y0)) (* (- x2 x0) (- y1 y0)))))
    ;; An edge-on triangle hides nothing; leave it out of the occluders.
    (unless (< (abs det) 1d-14)
      (let* ((pa (/ (- (* (- d1 d0) (- y2 y0)) (* (- d2 d0) (- y1 y0))) det))
             (pb (/ (- (* (- x1 x0) (- d2 d0)) (* (- x2 x0) (- d1 d0))) det))
             (pc (- d0 (* pa x0) (* pb y0))))
        (make-hlr-triangle :a a :b b :c c
                           :x0 x0 :y0 y0 :x1 x1 :y1 y1 :x2 x2 :y2 y2
                           :xmin (min x0 x1 x2) :xmax (max x0 x1 x2)
                           :ymin (min y0 y1 y2) :ymax (max y0 y1 y2)
                           :pa pa :pb pb :pc pc
                           :occludes? occludes?)))))

(defun hlr-add-mesh (scene object polygons crease-angle
                     &key (occludes? t) (candidates? t) self-visible? silhouettes-only?)
  "Triangulate POLYGONS into SCENE and, when CANDIDATES?, push OBJECT's
crease, silhouette and boundary edges onto the candidates -- only the
silhouettes when SILHOUETTES-ONLY?.  With OCCLUDES? nil the triangles only
supply split points (an exact test hides instead).  Values: the 2D bounding
box of the mesh, xmin xmax ymin ymax."
  (multiple-value-bind (triangles candidates xmin xmax ymin ymax)
      (hlr-mesh-build scene object (hlr-mesh-ids scene polygons) crease-angle
                      :occludes? occludes? :candidates? candidates?
                      :self-visible? self-visible? :silhouettes-only? silhouettes-only?)
    (hlr-mesh-install scene triangles candidates)
    (values xmin xmax ymin ymax)))

;;
;; hlr-add-mesh in stages, so that several threads can share the work: the
;; points prepared (triangulated, keyed, projected) and the meshes built run
;; an object to a thread; giving out vertex ids and installing the built
;; meshes stay in one thread, in object order, so the scene is the same.
;;

(defun hlr-mesh-prepare (scene polygons)
  "POLYGONS triangulated, each triangle a list of point records #(point key x
y depth), in the order hlr-mesh-ids takes them.  Touches nothing shared."
  (let (result)
    (dolist (polygon polygons (nreverse result))
      (dolist (triangle (triangulate-polygon polygon))
        (push (mapcar #'(lambda (point)
                          (multiple-value-bind (x y d) (hlr-project scene point)
                            (vector point (hlr-vertex-key point) x y d)))
                      triangle)
              result)))))

(defun hlr-prepared-vertex-id (scene record)
  "hlr-vertex-id for a point record from hlr-mesh-prepare."
  (or (gethash (aref record 1) (hlr-scene-vertex-ids scene))
      (let ((id (vector-push-extend (aref record 0) (hlr-scene-points scene))))
        (vector-push-extend (aref record 2) (hlr-scene-xs scene))
        (vector-push-extend (aref record 3) (hlr-scene-ys scene))
        (vector-push-extend (aref record 4) (hlr-scene-ds scene))
        (setf (gethash (aref record 1) (hlr-scene-vertex-ids scene)) id))))

(defun hlr-mesh-ids (scene polygons &optional (prepared nil prepared?))
  "The vertex-id triangles of POLYGONS (or of their PREPARED records), giving
new points ids in SCENE; triangles with a repeated vertex are left out."
  (let (result)
    (flet ((keep (ids)
             (unless (or (= (aref ids 0) (aref ids 1))
                         (= (aref ids 1) (aref ids 2))
                         (= (aref ids 0) (aref ids 2)))
               (push ids result))))
      (if prepared?
          (dolist (triangle prepared)
            (keep (map 'vector #'(lambda (record) (hlr-prepared-vertex-id scene record)) triangle)))
          (dolist (polygon polygons)
            (dolist (triangle (triangulate-polygon polygon))
              (keep (map 'vector #'(lambda (point) (hlr-vertex-id scene point)) triangle))))))
    (nreverse result)))

(defun hlr-mesh-install (scene triangles candidates)
  "Put a built mesh's TRIANGLES and CANDIDATES (in the order made) into SCENE."
  (dolist (triangle triangles) (vector-push-extend triangle (hlr-scene-triangles scene)))
  (dolist (candidate candidates) (push candidate (hlr-scene-candidates scene))))

(defun hlr-mesh-build (scene object triangles crease-angle
                       &key (occludes? t) (candidates? t) self-visible? silhouettes-only?)
  "The mesh of vertex-id TRIANGLES built as hlr-add-mesh builds it, reading
SCENE's points but changing nothing shared.  Values: the scene triangles and
the candidates, each in the order made, and the 2D box xmin xmax ymin ymax."
  (let* ((triangles (coerce triangles 'vector))
         (made-triangles nil)
         (made-candidates nil)
         (count (length triangles))
         (normals nil)
         (facing nil)
         (edge-map (make-hash-table :test #'equal))
         (points (hlr-scene-points scene))
         (xs (hlr-scene-xs scene)) (ys (hlr-scene-ys scene))
         (view (hlr-scene-projection-vector scene))
         (xmin nil) (xmax nil) (ymin nil) (ymax nil))
    (flet ((normal-of (ids)
             (let ((p (aref points (aref ids 0)))
                   (q (aref points (aref ids 1)))
                   (r (aref points (aref ids 2))))
               (cross-vectors (subtract-vectors q p) (subtract-vectors r p))))
           (register (index)
             (let ((ids (aref triangles index)))
               (dolist (pair (list (cons (aref ids 0) (aref ids 1))
                                   (cons (aref ids 1) (aref ids 2))
                                   (cons (aref ids 2) (aref ids 0))))
                 (push index (gethash (edge-key (car pair) (cdr pair)) edge-map)))))
           (directed? (ids from to)
             ;; does triangle IDS traverse the edge from FROM to TO?
             (or (and (= (aref ids 0) from) (= (aref ids 1) to))
                 (and (= (aref ids 1) from) (= (aref ids 2) to))
                 (and (= (aref ids 2) from) (= (aref ids 0) to))))
           (flip (index)
             (let ((ids (aref triangles index)))
               (rotatef (aref ids 1) (aref ids 2)))))
      ;; Drop zero-area triangles, then key the edges.
      (let ((keep (loop for index from 0 below count
                        for normal = (normal-of (aref triangles index))
                        unless (< (sqrt (dot-vectors normal normal)) 1d-12)
                          collect index)))
        (setq triangles (map 'vector #'(lambda (index) (aref triangles index)) keep)
              count (length triangles)
              normals (make-array count)
              facing (make-array count)))
      (dotimes (index count) (register index))
      ;; Orient neighbors consistently across manifold edges.
      (let ((visited (make-array count :element-type 'bit :initial-element 0)))
        (dotimes (seed count)
          (when (zerop (aref visited seed))
            (setf (aref visited seed) 1)
            (let ((stack (list seed)))
              (loop while stack
                    do (let* ((index (pop stack))
                              (ids (aref triangles index)))
                         (dolist (pair (list (cons (aref ids 0) (aref ids 1))
                                             (cons (aref ids 1) (aref ids 2))
                                             (cons (aref ids 2) (aref ids 0))))
                           (let ((sharers (gethash (edge-key (car pair) (cdr pair)) edge-map)))
                             (when (= (length sharers) 2)
                               (dolist (other sharers)
                                 (when (and (/= other index) (zerop (aref visited other)))
                                   (when (directed? (aref triangles other) (car pair) (cdr pair))
                                     (flip other))
                                   (setf (aref visited other) 1)
                                   (push other stack))))))))))))
      ;; Normals, facing, the scene triangles and the 2D box.
      (dotimes (index count)
        (let ((ids (aref triangles index))
              (normal (unitize-vector (normal-of (aref triangles index)))))
          (setf (aref normals index) normal
                (aref facing index) (> (dot-vectors normal view) 1d-9))
          (dotimes (k 3)
            (let ((x (aref xs (aref ids k))) (y (aref ys (aref ids k))))
              (setq xmin (if xmin (min xmin x) x) xmax (if xmax (max xmax x) x)
                    ymin (if ymin (min ymin y) y) ymax (if ymax (max ymax y) y))))
          (let ((triangle (hlr-make-triangle scene ids occludes?)))
            (when triangle (push triangle made-triangles)))))
      ;; Candidate edges.
      (when candidates?
        (let ((cos-crease (cos crease-angle)))
          (maphash #'(lambda (key sharers)
                       (let ((candidate?
                               (case (length sharers)
                                 (1 (not silhouettes-only?))
                                 (2 (let ((i (first sharers)) (j (second sharers)))
                                      (if silhouettes-only?
                                          ;; Orientation-free: the flood fill
                                          ;; cannot cross a T-junction, so
                                          ;; align j's normal to i's first.
                                          ;; Coplanar pairs never qualify.
                                          (let* ((ni (aref normals i))
                                                 (nj (aref normals j))
                                                 (d (dot-vectors ni nj))
                                                 (nj (if (minusp d) (reverse-vector nj) nj)))
                                            (and (< (abs d) (- 1 1d-6))
                                                 (not (eq (> (dot-vectors ni view) 0)
                                                          (> (dot-vectors nj view) 0)))))
                                          (or (not (eq (aref facing i) (aref facing j)))
                                              (< (dot-vectors (aref normals i) (aref normals j))
                                                 (- cos-crease 1d-9))))))
                                 (t (not silhouettes-only?)))))
                         (when candidate?
                           (push (make-hlr-candidate :kind :line
                                                     :points (list (aref points (car key))
                                                                   (aref points (cdr key)))
                                                     :object object
                                                     :self-visible? self-visible?)
                                 made-candidates))))
                   edge-map)))
      (values (nreverse made-triangles) (nreverse made-candidates)
              (or xmin 0d0) (or xmax 0d0) (or ymin 0d0) (or ymax 0d0)))))

(defun hlr-add-wire (scene object)
  "OBJECT's wireframe lines and curves as candidates (it has no faces, so it
never occludes).  Returns true when it contributed anything."
  (let ((any? nil))
    (dolist (line (the-object object %lines-to-draw%))
      (unless (coincident-point? (first line) (second line))
        (setq any? t)
        (push (make-hlr-candidate :kind :line :points (list (first line) (second line)) :object object)
              (hlr-scene-candidates scene))))
    (dolist (curve (the-object object %curves-to-draw%))
      (unless (degenerate-bezier? curve)
        (setq any? t)
        (push (make-hlr-candidate :kind :bezier :points (copy-list curve) :object object)
              (hlr-scene-candidates scene))))
    any?))

(defun hlr-feed-in-threads (scene objects projection-vector immune-objects)
  "Feed OBJECTS into SCENE as compute-hidden-lines' own loop does, its object
at a time, but with the meshes' points prepared and the meshes built
*hidden-line-threads* objects at a time.  Values: the pass-through and
clipped objects, each pushed in the order that loop pushes them."
  (let* ((plan (mapcar #'(lambda (object)
                           ;; the loop's own decisions, made up front
                           (cond ((or (not (typep object 'base-object)) (member object immune-objects))
                                  (list :pass object))
                                 ((and (brep-object? object) (hidden-line-polygons object))
                                  (list :brep object (hidden-line-polygons object) nil))
                                 (t (let ((polygons (hidden-line-polygons object)))
                                      (if polygons
                                          (list :mesh object polygons (hlr-exact-info object projection-vector))
                                          (list :wire object))))))
                       objects))
         (meshes (coerce (remove-if-not #'(lambda (entry) (member (first entry) '(:brep :mesh))) plan) 'vector))
         (count (length meshes))
         (prepared (make-array count))
         (built (make-array count))
         (ids (make-array count))
         pass-through clipped-objects)
    ;; the points of every mesh, in threads
    (hlr-parallel-indices count #'(lambda (index worker)
                                    (declare (ignore worker))
                                    (setf (aref prepared index) (hlr-mesh-prepare scene (third (aref meshes index))))))
    ;; vertex ids, in order
    (dotimes (index count)
      (setf (aref ids index) (hlr-mesh-ids scene nil (aref prepared index))))
    ;; the meshes, in threads
    (hlr-parallel-indices count
                          #'(lambda (index worker)
                              (declare (ignore worker))
                              (destructuring-bind (kind object polygons exact) (aref meshes index)
                                (declare (ignore polygons))
                                (setf (aref built index)
                                      (multiple-value-list
                                       (if (eq kind :brep)
                                           (hlr-mesh-build scene object (aref ids index) (object-crease-angle object)
                                                           :silhouettes-only? t)
                                           (hlr-mesh-build scene object (aref ids index) (object-crease-angle object)
                                                           :occludes? (null exact)
                                                           :candidates? (or (null exact) (eq (getf exact :kind) :torus))
                                                           :self-visible? (and exact t))))))))
    ;; installed, with everything else, in object order
    (let ((index -1))
      (dolist (entry plan)
        (destructuring-bind (kind object &optional polygons exact) entry
          (declare (ignore polygons))
          (ecase kind
            (:pass (push object pass-through))
            (:brep
             (destructuring-bind (triangles candidates &rest box) (aref built (incf index))
               (declare (ignore box))
               (hlr-mesh-install scene triangles candidates))
             (hlr-add-wire scene object)
             (push object clipped-objects))
            (:mesh
             (destructuring-bind (triangles candidates xmin xmax ymin ymax) (aref built (incf index))
               (hlr-mesh-install scene triangles candidates)
               (when exact
                 (let ((pad (* 0.01 (max (- xmax xmin) (- ymax ymin)))))
                   (push (make-hlr-occluder :object object
                                            :xmin (- xmin pad) :xmax (+ xmax pad)
                                            :ymin (- ymin pad) :ymax (+ ymax pad)
                                            :hidden-fn (getf exact :hidden-fn))
                         (hlr-scene-occluders scene)))
                 (dolist (candidate (getf exact :candidates))
                   (push candidate (hlr-scene-candidates scene)))))
             (push object clipped-objects))
            (:wire (if (hlr-add-wire scene object)
                       (push object clipped-objects)
                       (push object pass-through)))))))
    (values pass-through clipped-objects)))


;;
;; The analytic primitives: exact occlusion tests and exact candidates.
;;
;; Each test works in the object's own frame (right, rear, top) and
;; answers whether the ray from a point toward the eye enters the
;; solid: the set of ray parameters inside the solid is found in closed
;; form (a quadric between two planes for the cylinder family, a sphere
;; for the sphere, sampled along the ray for the torus) and the point
;; is hidden when that set reaches beyond a small tolerance in front of
;; it.  A point on a front-facing surface has the solid behind it and
;; is visible; a point on a back-facing surface has it in front and is
;; hidden; a point on the limb grazes and is visible.
;;

(defparameter +hlr-infinity+ 1d300)

(defun hlr-frame (object)
  "Values CENTER RIGHT REAR TOP of OBJECT's reference frame."
  (values (the-object object center)
          (the-object object (face-normal-vector :right))
          (the-object object (face-normal-vector :rear))
          (the-object object (face-normal-vector :top))))

(defun hlr-local-point (point center right rear top)
  (let ((delta (subtract-vectors point center)))
    (values (dot-vectors delta right) (dot-vectors delta rear) (dot-vectors delta top))))

(defun hlr-local-vector (vector right rear top)
  (values (dot-vectors vector right) (dot-vectors vector rear) (dot-vectors vector top)))

(defun hlr-global-point (x y z center right rear top)
  (translate-along-vector
   (translate-along-vector (translate-along-vector center right x) rear y)
   top z))

(defun quadratic-negative-set (a b c)
  "The parameter intervals, as a list of (lo . hi), where a s^2 + b s + c < 0."
  (let ((inf +hlr-infinity+))
    (cond ((< (abs a) 1d-14)
           (cond ((< (abs b) 1d-14) (when (< c 0) (list (cons (- inf) inf))))
                 ((> b 0) (list (cons (- inf) (/ (- c) b))))
                 (t (list (cons (/ (- c) b) inf)))))
          (t (let ((discriminant (- (* b b) (* 4 a c))))
               (cond ((> a 0)
                      (when (> discriminant 0)
                        (let ((root (sqrt discriminant)))
                          (list (cons (/ (- (- b) root) (* 2 a)) (/ (+ (- b) root) (* 2 a)))))))
                     ((<= discriminant 0) (list (cons (- inf) inf)))
                     (t (let* ((root (sqrt discriminant))
                               (s1 (/ (+ (- b) root) (* 2 a)))   ; a < 0: this one is the smaller
                               (s2 (/ (- (- b) root) (* 2 a))))
                          (list (cons (- inf) s1) (cons s2 inf))))))))))

(defun slab-interval (p v lo hi)
  "The parameter interval (lo . hi) where lo <= p + s v <= hi, or nil."
  (cond ((< (abs v) 1d-14)
         (when (and (>= p lo) (<= p hi)) (cons (- +hlr-infinity+) +hlr-infinity+)))
        (t (let ((s1 (/ (- lo p) v)) (s2 (/ (- hi p) v)))
             (cons (min s1 s2) (max s1 s2))))))

(defun intersect-intervals (intervals interval)
  (when interval
    (loop for (lo . hi) in intervals
          for new-lo = (max lo (car interval))
          for new-hi = (min hi (cdr interval))
          when (< new-lo new-hi) collect (cons new-lo new-hi))))

(defun hidden-by-intervals? (intervals tolerance)
  "True when some interval of the ray lies inside the solid ahead of the point
by more than TOLERANCE."
  (some #'(lambda (interval)
            (and (> (cdr interval) 0)
                 (> (- (cdr interval) (max (car interval) 0d0)) tolerance)))
        intervals))

(defun cylinder-exact-info (cylinder view)
  "Exact occluder and candidates for a full, solid cylinder or frustum."
  (multiple-value-bind (center right rear top) (hlr-frame cylinder)
    (let* ((r1 (to-double-float (the-object cylinder radius-1)))
           (r2 (to-double-float (the-object cylinder radius-2)))
           (len (to-double-float (the-object cylinder length)))
           (half (/ len 2))
           (k (/ (- r2 r1) len))
           (size (max r1 r2 len))
           (tolerance (* 1d-6 size)))
      (multiple-value-bind (vx vy vz) (hlr-local-vector view right rear top)
        (labels ((hidden? (point)
                   (multiple-value-bind (px py pz) (hlr-local-point point center right rear top)
                     (let* ((r0 (+ r1 (* k (+ py half))))
                            (a (- (+ (* vx vx) (* vz vz)) (* k k vy vy)))
                            (b (- (* 2 (+ (* px vx) (* pz vz))) (* 2 r0 k vy)))
                            (c (- (+ (* px px) (* pz pz)) (* r0 r0))))
                       (hidden-by-intervals?
                        (intersect-intervals (quadratic-negative-set a b c)
                                             (slab-interval py vy (- half) half))
                        tolerance))))
                 (rim-snap (point)
                   ;; back onto the rim of whichever cap the point belongs to
                   (multiple-value-bind (px py pz) (hlr-local-point point center right rear top)
                     (let* ((bottom? (< py 0))
                            (radius (if bottom? r1 r2))
                            (rho (sqrt (+ (* px px) (* pz pz))))
                            (scale (if (> rho 1d-12) (/ radius rho) 0d0)))
                       (hlr-global-point (* px scale) (if bottom? (- half) half) (* pz scale)
                                         center right rear top)))))
          (let ((candidates nil)
                (rho (sqrt (+ (* vx vx) (* vz vz)))))
            ;; Silhouette generators: surface normal (cos t, -k, sin t)
            ;; perpendicular to the view, cos(t - phi) = k vy / rho.
            (when (> rho 1d-9)
              (let ((cos-value (/ (* k vy) rho)))
                (when (<= (abs cos-value) 1)
                  (let ((phi (atan vz vx)) (delta (acos cos-value)))
                    (dolist (theta (list (+ phi delta) (- phi delta)))
                      (let ((bottom (hlr-global-point (* r1 (cos theta)) (- half) (* r1 (sin theta))
                                                      center right rear top))
                            (top-point (hlr-global-point (* r2 (cos theta)) half (* r2 (sin theta))
                                                         center right rear top)))
                        (unless (coincident-point? bottom top-point)
                          (push (make-hlr-candidate :kind :line :points (list bottom top-point)
                                                    :object cylinder :self-visible? t)
                                candidates))))))))
            ;; Cap circles: the wireframe's own beziers, self-tested on the true rim.
            (dolist (curve (the-object cylinder %curves-to-draw%))
              (unless (degenerate-bezier? curve)
                (push (make-hlr-candidate :kind :bezier :points (copy-list curve)
                                          :object cylinder :snap #'rim-snap)
                      candidates)))
            (list :kind :cylinder :hidden-fn #'hidden? :candidates candidates)))))))

(defun sphere-exact-info (sphere view)
  "Exact occluder and candidates for a full, solid sphere."
  (let* ((center (the-object sphere center))
         (radius (to-double-float (the-object sphere radius)))
         (tolerance (* 1d-6 radius)))
    (flet ((hidden? (point)
             (let* ((delta (subtract-vectors point center))
                    (b (* 2 (dot-vectors delta view)))
                    (c (- (dot-vectors delta delta) (* radius radius))))
               (hidden-by-intervals? (quadratic-negative-set 1d0 b c) tolerance))))
      ;; The limb: the great circle in the plane through the center
      ;; perpendicular to the view, visible by construction.
      (let ((candidates (mapcar #'(lambda (curve)
                                    (make-hlr-candidate :kind :bezier :points curve
                                                        :object sphere :self-visible? t))
                                (arc-curves (make-face-ht (alignment :top view)) radius center 0 2pi))))
        (list :kind :sphere :hidden-fn #'hidden? :candidates candidates)))))

(defun torus-exact-info (torus view)
  "Exact occluder for a full, solid torus: the ray is sampled through the
torus's bounding sphere against the implicit surface.  Its candidates stay
the mesh's silhouette edges, taken as lying on the limb."
  (multiple-value-bind (center right rear top) (hlr-frame torus)
    (let* ((major (to-double-float (the-object torus major-radius)))
           (minor (to-double-float (the-object torus minor-radius)))
           (outer (+ major minor))
           (tolerance (* 1d-6 minor))
           (margin (* 2d-4 minor minor))
           (samples 64))
      (multiple-value-bind (vx vy vz) (hlr-local-vector view right rear top)
        (flet ((hidden? (point)
                 (multiple-value-bind (px py pz) (hlr-local-point point center right rear top)
                   (let* ((b (* 2 (+ (* px vx) (* py vy) (* pz vz))))
                          (c (- (+ (* px px) (* py py) (* pz pz)) (* outer outer)))
                          (interval (first (quadratic-negative-set 1d0 b c))))
                     (when (and interval (> (cdr interval) tolerance))
                       (let* ((start (max (car interval) tolerance))
                              (step (/ (- (cdr interval) start) samples)))
                         (loop for i from 0 to samples
                               for s = (+ start (* i step))
                               for x = (+ px (* s vx)) for y = (+ py (* s vy)) for z = (+ pz (* s vz))
                               for ring = (- (sqrt (+ (* x x) (* y y))) major)
                               thereis (< (+ (* ring ring) (* z z) (- (* minor minor))) (- margin)))))))))
          (list :kind :torus :hidden-fn #'hidden? :candidates nil))))))

(defun hlr-exact-info (object view)
  "Plist (:kind :hidden-fn :candidates) when OBJECT is one of the analytic
primitives the remover treats exactly, else nil."
  (cond ((and (typep object 'cylinder)
              (near-to? (the-object object arc) 2pi)
              (not (the-object object hollow?))
              (not (the-object object inner?)))
         (cylinder-exact-info object view))
        ((and (typep object 'sphere) (the-object object simple?))
         (sphere-exact-info object view))
        ((and (typep object 'torus)
              (near-to? (the-object object end-angle-normalized) 2pi)
              (not (the-object object inner-minor-radius)))
         (torus-exact-info object view))
        (t nil)))


;;
;; Classification.
;;

(declaim (inline segment-parameter))
(defun segment-parameter (ax ay bx by ux uy vx vy)
  "Parameter t along A->B where it crosses U->V strictly inside both, or nil.
For a collinear overlap, the parameters of U and V that fall inside A->B."
  (declare (double-float ax ay bx by ux uy vx vy)
           (optimize (speed 3) (safety 1) (debug 0)))
  (let* ((rx (- bx ax)) (ry (- by ay))
         (sx (- vx ux)) (sy (- vy uy))
         (denominator (- (* rx sy) (* ry sx)))
         (qx (- ux ax)) (qy (- uy ay))
         (scale (max 1d-300 (* (+ (abs rx) (abs ry)) (+ (abs sx) (abs sy))))))
    (if (< (abs denominator) (* 1d-12 scale))
        ;; Parallel.  Collinear when u lies on the line through a,b.
        (when (< (abs (- (* qx ry) (* qy rx))) (* 1d-9 scale))
          (let ((rr (+ (* rx rx) (* ry ry))))
            (when (> rr 0)
              (let ((tu (/ (+ (* qx rx) (* qy ry)) rr))
                    (tv (/ (+ (* (- vx ax) rx) (* (- vy ay) ry)) rr)))
                (remove-if-not #'(lambda (u) (and (> u 1d-9) (< u (- 1 1d-9)))) (list tu tv))))))
        (let ((u (/ (- (* qx ry) (* qy rx)) denominator))
              (u-t (/ (- (* qx sy) (* qy sx)) denominator)))
          (when (and (>= u -1d-9) (<= u (+ 1 1d-9)) (> u-t 1d-9) (< u-t (- 1 1d-9)))
            (list u-t))))))

(declaim (inline triangle-contains?))
(defun triangle-contains? (scene triangle x y tolerance)
  ;; The corners are the scene's own xs and ys, copied onto the triangle
  ;; when it was made (hlr-make-triangle).
  (declare (ignore scene) (type hlr-triangle triangle) (double-float x y tolerance)
           (optimize (speed 3) (safety 1) (debug 0)))
  (let* ((x0 (hlr-triangle-x0 triangle)) (y0 (hlr-triangle-y0 triangle))
         (x1 (hlr-triangle-x1 triangle)) (y1 (hlr-triangle-y1 triangle))
         (x2 (hlr-triangle-x2 triangle)) (y2 (hlr-triangle-y2 triangle))
         (area (- (* (- x1 x0) (- y2 y0)) (* (- x2 x0) (- y1 y0))))
         (sign (if (minusp area) -1d0 1d0))
         (e0 (* sign (- (* (- x1 x0) (- y y0)) (* (- x x0) (- y1 y0)))))
         (e1 (* sign (- (* (- x2 x1) (- y y1)) (* (- x x1) (- y2 y1)))))
         (e2 (* sign (- (* (- x0 x2) (- y y2)) (* (- x x2) (- y0 y2)))))
         (limit (- (* tolerance (abs area)))))
    (and (>= e0 limit) (>= e1 limit) (>= e2 limit))))

(defun sorted-distinct-splits (splits)
  "The double-floats SPLITS in increasing order, without the ones that lie
within 1e-9 of a split pushed after them: exactly
(sort (remove-duplicates SPLITS :test (lambda (u v) (< (abs (- u v)) 1d-9))) #'<),
which keeps the later of two near ones, but in n log n rather than n^2.  The
splits within 1e-9 of a value are next to it once sorted, so each needs only
its neighbors looked at."
  (let* ((count (length splits))
         (values (make-array count :element-type 'double-float))
         (order (make-array count :element-type 'fixnum)))
    (declare (fixnum count))
    ;; SPLITS is pushed, so its order is newest first: position 0 is the
    ;; last pushed.  remove-duplicates keeps the element nearer the END.
    (let ((index 0))
      (declare (fixnum index))
      (dolist (u splits)
        (setf (aref values index) (float u 1d0)
              (aref order index) index)
        (incf index)))
    (setq order (sort order #'< :key #'(lambda (index) (aref values index))))
    (let (kept)
      (loop for p from (1- count) downto 0
            for index = (aref order p)
            for value = (aref values index)
            unless (or (loop for q from (1+ p) below count
                             while (< (abs (- (aref values (aref order q)) value)) 1d-9)
                               thereis (> (aref order q) index))
                       (loop for q from (1- p) downto 0
                             while (< (abs (- (aref values (aref order q)) value)) 1d-9)
                               thereis (> (aref order q) index)))
              do (push value kept))
      kept)))

(defun merge-pieces (pieces)
  "PIECES (u0 u1 state) with consecutive equal states merged."
  (let (merged)
    (dolist (piece pieces (nreverse merged))
      (if (and merged (eq (third piece) (third (first merged))))
          (setf (second (first merged)) (second piece))
          (push (copy-list piece) merged)))))

(defun refine-transitions (pieces hidden-at)
  "Move every boundary between a visible and a hidden piece to the true
transition, bracketed between the pieces' midpoints and found by bisection
on HIDDEN-AT (parameter -> boolean).  A boolean bracket search rather than
gdl's binary-search, which hunts a numeric value and reports as it goes."
  (loop for (piece next) on pieces
        when (and next (not (eq (third piece) (third next))))
          do (let ((lo (/ (+ (first piece) (second piece)) 2))
                   (hi (/ (+ (first next) (second next)) 2))
                   (state (third piece)))
               (loop repeat *hidden-line-bisections*
                     while (> (- hi lo) 1d-12)
                     do (let ((mid (/ (+ lo hi) 2)))
                          (if (eq (funcall hidden-at mid) state)
                              (setq lo mid)
                              (setq hi mid))))
               (let ((cut (/ (+ lo hi) 2)))
                 (setf (second piece) cut
                       (first next) cut))))
  pieces)

(defun compute-hidden-lines (objects projection-vector view-transform snap-to &key immune-objects)
  "Plist (:clipped ((object visible-segments hidden-segments visible-curves hidden-curves) ...)
:pass-through (object ...)).  Segments are lists of two 3D points, curves
lists of four bezier control points."
  (let ((scene (%make-hlr-scene :projection-vector projection-vector
                                :view-transform view-transform
                                :snap-to snap-to))
        pass-through clipped-objects)
    ;; With threads, have the objects' meshes made (and kept in their slots)
    ;; several at a time first; feeding the scene below then finds them made.
    ;; A failure here is left for the feeding to meet and report as usual.
    (when (> *hidden-line-threads* 1)
      (let ((meshed (coerce (remove-if-not #'(lambda (object) (and (typep object 'base-object)
                                                                   (not (member object immune-objects))))
                                           objects)
                            'vector)))
        (ignore-errors
         (hlr-parallel-indices (length meshed)
                               #'(lambda (index worker)
                                   (declare (ignore worker))
                                   (hidden-line-polygons (aref meshed index)))))))
    ;; Feed the scene (in threads: hlr-feed-in-threads, the same feeding).
    (if (> *hidden-line-threads* 1)
        (multiple-value-setq (pass-through clipped-objects)
          (hlr-feed-in-threads scene objects projection-vector immune-objects))
        (dolist (object objects)
          ;; anything that is not a base-object has no lines or faces to
          ;; offer, and passes through like an immune object
          (cond ((or (not (typep object 'base-object))
                     (member object immune-objects))
                 (push object pass-through))
                ((and (brep-object? object) (hidden-line-polygons object))
                 ;; A brep's display tessellation is not conforming (T-junctions
                 ;; leave most triangle edges with one sharer), so its mesh edges
                 ;; would all read as boundaries.  The mesh occludes and gives
                 ;; the silhouettes of curved faces; the lines are the brep's
                 ;; own edges, its wireframe.
                 (hlr-add-mesh scene object (hidden-line-polygons object) (object-crease-angle object)
                               :silhouettes-only? t)
                 (hlr-add-wire scene object)
                 (push object clipped-objects))
                (t (let ((polygons (hidden-line-polygons object)))
                     (if polygons
                         (let ((exact (hlr-exact-info object projection-vector)))
                           (multiple-value-bind (xmin xmax ymin ymax)
                               (hlr-add-mesh scene object polygons (object-crease-angle object)
                                             :occludes? (null exact)
                                             :candidates? (or (null exact) (eq (getf exact :kind) :torus))
                                             :self-visible? (and exact t))
                             (when exact
                               (let ((pad (* 0.01 (max (- xmax xmin) (- ymax ymin)))))
                                 (push (make-hlr-occluder :object object
                                                          :xmin (- xmin pad) :xmax (+ xmax pad)
                                                          :ymin (- ymin pad) :ymax (+ ymax pad)
                                                          :hidden-fn (getf exact :hidden-fn))
                                       (hlr-scene-occluders scene)))
                               (dolist (candidate (getf exact :candidates))
                                 (push candidate (hlr-scene-candidates scene)))))
                           (push object clipped-objects))
                         (if (hlr-add-wire scene object)
                             (push object clipped-objects)
                             (push object pass-through))))))))
    (setq pass-through (nreverse pass-through)
          clipped-objects (nreverse clipped-objects))
    ;; Grid the occluders.
    (let* ((triangles (coerce (hlr-scene-triangles scene) 'simple-vector))
           ;; the scene is complete: simple copies of its growing arrays
           ;; for the reading that follows
           (xs (coerce (hlr-scene-xs scene) '(simple-array double-float (*))))
           (ys (coerce (hlr-scene-ys scene) '(simple-array double-float (*))))
           (ds (coerce (hlr-scene-ds scene) '(simple-array double-float (*))))
           (count (length triangles))
           (xmin 0d0) (xmax 0d0) (ymin 0d0) (ymax 0d0) (dmin 0d0) (dmax 0d0))
      (declare (double-float xmin xmax ymin ymax dmin dmax) (fixnum count)
               (simple-vector triangles) (type (simple-array double-float (*)) xs ys ds))
      (dotimes (index (length xs))
        (let ((x (aref xs index)) (y (aref ys index)) (d (aref ds index)))
          (when (zerop index) (setq xmin x xmax x ymin y ymax y dmin d dmax d))
          (setq xmin (min xmin x) xmax (max xmax x) ymin (min ymin y) ymax (max ymax y)
                dmin (min dmin d) dmax (max dmax d))))
      (let* ((diagonal (sqrt (+ (expt (- xmax xmin) 2) (expt (- ymax ymin) 2) (expt (- dmax dmin) 2))))
             (depth-tolerance (* 1d-7 (max diagonal 1d-300)))
             ;; Screen-space slack for the box rejections below: they only
             ;; skip work, so any pad at least as wide as the exact tests'
             ;; tolerances keeps the result unchanged.
             (box-pad (* 1d-6 (max diagonal 1d-300)))
             (cells-per-side (max 1 (min 96 (ceiling (sqrt (max count 1))))))
             (cell-width (/ (max (- xmax xmin) 1d-300) cells-per-side))
             (cell-height (/ (max (- ymax ymin) 1d-300) cells-per-side))
             (grid (make-array (list cells-per-side cells-per-side) :initial-element nil))
             ;; Each thread marks the triangles it has gathered in a STAMPS
             ;; array of its own, with its own counter in the car of a box.
             (stamps (make-array count :element-type 'fixnum :initial-element -1))
             (stamp-box (list 0))
             (results (make-hash-table)))
        ;; All of these are doubles by construction (the scene's coordinates
        ;; are); saying so lets the tests below run without boxing.
        (declare (double-float diagonal depth-tolerance box-pad cell-width cell-height)
                 (fixnum cells-per-side) (type (simple-array t (* *)) grid))
        (labels ((cell-x (x)
                   (declare (double-float x))
                   (max 0 (min (1- cells-per-side) (floor (/ (- x xmin) cell-width)))))
                 (cell-y (y)
                   (declare (double-float y))
                   (max 0 (min (1- cells-per-side) (floor (/ (- y ymin) cell-height)))))
                 (nearby-triangles (stamps stamp-box sxmin sxmax symin symax)
                   (declare (double-float sxmin sxmax symin symax)
                            (type (simple-array fixnum (*)) stamps))
                   (let ((stamp (incf (car stamp-box)))
                         (nearby nil))
                     (declare (fixnum stamp))
                     (loop for i from (cell-x sxmin) to (cell-x sxmax)
                           do (loop for j from (cell-y symin) to (cell-y symax)
                                    do (dolist (index (aref grid i j))
                                         (declare (fixnum index))
                                         (unless (= (aref stamps index) stamp)
                                           (setf (aref stamps index) stamp)
                                           (let ((triangle (aref triangles index)))
                                             (declare (type hlr-triangle triangle))
                                             (unless (or (< (hlr-triangle-xmax triangle) sxmin)
                                                         (> (hlr-triangle-xmin triangle) sxmax)
                                                         (< (hlr-triangle-ymax triangle) symin)
                                                         (> (hlr-triangle-ymin triangle) symax))
                                               (push triangle nearby)))))))
                     nearby))
                 (triangles-reaching-line (triangles pa pb)
                   ;; TRIANGLES without those whose three corners all lie to
                   ;; one side of the view line through PA and PB, further
                   ;; off than the box pad.  Such a triangle neither crosses
                   ;; the segment nor covers a point of it, so it yields no
                   ;; split and hides nothing: leaving it out only skips
                   ;; work.  A flat face cut into long slivers puts most of
                   ;; them in the box of every line near it; few reach it.
                   (multiple-value-bind (ax ay) (hlr-project scene pa)
                     (declare (double-float ax ay))
                     (multiple-value-bind (bx by) (hlr-project scene pb)
                       (declare (double-float bx by))
                       (let* ((dx (- bx ax)) (dy (- by ay))
                              (limit (* box-pad (sqrt (+ (* dx dx) (* dy dy))))))
                         (declare (double-float dx dy limit))
                         (remove-if #'(lambda (triangle)
                                        (declare (type hlr-triangle triangle))
                                        (let ((s0 (- (* dx (- (hlr-triangle-y0 triangle) ay))
                                                     (* dy (- (hlr-triangle-x0 triangle) ax))))
                                              (s1 (- (* dx (- (hlr-triangle-y1 triangle) ay))
                                                     (* dy (- (hlr-triangle-x1 triangle) ax))))
                                              (s2 (- (* dx (- (hlr-triangle-y2 triangle) ay))
                                                     (* dy (- (hlr-triangle-x2 triangle) ax)))))
                                          (declare (double-float s0 s1 s2))
                                          (or (and (> s0 limit) (> s1 limit) (> s2 limit))
                                              (and (< s0 (- limit)) (< s1 (- limit)) (< s2 (- limit))))))
                                    triangles)))))
                 (nearby-occluders (sxmin sxmax symin symax)
                   (remove-if #'(lambda (occluder)
                                  (or (< (hlr-occluder-xmax occluder) sxmin)
                                      (> (hlr-occluder-xmin occluder) sxmax)
                                      (< (hlr-occluder-ymax occluder) symin)
                                      (> (hlr-occluder-ymin occluder) symax)))
                              (hlr-scene-occluders scene)))
                 (hidden-point? (point candidate blocking occluders)
                   ;; the mesh test for the faceted occluders, the exact
                   ;; test for the analytic ones
                   (multiple-value-bind (x y d) (hlr-project scene point)
                     ;; hlr-project answers doubles; said so, the tests below
                     ;; run on unboxed floats
                     (declare (double-float x y d box-pad depth-tolerance))
                     (or (some #'(lambda (triangle)
                                   (declare (type hlr-triangle triangle))
                                   ;; Reject on the triangle's screen box before the
                                   ;; barycentric test: BLOCKING spans the whole candidate.
                                   (and (<= (- (hlr-triangle-xmin triangle) box-pad) x (+ (hlr-triangle-xmax triangle) box-pad))
                                        (<= (- (hlr-triangle-ymin triangle) box-pad) y (+ (hlr-triangle-ymax triangle) box-pad))
                                        (hlr-triangle-occludes? triangle)
                                        ;; in front of the point (cheap) before
                                        ;; over it: the same conjunction, so the
                                        ;; same answer, with fewer containment tests
                                        (> (+ (* (hlr-triangle-pa triangle) x)
                                              (* (hlr-triangle-pb triangle) y)
                                              (hlr-triangle-pc triangle))
                                           (+ d depth-tolerance))
                                        (triangle-contains? scene triangle x y 1d-9)))
                               blocking)
                         (some #'(lambda (occluder)
                                   ;; Reject on the occluder's (padded) screen box before
                                   ;; its exact test: a point outside it cannot be hidden by it.
                                   (and (<= (hlr-occluder-xmin occluder) x (hlr-occluder-xmax occluder))
                                        (<= (hlr-occluder-ymin occluder) y (hlr-occluder-ymax occluder))
                                        (if (eq (hlr-occluder-object occluder) (hlr-candidate-object candidate))
                                            (and (not (hlr-candidate-self-visible? candidate))
                                                 (funcall (hlr-occluder-hidden-fn occluder)
                                                          (let ((snap (hlr-candidate-snap candidate)))
                                                            (if snap (funcall snap point) point))))
                                            (funcall (hlr-occluder-hidden-fn occluder) point))))
                               occluders))))
                 (line-pieces (pa pb candidate nearby blocking occluders)
                   ;; (u0 u1 hidden?) along the straight segment PA->PB
                   (multiple-value-bind (ax ay ad) (hlr-project scene pa)
                     (declare (double-float ax ay ad box-pad))
                     (multiple-value-bind (bx by bd) (hlr-project scene pb)
                       (declare (double-float bx by bd) (type (simple-array double-float (*)) xs ys))
                       (let ((splits (list 0d0 1d0))
                             (lxmin (- (min ax bx) box-pad)) (lxmax (+ (max ax bx) box-pad))
                             (lymin (- (min ay by) box-pad)) (lymax (+ (max ay by) box-pad)))
                         (declare (double-float lxmin lxmax lymin lymax))
                         ;; Split parameters: crossings with triangle
                         ;; edges, and piercings of triangle planes.
                         ;; NEARBY spans the whole candidate; a triangle whose
                         ;; screen box misses this segment's yields neither.
                         (dolist (triangle nearby)
                           (declare (type hlr-triangle triangle))
                           (unless (or (< (hlr-triangle-xmax triangle) lxmin)
                                       (> (hlr-triangle-xmin triangle) lxmax)
                                       (< (hlr-triangle-ymax triangle) lymin)
                                       (> (hlr-triangle-ymin triangle) lymax))
                           (let ((ta (hlr-triangle-a triangle)) (tb (hlr-triangle-b triangle)) (tc (hlr-triangle-c triangle)))
                             ;; the edges a-b, b-c, c-a in that order, as the
                             ;; list of conses this walked before: the order of
                             ;; the pushes decides which of two near splits stays
                             (macrolet ((edge-splits (from to)
                                          `(dolist (u (segment-parameter ax ay bx by
                                                                         (aref xs ,from) (aref ys ,from)
                                                                         (aref xs ,to) (aref ys ,to)))
                                             (push u splits))))
                               (edge-splits ta tb)
                               (edge-splits tb tc)
                               (edge-splits tc ta))
                             (let* ((f0 (- ad (+ (* (hlr-triangle-pa triangle) ax) (* (hlr-triangle-pb triangle) ay) (hlr-triangle-pc triangle))))
                                    (f1 (- bd (+ (* (hlr-triangle-pa triangle) bx) (* (hlr-triangle-pb triangle) by) (hlr-triangle-pc triangle)))))
                               (declare (double-float f0 f1))
                               (when (< (* f0 f1) 0)
                                 (let* ((u (/ f0 (- f0 f1)))
                                        (x (+ ax (* u (- bx ax))))
                                        (y (+ ay (* u (- by ay)))))
                                   (declare (double-float u x y))
                                   (when (and (> u 1d-9) (< u (- 1 1d-9))
                                              (triangle-contains? scene triangle x y 1d-9))
                                     (push u splits))))))))
                         (setq splits (sorted-distinct-splits splits))
                         (loop for (u0 u1) on splits
                               when (and u1 (> (- u1 u0) 1d-9))
                                 collect (let ((um (/ (+ u0 u1) 2)))
                                           (list u0 u1
                                                 (hidden-point? (add-vectors pa (scalar*vector um (subtract-vectors pb pa)))
                                                                candidate blocking occluders))))))))
                 (record (object hidden? item curve?)
                   (let ((entry (or (gethash object results)
                                    (setf (gethash object results) (list nil nil nil nil)))))
                     (let ((slot (cond ((and curve? hidden?) 3) (curve? 2) (hidden? 1) (t 0))))
                       (push item (nth slot entry))))))
          ;; Grid.
          (dotimes (index count)
            (let ((triangle (aref triangles index)))
              (loop for i from (cell-x (hlr-triangle-xmin triangle)) to (cell-x (hlr-triangle-xmax triangle))
                    do (loop for j from (cell-y (hlr-triangle-ymin triangle)) to (cell-y (hlr-triangle-ymax triangle))
                             do (push index (aref grid i j))))))
          ;; Classify each candidate: CLASSIFY gathers with the STAMPS given
          ;; and records each piece through EMIT.
          (flet ((classify (candidate stamps stamp-box emit)
            (let* ((points (hlr-candidate-points candidate))
                   (object (hlr-candidate-object candidate))
                   (sxmin nil) (sxmax nil) (symin nil) (symax nil))
              (dolist (point points)
                (multiple-value-bind (x y) (hlr-project scene point)
                  (setq sxmin (if sxmin (min sxmin x) x) sxmax (if sxmax (max sxmax x) x)
                        symin (if symin (min symin y) y) symax (if symax (max symax y) y))))
              ;; BLOCKING: the nearby triangles that can hide anything.  An
              ;; analytic primitive's mesh only supplies split points, so
              ;; testing a point against its triangles can never succeed.
              (let* ((nearby (let ((gathered (nearby-triangles stamps stamp-box sxmin sxmax symin symax)))
                               (if (eq (hlr-candidate-kind candidate) :line)
                                   (triangles-reaching-line gathered (first points) (second points))
                                   gathered)))
                     (blocking (remove-if-not #'hlr-triangle-occludes? nearby))
                     (occluders (nearby-occluders sxmin sxmax symin symax)))
                (ecase (hlr-candidate-kind candidate)
                  (:line
                   (let* ((pa (first points)) (pb (second points))
                          (pieces (merge-pieces (line-pieces pa pb candidate nearby blocking occluders))))
                     (when occluders
                       (refine-transitions pieces
                                           #'(lambda (u)
                                               (hidden-point? (add-vectors pa (scalar*vector u (subtract-vectors pb pa)))
                                                              candidate blocking occluders))))
                     (flet ((point-at (u)
                              (cond ((= u 0d0) pa)
                                    ((= u 1d0) pb)
                                    (t (add-vectors pa (scalar*vector u (subtract-vectors pb pa)))))))
                       (dolist (piece (merge-pieces pieces))
                         (when (> (- (second piece) (first piece)) 1d-9)
                           (funcall emit object (third piece)
                                   (list (point-at (first piece)) (point-at (second piece)))
                                   nil))))))
                  (:bezier
                   ;; Bracket on chords, refine on the curve, emit sub-beziers.
                   (let* ((chords *hidden-line-curve-chords*)
                          (pieces (loop for k from 0 below chords
                                        append (let ((pa (bezier-at points (/ k chords)))
                                                     (pb (bezier-at points (/ (1+ k) chords))))
                                                 (mapcar #'(lambda (piece)
                                                             (list (/ (+ k (first piece)) chords)
                                                                   (/ (+ k (second piece)) chords)
                                                                   (third piece)))
                                                         (line-pieces pa pb candidate nearby blocking occluders))))))
                     (setq pieces (merge-pieces pieces))
                     (refine-transitions pieces
                                         #'(lambda (u)
                                             (hidden-point? (bezier-at points u) candidate blocking occluders)))
                     (dolist (piece (merge-pieces pieces))
                       (let ((sub (bezier-sub points (first piece) (second piece))))
                         (when (and sub (> (- (second piece) (first piece)) 1d-9))
                           (funcall emit object (third piece) sub t)))))))))))
            (let ((candidates (coerce (hlr-scene-candidates scene) 'vector)))
              (if (or (<= *hidden-line-threads* 1) (< (length candidates) 2))
                  (map nil #'(lambda (candidate) (classify candidate stamps stamp-box #'record)) candidates)
                  ;; Each worker classifies with stamps of its own and keeps
                  ;; each candidate's pieces; they are recorded afterwards in
                  ;; candidate order, as the single thread records them.
                  (let ((recorded (make-array (length candidates) :initial-element nil))
                        (worker-stamps (make-array *hidden-line-threads* :initial-element nil)))
                    (hlr-parallel-indices
                     (length candidates)
                     #'(lambda (index worker)
                         (let ((own (or (aref worker-stamps worker)
                                        (setf (aref worker-stamps worker)
                                              (cons (make-array count :element-type 'fixnum :initial-element -1)
                                                    (list 0)))))
                               (calls nil))
                           (classify (aref candidates index) (car own) (cdr own)
                                     #'(lambda (&rest args) (push args calls)))
                           (setf (aref recorded index) (nreverse calls)))))
                    (map nil #'(lambda (calls) (dolist (args calls) (apply #'record args))) recorded))))))
        (list :clipped (mapcar #'(lambda (object)
                                   (let ((entry (or (gethash object results) (list nil nil nil nil))))
                                     (list object
                                           (reverse (first entry))
                                           (reverse (second entry))
                                           (reverse (third entry))
                                           (reverse (fourth entry)))))
                               clipped-objects)
              :pass-through pass-through)))))
