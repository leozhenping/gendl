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
;; occlude.  The result is a set of hidden-line-segments objects, one
;; visible and (for :dashed) one hidden bundle per source object,
;; which the view draws through its ordinary object-caches -- so the
;; SVG, PDF and DXF lenses all get hidden-line output from the same
;; view-object with no changes of their own.
;;
;; Everything is computed in view space: the 2D point is the view's
;; own projection (project-to-plane at scale 1) and the depth is the
;; distance toward the eye along the projection-vector, which in Gendl
;; points from the model toward the camera.
;;

(defparameter *hidden-line-sections* 36
  "Integer. Facets around a full circle when the hidden-line remover meshes a
cylinder, cone, sphere or torus.  Independent of the primitives' own
number-of-sections, which only shape the wireframe.")

(defparameter *hidden-line-crease-angle* (* 30 (/ pi 180))
  "Angle in radians. Edges between two faces meeting at more than this angle
are drawn as creases by the hidden-line remover.  Objects carrying their own
crease-angle (the ifs-output-mixin family) use that instead, with X3D's
sense: edges sharper than the crease angle are creases.")

(defparameter *hidden-line-curve-chords* 12
  "Integer. Chords per cubic bezier segment when a curve-only object (arc,
circle, bezier-curve, filleted polyline) is clipped by the hidden-line remover.")

(defparameter *hidden-line-dash-pattern* (list 4 2)
  "List of two numbers. Dash pattern (dash, gap) given to the hidden edges when
a view's hidden-lines is :dashed.")


;;
;; The GDL side: the remover and its segment bundles.
;;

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

   ;; Each spec is (source segments hidden?).  Hidden bundles only
   ;; exist in :dashed mode.
   (bundle-specs (let (specs)
                   (dolist (entry (getf (the results) :clipped) (nreverse specs))
                     (destructuring-bind (source visible hidden) entry
                       (push (list source visible nil) specs)
                       (when (eql (the mode) :dashed)
                         (push (list source hidden t) specs))))))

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
             :hidden? (third (nth (the-child index) (the bundle-specs))))))


(define-object hidden-line-segments (base-object)

  :documentation
  (:description "A bundle of straight 3D segments standing in for one source
object in a hidden-line view: its visible edges, or (hidden? t) its hidden
ones, drawn dashed.  Carries the source's display-controls, and the source's
own wireframe vertices in its vertex array so the view scales exactly as it
would for the wireframe."
   :author "Genworks International")

  :input-slots
  (source
   ("List of lists of two 3D points." segments nil)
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
            (coerce (let ((array (the source %vertex-array%)))
                      (or array (the source %corners%)))
                    'list)))

   (%line-vertex-indices%
    (let ((count -1))
      (mapcar #'(lambda (segment)
                  (declare (ignore segment))
                  (list (incf count) (incf count)))
              (the segments))))

   (%curve-vertex-indices% nil)
   (%corners% nil)
   (fill-color-decimal nil)))


;;
;; Meshing: polygons per primitive type.  Each polygon is a list of
;; 3D global points; orientation need not be consistent, the remover
;; orients the triangles itself.
;;

(defun hidden-line-polygons (object)
  "List of polygons (lists of 3D points) meshing OBJECT's faces, or nil for an
object with no faces."
  (cond ((not (typep object 'gdl::gdl-basis)) nil)
        ((typep object 'box) (box-polygons object))
        ((typep object 'cylinder) (cylinder-polygons object))
        ((typep object 'sphere) (sphere-polygons object))
        ((typep object 'torus) (torus-polygons object))
        ((typep object 'ifs-output-mixin) (the-object object polygons-for-ifs))
        ((brep-object? object) (brep-polygons object))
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
  ;; (string '#:brep) so the name folds the way the running image does
  ;; (lower case in modern-mode Allegro).
  (let ((brep (find-symbol (string '#:brep) :surf)))
    (and brep (gdl::gdl-object-symbol? brep) (typep object brep))))

(defun brep-polygons (brep)
  "The brep's display tessellation as triangles, from its ifs-array and
ifs-indices (present on every surf:brep)."
  (let ((array (the-object brep ifs-array)))
    (mapcar #'(lambda (indices) (mapcar #'(lambda (index) (aref array index)) indices))
            (the-object brep ifs-indices))))


;;
;; Wire candidates for objects without faces.
;;

(defun bezier-chords (control-points count)
  "COUNT chords along the cubic bezier through CONTROL-POINTS, as segments."
  (destructuring-bind (p0 p1 p2 p3) control-points
    (flet ((at (u)
             (let* ((v (- 1 u))
                    (a (* v v v)) (b (* 3 v v u)) (c (* 3 v u u)) (d (* u u u)))
               (make-point (+ (* a (get-x p0)) (* b (get-x p1)) (* c (get-x p2)) (* d (get-x p3)))
                           (+ (* a (get-y p0)) (* b (get-y p1)) (* c (get-y p2)) (* d (get-y p3)))
                           (+ (* a (get-z p0)) (* b (get-z p1)) (* c (get-z p2)) (* d (get-z p3)))))))
      (let ((points (loop for k from 0 to count collect (at (/ k count)))))
        (mapcar #'list points (rest points))))))

(defun wire-segments (object)
  "OBJECT's wireframe lines plus its curves flattened to chords, as segments."
  (when (typep object 'gdl::gdl-basis)
    (append (mapcar #'(lambda (line) (list (first line) (second line)))
                    (the-object object %lines-to-draw%))
            (loop for curve in (the-object object %curves-to-draw%)
                  append (bezier-chords curve *hidden-line-curve-chords*)))))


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
                           (t #'get-y))))
             (labels ((area2 (a b c)
                        (- (* (- (funcall u b) (funcall u a)) (- (funcall v c) (funcall v a)))
                           (* (- (funcall u c) (funcall u a)) (- (funcall v b) (funcall v a)))))
                      (inside? (p a b c sign)
                        (and (>= (* sign (area2 a b p)) 0)
                             (>= (* sign (area2 b c p)) 0)
                             (>= (* sign (area2 c a p)) 0))))
               (let* ((ring (copy-list points))
                      (sign (let ((total 0d0))
                              (loop for (a b) on ring
                                    do (incf total (- (* (funcall u a) (funcall v (or b (first ring))))
                                                      (* (funcall u (or b (first ring))) (funcall v a)))))
                              (if (minusp total) -1 1)))
                      triangles)
                 (loop while (> (length ring) 3)
                       do (let ((ear (loop for i from 0 below (length ring)
                                           for a = (nth (mod (1- i) (length ring)) ring)
                                           for b = (nth i ring)
                                           for c = (nth (mod (1+ i) (length ring)) ring)
                                           when (and (> (* sign (area2 a b c)) 0)
                                                     (notany #'(lambda (p)
                                                                 (and (not (eq p a)) (not (eq p b)) (not (eq p c))
                                                                      (inside? p a b c sign)))
                                                             ring))
                                             return i)))
                            (if ear
                                (let ((a (nth (mod (1- ear) (length ring)) ring))
                                      (b (nth ear ring))
                                      (c (nth (mod (1+ ear) (length ring)) ring)))
                                  (push (list a b c) triangles)
                                  (setq ring (remove b ring :count 1)))
                                ;; No ear: degenerate ring, fan the rest.
                                (progn
                                  (loop for (b c) on (rest ring)
                                        when c do (push (list (first ring) b c) triangles))
                                  (setq ring nil)))))
                 (when (= (length ring) 3) (push ring triangles))
                 triangles)))))))


;;
;; The scene: projected vertices, triangles with their view-space
;; planes, and the candidate segments.
;;

(defstruct (hlr-scene (:constructor %make-hlr-scene))
  (vertex-ids (make-hash-table :test #'equal))          ; quantized coordinates -> id
  (points (make-array 0 :adjustable t :fill-pointer t))   ; 3D points
  (xs (make-array 0 :adjustable t :fill-pointer t))       ; view x
  (ys (make-array 0 :adjustable t :fill-pointer t))       ; view y
  (ds (make-array 0 :adjustable t :fill-pointer t))       ; depth toward the eye
  (triangles (make-array 0 :adjustable t :fill-pointer t)) ; hlr-triangle structs
  (candidates nil)                                          ; (a b object) index pairs
  projection-vector view-transform snap-to)

(defstruct hlr-triangle
  a b c            ; vertex ids
  xmin xmax ymin ymax
  pa pb pc)        ; depth plane: d = pa x + pb y + pc

(defparameter *hidden-line-vertex-quantum* 1d-9
  "Number. Points closer than this (per coordinate) are one mesh vertex to the
hidden-line remover, so a seam or a pole computed twice with floating-point
noise between the copies still closes up instead of reading as a boundary.")

(defun hlr-vertex-key (point)
  (let ((quantum *hidden-line-vertex-quantum*))
    (list (round (get-x point) quantum)
          (round (get-y point) quantum)
          (round (get-z point) quantum))))

(defun hlr-vertex-id (scene point)
  "Index of POINT in SCENE, projecting it on first sight."
  (let ((key (hlr-vertex-key point)))
    (or (gethash key (hlr-scene-vertex-ids scene))
        (let* ((projected (project-to-plane point 1 (hlr-scene-projection-vector scene)
                                            (hlr-scene-view-transform scene)
                                            :snap-to (hlr-scene-snap-to scene)))
               (id (vector-push-extend point (hlr-scene-points scene))))
          (vector-push-extend (to-double-float (get-x projected)) (hlr-scene-xs scene))
          (vector-push-extend (to-double-float (get-y projected)) (hlr-scene-ys scene))
          (vector-push-extend (to-double-float (dot-vectors point (hlr-scene-projection-vector scene)))
                              (hlr-scene-ds scene))
          (setf (gethash key (hlr-scene-vertex-ids scene)) id)))))

(defun edge-key (a b) (if (< a b) (cons a b) (cons b a)))

(defun hlr-add-mesh (scene object polygons crease-angle)
  "Triangulate POLYGONS into SCENE as occluders and push OBJECT's crease,
silhouette and boundary edges onto the candidates."
  (let* ((triangles (let (result)
                      (dolist (polygon polygons (nreverse result))
                        (dolist (triangle (triangulate-polygon polygon))
                          (let ((ids (map 'vector #'(lambda (point) (hlr-vertex-id scene point)) triangle)))
                            (unless (or (= (aref ids 0) (aref ids 1))
                                        (= (aref ids 1) (aref ids 2))
                                        (= (aref ids 0) (aref ids 2)))
                              (push ids result)))))))
         (triangles (coerce triangles 'vector))
         (count (length triangles))
         (normals (make-array count))
         (facing (make-array count))
         (edge-map (make-hash-table :test #'equal))
         (points (hlr-scene-points scene))
         (view (hlr-scene-projection-vector scene)))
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
      ;; Normals, facing, and the scene triangles.
      (dotimes (index count)
        (let ((normal (unitize-vector (normal-of (aref triangles index)))))
          (setf (aref normals index) normal
                (aref facing index) (> (dot-vectors normal view) 1d-9)))
        (hlr-push-triangle scene (aref triangles index)))
      ;; Candidate edges.
      (let ((cos-crease (cos crease-angle)))
        (maphash #'(lambda (key sharers)
                     (let ((candidate?
                             (case (length sharers)
                               (1 t)
                               (2 (let ((i (first sharers)) (j (second sharers)))
                                    (or (not (eq (aref facing i) (aref facing j)))
                                        (< (dot-vectors (aref normals i) (aref normals j))
                                           (- cos-crease 1d-9)))))
                               (t t))))
                       (when candidate?
                         (push (list (car key) (cdr key) object) (hlr-scene-candidates scene)))))
                 edge-map)))))

(defun hlr-push-triangle (scene ids)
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
        (vector-push-extend (make-hlr-triangle :a a :b b :c c
                                               :xmin (min x0 x1 x2) :xmax (max x0 x1 x2)
                                               :ymin (min y0 y1 y2) :ymax (max y0 y1 y2)
                                               :pa pa :pb pb :pc pc)
                            (hlr-scene-triangles scene))))))

(defun hlr-add-wire (scene object segments)
  (dolist (segment segments)
    (let ((a (hlr-vertex-id scene (first segment)))
          (b (hlr-vertex-id scene (second segment))))
      (unless (= a b)
        (push (list a b object) (hlr-scene-candidates scene))))))


;;
;; Classification.
;;

(defun segment-parameter (ax ay bx by ux uy vx vy)
  "Parameter t along A->B where it crosses U->V strictly inside both, or nil.
For a collinear overlap, the parameters of U and V that fall inside A->B."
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

(defun triangle-contains? (scene triangle x y tolerance)
  (let* ((xs (hlr-scene-xs scene)) (ys (hlr-scene-ys scene))
         (a (hlr-triangle-a triangle)) (b (hlr-triangle-b triangle)) (c (hlr-triangle-c triangle))
         (x0 (aref xs a)) (y0 (aref ys a))
         (x1 (aref xs b)) (y1 (aref ys b))
         (x2 (aref xs c)) (y2 (aref ys c))
         (area (- (* (- x1 x0) (- y2 y0)) (* (- x2 x0) (- y1 y0))))
         (sign (if (minusp area) -1 1))
         (e0 (* sign (- (* (- x1 x0) (- y y0)) (* (- x x0) (- y1 y0)))))
         (e1 (* sign (- (* (- x2 x1) (- y y1)) (* (- x x1) (- y2 y1)))))
         (e2 (* sign (- (* (- x0 x2) (- y y2)) (* (- x x2) (- y0 y2)))))
         (limit (- (* tolerance (abs area)))))
    (and (>= e0 limit) (>= e1 limit) (>= e2 limit))))

(defun compute-hidden-lines (objects projection-vector view-transform snap-to &key immune-objects)
  "Plist (:clipped ((object visible-segments hidden-segments) ...) :pass-through (object ...)).
Segments are lists of two 3D points."
  (let ((scene (%make-hlr-scene :projection-vector projection-vector
                                :view-transform view-transform
                                :snap-to snap-to))
        pass-through clipped-objects)
    ;; Feed the scene.
    (dolist (object objects)
      (cond ((or (not (typep object 'gdl::gdl-basis))
                 (member object immune-objects))
             (push object pass-through))
            (t (let ((polygons (hidden-line-polygons object)))
                 (if polygons
                     (progn (hlr-add-mesh scene object polygons (object-crease-angle object))
                            (push object clipped-objects))
                     (let ((segments (wire-segments object)))
                       (if segments
                           (progn (hlr-add-wire scene object segments)
                                  (push object clipped-objects))
                           (push object pass-through))))))))
    (setq pass-through (nreverse pass-through)
          clipped-objects (nreverse clipped-objects))
    ;; Grid the occluders.
    (let* ((triangles (hlr-scene-triangles scene))
           (xs (hlr-scene-xs scene)) (ys (hlr-scene-ys scene)) (ds (hlr-scene-ds scene))
           (points (hlr-scene-points scene))
           (count (length triangles))
           (xmin 0d0) (xmax 0d0) (ymin 0d0) (ymax 0d0) (dmin 0d0) (dmax 0d0))
      (dotimes (index (length xs))
        (let ((x (aref xs index)) (y (aref ys index)) (d (aref ds index)))
          (when (zerop index) (setq xmin x xmax x ymin y ymax y dmin d dmax d))
          (setq xmin (min xmin x) xmax (max xmax x) ymin (min ymin y) ymax (max ymax y)
                dmin (min dmin d) dmax (max dmax d))))
      (let* ((diagonal (sqrt (+ (expt (- xmax xmin) 2) (expt (- ymax ymin) 2) (expt (- dmax dmin) 2))))
             (depth-tolerance (* 1d-7 (max diagonal 1d-300)))
             (cells-per-side (max 1 (min 96 (ceiling (sqrt (max count 1))))))
             (cell-width (/ (max (- xmax xmin) 1d-300) cells-per-side))
             (cell-height (/ (max (- ymax ymin) 1d-300) cells-per-side))
             (grid (make-array (list cells-per-side cells-per-side) :initial-element nil))
             (stamps (make-array count :element-type 'fixnum :initial-element -1))
             (results (make-hash-table)))
        (flet ((cell-x (x) (max 0 (min (1- cells-per-side) (floor (/ (- x xmin) cell-width)))))
               (cell-y (y) (max 0 (min (1- cells-per-side) (floor (/ (- y ymin) cell-height))))))
          (dotimes (index count)
            (let ((triangle (aref triangles index)))
              (loop for i from (cell-x (hlr-triangle-xmin triangle)) to (cell-x (hlr-triangle-xmax triangle))
                    do (loop for j from (cell-y (hlr-triangle-ymin triangle)) to (cell-y (hlr-triangle-ymax triangle))
                             do (push index (aref grid i j))))))
          ;; Classify each candidate.
          (let ((stamp 0))
            (dolist (candidate (hlr-scene-candidates scene))
              (destructuring-bind (a b object) candidate
                (incf stamp)
                (let* ((ax (aref xs a)) (ay (aref ys a)) (ad (aref ds a))
                       (bx (aref xs b)) (by (aref ys b)) (bd (aref ds b))
                       (sxmin (min ax bx)) (sxmax (max ax bx))
                       (symin (min ay by)) (symax (max ay by))
                       (nearby nil)
                       (splits (list 0d0 1d0)))
                  ;; Occluders whose box overlaps the segment's box.
                  (loop for i from (cell-x sxmin) to (cell-x sxmax)
                        do (loop for j from (cell-y symin) to (cell-y symax)
                                 do (dolist (index (aref grid i j))
                                      (unless (= (aref stamps index) stamp)
                                        (setf (aref stamps index) stamp)
                                        (let ((triangle (aref triangles index)))
                                          (unless (or (< (hlr-triangle-xmax triangle) sxmin)
                                                      (> (hlr-triangle-xmin triangle) sxmax)
                                                      (< (hlr-triangle-ymax triangle) symin)
                                                      (> (hlr-triangle-ymin triangle) symax))
                                            (push triangle nearby)))))))
                  ;; Split parameters: crossings with triangle edges, and
                  ;; piercings of triangle planes.
                  (dolist (triangle nearby)
                    (let ((ta (hlr-triangle-a triangle)) (tb (hlr-triangle-b triangle)) (tc (hlr-triangle-c triangle)))
                      (dolist (edge (list (cons ta tb) (cons tb tc) (cons tc ta)))
                        (dolist (u (segment-parameter ax ay bx by
                                                      (aref xs (car edge)) (aref ys (car edge))
                                                      (aref xs (cdr edge)) (aref ys (cdr edge))))
                          (push u splits)))
                      (let* ((f0 (- ad (+ (* (hlr-triangle-pa triangle) ax) (* (hlr-triangle-pb triangle) ay) (hlr-triangle-pc triangle))))
                             (f1 (- bd (+ (* (hlr-triangle-pa triangle) bx) (* (hlr-triangle-pb triangle) by) (hlr-triangle-pc triangle)))))
                        (when (< (* f0 f1) 0)
                          (let* ((u (/ f0 (- f0 f1)))
                                 (x (+ ax (* u (- bx ax))))
                                 (y (+ ay (* u (- by ay)))))
                            (when (and (> u 1d-9) (< u (- 1 1d-9))
                                       (triangle-contains? scene triangle x y 1d-9))
                              (push u splits)))))))
                  (setq splits (sort (remove-duplicates splits :test #'(lambda (u v) (< (abs (- u v)) 1d-9))) #'<))
                  ;; Visibility of each piece by its midpoint.
                  (let ((pieces (loop for (u0 u1) on splits
                                      when (and u1 (> (- u1 u0) 1d-9))
                                        collect (let* ((um (/ (+ u0 u1) 2))
                                                       (mx (+ ax (* um (- bx ax))))
                                                       (my (+ ay (* um (- by ay))))
                                                       (md (+ ad (* um (- bd ad))))
                                                       (hidden?
                                                         (some #'(lambda (triangle)
                                                                   (and (triangle-contains? scene triangle mx my 1d-9)
                                                                        (> (+ (* (hlr-triangle-pa triangle) mx)
                                                                              (* (hlr-triangle-pb triangle) my)
                                                                              (hlr-triangle-pc triangle))
                                                                           (+ md depth-tolerance))))
                                                               nearby)))
                                                  (list u0 u1 hidden?)))))
                    ;; Merge runs and lift back to 3D.
                    (let ((pa (aref points a)) (pb (aref points b))
                          visible hidden)
                      (flet ((point-at (u)
                               (if (= u 0d0) pa
                                   (if (= u 1d0) pb
                                       (add-vectors pa (scalar*vector u (subtract-vectors pb pa)))))))
                        (loop with run-start = nil with run-hidden? = nil with run-end = nil
                              for piece in pieces
                              do (destructuring-bind (u0 u1 hidden?) piece
                                   (cond ((null run-start) (setq run-start u0 run-end u1 run-hidden? hidden?))
                                         ((eq hidden? run-hidden?) (setq run-end u1))
                                         (t (if run-hidden?
                                                (push (list (point-at run-start) (point-at run-end)) hidden)
                                                (push (list (point-at run-start) (point-at run-end)) visible))
                                            (setq run-start u0 run-end u1 run-hidden? hidden?))))
                              finally (when run-start
                                        (if run-hidden?
                                            (push (list (point-at run-start) (point-at run-end)) hidden)
                                            (push (list (point-at run-start) (point-at run-end)) visible)))))
                      (let ((entry (or (gethash object results)
                                       (setf (gethash object results) (list nil nil)))))
                        (setf (first entry) (nconc (nreverse visible) (first entry))
                              (second entry) (nconc (nreverse hidden) (second entry)))))))))))
        (list :clipped (mapcar #'(lambda (object)
                                   (let ((entry (gethash object results)))
                                     (list object (first entry) (second entry))))
                               clipped-objects)
              :pass-through pass-through)))))
