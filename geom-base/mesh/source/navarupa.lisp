;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :navarupa)

;;; Navarupa (Navarūpa): the nine closed parametric faceted triangle-mesh forms
;;; (`mesh-solid' subclasses, not exact NURBS/B-rep solids) for world-building,
;;; furniture, architecture, WebXR scenes, STL/OpenUSD output, and Manifold CSG.

(defparameter *navarupa-shapes*
  '(wedge pyramid hemisphere half-cylinder quarter-cylinder
    capsule tube arch rounded-box)
  "List of Symbols. The nine closed parametric `mesh-solid` shapes of the Navarupa set.")

(defun %shape-pt (x y z)
  (make-point (float x 1d0) (float y 1d0) (float z 1d0)))

(defun %push-quad (tris a b c d)
  "Push quad A-B-C-D (CCW seen from outside) as two triangles onto TRIS."
  (vector-push-extend (list a b c) tris)
  (vector-push-extend (list a c d) tris))

(defun %finalize-shape-mesh (pts-list tris-list)
  (list (coerce pts-list 'simple-vector)
        (coerce tris-list 'simple-vector)))

(defun %transform-shape-vertices (object local-vertices)
  (let* ((n (length local-vertices))
         (out (make-array n)))
    (dotimes (i n out)
      (let ((p (aref local-vertices i)))
        (setf (aref out i) (the-object object (local-to-global p)))))))

;;; ---------------------------------------------------------------------------
;;; 1. Wedge (Right-Triangular Prism)
;;; ---------------------------------------------------------------------------

(defun %build-wedge-mesh (width length height)
  (let* ((hx (* 0.5d0 (float width 1d0)))
         (hy (* 0.5d0 (float length 1d0)))
         (hz (* 0.5d0 (float height 1d0)))
         (pts (list (%shape-pt (- hx) (- hy) (- hz))
                    (%shape-pt (+ hx) (- hy) (- hz))
                    (%shape-pt (+ hx) (+ hy) (- hz))
                    (%shape-pt (- hx) (+ hy) (- hz))
                    (%shape-pt (- hx) (- hy) (+ hz))
                    (%shape-pt (+ hx) (- hy) (+ hz))))
         (tris (list '(0 3 2) '(0 2 1)
                     '(0 1 5) '(0 5 4)
                     '(4 5 2) '(4 2 3)
                     '(0 4 3)
                     '(1 2 5))))
    (%finalize-shape-mesh pts tris)))

(define-object wedge (mesh-solid)
  :documentation (:description "Faceted Triangle Mesh Solid (not an exact NURBS/B-rep solid). Closed right-triangular prism centered at origin, with full `:height` at the rear (`-y`) sloping linearly to the front bottom edge (`+y`, `-height/2`), suitable for real-time/WebXR scenes, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Extent along X." width 10)
   ("Number. Extent along Y." length 10)
   ("Number. Extent along Z." height 10))
  :computed-slots
  ((%mesh% (%build-wedge-mesh (the width) (the length) (the height)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 2. Pyramid (Rectangular Base)
;;; ---------------------------------------------------------------------------

(defun %build-pyramid-mesh (width length height)
  (let* ((hx (* 0.5d0 (float width 1d0)))
         (hy (* 0.5d0 (float length 1d0)))
         (hz (* 0.5d0 (float height 1d0)))
         (pts (list (%shape-pt (- hx) (- hy) (- hz))
                    (%shape-pt (+ hx) (- hy) (- hz))
                    (%shape-pt (+ hx) (+ hy) (- hz))
                    (%shape-pt (- hx) (+ hy) (- hz))
                    (%shape-pt 0d0 0d0 (+ hz))))
         (tris (list '(0 3 2) '(0 2 1)
                     '(0 1 4) '(1 2 4) '(2 3 4) '(3 0 4))))
    (%finalize-shape-mesh pts tris)))

(define-object pyramid (mesh-solid)
  :documentation (:description "Faceted Triangle Mesh Solid (not an exact NURBS/B-rep solid). Closed rectangular-base pyramid centered at origin from `z = -height/2` to its apex at `(0, 0, +height/2)`, suitable for real-time/WebXR scenes, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Base extent along X." width 10)
   ("Number. Base extent along Y." length 10)
   ("Number. Total height along Z." height 10))
  :computed-slots
  ((%mesh% (%build-pyramid-mesh (the width) (the length) (the height)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 3. Hemisphere
;;; ---------------------------------------------------------------------------

(defun %build-hemisphere-mesh (radius u-segments v-segments)
  (let* ((r (max 1d-4 (float radius 1d0)))
         (nu (max 3 (truncate u-segments)))
         (nv (max 2 (truncate v-segments)))
         (pts (make-array (+ 2 (* nu nv)) :adjustable t :fill-pointer 0))
         (tris (make-array (* nu (* 2 nv)) :adjustable t :fill-pointer 0)))
    (vector-push-extend (%shape-pt 0d0 0d0 0d0) pts)
    (loop for j from 0 below nv
          for phi = (/ (* j (* 0.5d0 pi)) nv)
          for rr = (* r (cos phi))
          for zz = (* r (sin phi))
          do (loop for i from 0 below nu
                   for theta = (/ (* i (* 2d0 pi)) nu)
                   do (vector-push-extend
                       (%shape-pt (* rr (cos theta)) (* rr (sin theta)) zz)
                       pts)))
    (let ((pole (vector-push-extend (%shape-pt 0d0 0d0 r) pts)))
      (dotimes (i nu)
        (let ((ni (mod (1+ i) nu)))
          (vector-push-extend (list 0 (+ 1 ni) (+ 1 i)) tris)))
      (loop for j from 0 below (- nv 1)
            for r0 = (+ 1 (* j nu))
            for r1 = (+ 1 (* (1+ j) nu))
            do (dotimes (i nu)
                 (let ((ni (mod (1+ i) nu)))
                   (%push-quad tris (+ r0 i) (+ r0 ni) (+ r1 ni) (+ r1 i)))))
      (let ((top-ring (+ 1 (* (- nv 1) nu))))
        (dotimes (i nu)
          (let ((ni (mod (1+ i) nu)))
            (vector-push-extend (list (+ top-ring i) (+ top-ring ni) pole) tris)))))
    (%finalize-shape-mesh pts tris)))

(define-object hemisphere (mesh-solid)
  :documentation (:description "Faceted Triangle Mesh Solid (not an exact NURBS/B-rep solid). Closed upper hemisphere resting on a flat disk at `z = 0` and rising to `z = +radius`, suitable for real-time/WebXR scenes, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Hemisphere radius." radius 5)
   ("Integer. Azimuthal segments around Z." u-segments 24)
   ("Integer. Latitudinal bands from equator to pole." v-segments 12))
  :computed-slots
  ((%mesh% (%build-hemisphere-mesh (the radius) (the u-segments) (the v-segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 4. Half-Cylinder & 5. Quarter-Cylinder
;;; ---------------------------------------------------------------------------

(defun %build-half-cylinder-mesh (radius height segments)
  (let* ((r (max 1d-4 (float radius 1d0)))
         (hz (* 0.5d0 (max 1d-4 (float height 1d0))))
         (n (max 2 (truncate segments)))
         (pts (make-array (+ 4 (* 2 (1+ n))) :adjustable t :fill-pointer 0))
         (tris (make-array (+ 4 (* 4 n)) :adjustable t :fill-pointer 0))
         (bot-mid 0)
         (top-mid 1)
         (bot0 2)
         (top0 (+ 2 (1+ n))))
    (vector-push-extend (%shape-pt 0d0 0d0 (- hz)) pts)
    (vector-push-extend (%shape-pt 0d0 0d0 (+ hz)) pts)
    (dotimes (k (1+ n))
      (let ((theta (/ (* k pi) n)))
        (vector-push-extend (%shape-pt (* r (cos theta)) (* r (sin theta)) (- hz)) pts)))
    (dotimes (k (1+ n))
      (let ((theta (/ (* k pi) n)))
        (vector-push-extend (%shape-pt (* r (cos theta)) (* r (sin theta)) (+ hz)) pts)))
    (dotimes (k n)
      (vector-push-extend (list bot-mid (+ bot0 (1+ k)) (+ bot0 k)) tris)
      (vector-push-extend (list top-mid (+ top0 k) (+ top0 (1+ k))) tris)
      (%push-quad tris (+ bot0 k) (+ bot0 (1+ k)) (+ top0 (1+ k)) (+ top0 k)))
    (%push-quad tris (+ bot0 n) bot-mid top-mid (+ top0 n))
    (%push-quad tris bot-mid (+ bot0 0) (+ top0 0) top-mid)
    (%finalize-shape-mesh pts tris)))

(define-object half-cylinder (mesh-solid)
  :documentation (:description "Faceted Triangle Mesh Solid (not an exact NURBS/B-rep solid). Closed semicircular half-cylinder centered along Z (`z in [-height/2, +height/2]`) occupying the `y >= 0` half-space with a flat face on `y = 0`, suitable for real-time/WebXR scenes, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Cylinder radius." radius 5)
   ("Number. Cylinder height along Z." height 10)
   ("Integer. Curved-arc facets across 180 degrees." segments 24))
  :computed-slots
  ((%mesh% (%build-half-cylinder-mesh (the radius) (the height) (the segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

(defun %build-quarter-cylinder-mesh (radius height segments)
  (let* ((r (max 1d-4 (float radius 1d0)))
         (hz (* 0.5d0 (max 1d-4 (float height 1d0))))
         (n (max 2 (truncate segments)))
         (pts (make-array (+ 2 (* 2 (1+ n))) :adjustable t :fill-pointer 0))
         (tris (make-array (+ 4 (* 4 n)) :adjustable t :fill-pointer 0))
         (bot-origin 0)
         (top-origin 1)
         (bot0 2)
         (top0 (+ 2 (1+ n))))
    (vector-push-extend (%shape-pt 0d0 0d0 (- hz)) pts)
    (vector-push-extend (%shape-pt 0d0 0d0 (+ hz)) pts)
    (dotimes (k (1+ n))
      (let ((theta (/ (* k (* 0.5d0 pi)) n)))
        (vector-push-extend (%shape-pt (* r (cos theta)) (* r (sin theta)) (- hz)) pts)))
    (dotimes (k (1+ n))
      (let ((theta (/ (* k (* 0.5d0 pi)) n)))
        (vector-push-extend (%shape-pt (* r (cos theta)) (* r (sin theta)) (+ hz)) pts)))
    (dotimes (k n)
      (vector-push-extend (list bot-origin (+ bot0 (1+ k)) (+ bot0 k)) tris)
      (vector-push-extend (list top-origin (+ top0 k) (+ top0 (1+ k))) tris)
      (%push-quad tris (+ bot0 k) (+ bot0 (1+ k)) (+ top0 (1+ k)) (+ top0 k)))
    (%push-quad tris bot-origin (+ bot0 0) (+ top0 0) top-origin)
    (%push-quad tris (+ bot0 n) bot-origin top-origin (+ top0 n))
    (%finalize-shape-mesh pts tris)))

(define-object quarter-cylinder (mesh-solid)
  :documentation (:description "Faceted Triangle Mesh Solid (not an exact NURBS/B-rep solid). Closed 90-degree quarter-cylinder wedge centered along Z (`z in [-height/2, +height/2]`) occupying the `x >= 0, y >= 0` quadrant, suitable for real-time/WebXR scenes, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Cylinder radius." radius 5)
   ("Number. Cylinder height along Z." height 10)
   ("Integer. Curved-arc facets across 90 degrees." segments 16))
  :computed-slots
  ((%mesh% (%build-quarter-cylinder-mesh (the radius) (the height) (the segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 6. Capsule
;;; ---------------------------------------------------------------------------

(defun %build-capsule-mesh (radius height u-segments v-segments)
  (let* ((r (max 1d-4 (float radius 1d0)))
         (h (max (* 2d0 r) (float height 1d0)))
         (half-cyl (max 0d0 (- (* 0.5d0 h) r)))
         (split-eq? (> half-cyl 1d-6))
         (nu (max 3 (truncate u-segments)))
         (nv (max 2 (truncate v-segments)))
         (rings nil)
         (pts (make-array (+ 2 (* nu (+ (* 2 nv) 2))) :adjustable t :fill-pointer 0))
         (tris (make-array (* 4 nu (+ nv 1)) :adjustable t :fill-pointer 0)))
    (loop for j from 1 below nv
          for phi = (+ (* -0.5d0 pi) (/ (* j (* 0.5d0 pi)) nv))
          do (push (cons (- (* r (sin phi)) half-cyl) (* r (cos phi))) rings))
    (push (cons (- half-cyl) r) rings)
    (when split-eq?
      (push (cons (+ half-cyl) r) rings))
    (loop for j from 1 below nv
          for phi = (/ (* j (* 0.5d0 pi)) nv)
          do (push (cons (+ (* r (sin phi)) half-cyl) (* r (cos phi))) rings))
    (setq rings (nreverse rings))
    (let ((south (vector-push-extend (%shape-pt 0d0 0d0 (- (+ half-cyl r))) pts))
          (ring-starts nil))
      (dolist (spec rings)
        (let ((zz (car spec))
              (rr (cdr spec))
              (start (length pts)))
          (push start ring-starts)
          (dotimes (i nu)
            (let ((theta (/ (* i (* 2d0 pi)) nu)))
              (vector-push-extend (%shape-pt (* rr (cos theta)) (* rr (sin theta)) zz) pts)))))
      (setq ring-starts (nreverse ring-starts))
      (let ((north (vector-push-extend (%shape-pt 0d0 0d0 (+ half-cyl r)) pts)))
        (let ((r0 (first ring-starts)))
          (dotimes (i nu)
            (let ((ni (mod (1+ i) nu)))
              (vector-push-extend (list south (+ r0 ni) (+ r0 i)) tris))))
        (loop for (r0 r1) on ring-starts
              while r1
              do (dotimes (i nu)
                   (let ((ni (mod (1+ i) nu)))
                     (%push-quad tris (+ r0 i) (+ r0 ni) (+ r1 ni) (+ r1 i)))))
        (let ((rl (car (last ring-starts))))
          (dotimes (i nu)
            (let ((ni (mod (1+ i) nu)))
              (vector-push-extend (list (+ rl i) (+ rl ni) north) tris))))))
    (%finalize-shape-mesh pts tris)))

(define-object capsule (mesh-solid)
  :documentation (:description "Faceted Triangle Mesh Solid (not an exact NURBS/B-rep solid). Closed pill/capsule solid centered at origin along Z with total end-to-end `:height` (`>= 2 * radius`) and spherical end caps of `:radius`, suitable for real-time/WebXR scenes, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Cap and cylinder radius." radius 5)
   ("Number. Total height along Z including hemispherical caps." height 20)
   ("Integer. Segments around Z." u-segments 24)
   ("Integer. Latitudinal bands per hemisphere." v-segments 12))
  :computed-slots
  ((%mesh% (%build-capsule-mesh (the radius) (the height) (the u-segments) (the v-segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 7. Tube (Hollow Annular Cylinder)
;;; ---------------------------------------------------------------------------

(defun %build-tube-mesh (outer-radius inner-radius height segments)
  (let* ((ro (max 2d-4 (float outer-radius 1d0)))
         (ri (min (max 1d-4 (float inner-radius 1d0)) (- ro 1d-4)))
         (hz (* 0.5d0 (max 1d-4 (float height 1d0))))
         (n (max 3 (truncate segments)))
         (pts (make-array (* 4 n) :adjustable t :fill-pointer 0))
         (tris (make-array (* 8 n) :adjustable t :fill-pointer 0))
         (ob 0)
         (ot n)
         (ib (* 2 n))
         (it (* 3 n)))
    (dotimes (i n)
      (let ((theta (/ (* i (* 2d0 pi)) n)))
        (vector-push-extend (%shape-pt (* ro (cos theta)) (* ro (sin theta)) (- hz)) pts)))
    (dotimes (i n)
      (let ((theta (/ (* i (* 2d0 pi)) n)))
        (vector-push-extend (%shape-pt (* ro (cos theta)) (* ro (sin theta)) (+ hz)) pts)))
    (dotimes (i n)
      (let ((theta (/ (* i (* 2d0 pi)) n)))
        (vector-push-extend (%shape-pt (* ri (cos theta)) (* ri (sin theta)) (- hz)) pts)))
    (dotimes (i n)
      (let ((theta (/ (* i (* 2d0 pi)) n)))
        (vector-push-extend (%shape-pt (* ri (cos theta)) (* ri (sin theta)) (+ hz)) pts)))
    (dotimes (i n)
      (let ((ni (mod (1+ i) n)))
        (%push-quad tris (+ ob i) (+ ob ni) (+ ot ni) (+ ot i))
        (%push-quad tris (+ ib ni) (+ ib i) (+ it i) (+ it ni))
        (%push-quad tris (+ it i) (+ ot i) (+ ot ni) (+ it ni))
        (%push-quad tris (+ ob i) (+ ib i) (+ ib ni) (+ ob ni))))
    (%finalize-shape-mesh pts tris)))

(define-object tube (mesh-solid)
  :documentation (:description "Faceted Triangle Mesh Solid (not an exact NURBS/B-rep solid). Closed hollow annular cylinder centered at origin along Z (`inner-radius < outer-radius`), suitable for real-time/WebXR scenes, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Outer radius." outer-radius 6)
   ("Number. Inner bore radius." inner-radius 4)
   ("Number. Tube height along Z." height 10)
   ("Integer. Segments around Z." segments 32))
  :computed-slots
  ((%mesh% (%build-tube-mesh (the outer-radius) (the inner-radius) (the height) (the segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 8. Arch (Extruded Semicircular Archway)
;;; ---------------------------------------------------------------------------

(defun %build-arch-mesh (width depth height thickness segments)
  (let* ((w (max 2d-3 (float width 1d0)))
         (d (max 1d-4 (float depth 1d0)))
         (hy (* 0.5d0 d))
         (ro (* 0.5d0 w))
         (h (max ro (float height 1d0)))
         (z-bot (* -0.5d0 h))
         (z0 (- (* 0.5d0 h) ro))
         (has-legs? (> (- z0 z-bot) 1d-6))
         (ri (max (* 0.01d0 ro) (min (- ro (* 0.01d0 ro)) (- ro (float thickness 1d0)))))
         (n (max 4 (truncate segments)))
         (pts (make-array (+ 8 (* 4 (1+ n))) :adjustable t :fill-pointer 0))
         (tris (make-array (+ 24 (* 8 n)) :adjustable t :fill-pointer 0))
         (of 0)
         (ob (1+ n))
         (inf (* 2 (1+ n)))
         (inb (* 3 (1+ n))))
    (flet ((push-arc (r y z-off)
             (dotimes (k (1+ n))
               (let ((theta (/ (* k pi) n)))
                 (vector-push-extend (%shape-pt (* r (cos theta)) y (+ z-off (* r (sin theta)))) pts)))))
      (push-arc ro (+ hy) z0)
      (push-arc ro (- hy) z0)
      (push-arc ri (+ hy) z0)
      (push-arc ri (- hy) z0))
    (dotimes (k n)
      (%push-quad tris (+ of k) (+ inf k) (+ inf (1+ k)) (+ of (1+ k)))
      (%push-quad tris (+ inb k) (+ ob k) (+ ob (1+ k)) (+ inb (1+ k)))
      (%push-quad tris (+ ob k) (+ of k) (+ of (1+ k)) (+ ob (1+ k)))
      (%push-quad tris (+ inf k) (+ inb k) (+ inb (1+ k)) (+ inf (1+ k))))
    (if has-legs?
        (let ((r-of (vector-push-extend (%shape-pt (+ ro) (+ hy) z-bot) pts))
              (r-ob (vector-push-extend (%shape-pt (+ ro) (- hy) z-bot) pts))
              (r-if (vector-push-extend (%shape-pt (+ ri) (+ hy) z-bot) pts))
              (r-ib (vector-push-extend (%shape-pt (+ ri) (- hy) z-bot) pts))
              (l-of (vector-push-extend (%shape-pt (- ro) (+ hy) z-bot) pts))
              (l-ob (vector-push-extend (%shape-pt (- ro) (- hy) z-bot) pts))
              (l-if (vector-push-extend (%shape-pt (- ri) (+ hy) z-bot) pts))
              (l-ib (vector-push-extend (%shape-pt (- ri) (- hy) z-bot) pts)))
          (%push-quad tris r-of r-if (+ inf 0) (+ of 0))
          (%push-quad tris r-ib r-ob (+ ob 0) (+ inb 0))
          (%push-quad tris r-ob r-of (+ of 0) (+ ob 0))
          (%push-quad tris r-if r-ib (+ inb 0) (+ inf 0))
          (%push-quad tris r-ib r-if r-of r-ob)
          (%push-quad tris l-if l-of (+ of n) (+ inf n))
          (%push-quad tris l-ob l-ib (+ inb n) (+ ob n))
          (%push-quad tris l-of l-ob (+ ob n) (+ of n))
          (%push-quad tris l-ib l-if (+ inf n) (+ inb n))
          (%push-quad tris l-ob l-of l-if l-ib))
        (progn
          (%push-quad tris (+ inb 0) (+ inf 0) (+ of 0) (+ ob 0))
          (%push-quad tris (+ ob n) (+ of n) (+ inf n) (+ inb n))))
    (%finalize-shape-mesh pts tris)))

(define-object arch (mesh-solid)
  :documentation (:description "Faceted Triangle Mesh Solid (not an exact NURBS/B-rep solid). Closed semicircular archway extruded along Y (`depth`), spanning `:width` along X with vertical legs rising to a semicircular crown of `:thickness`, suitable for real-time/WebXR scenes, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Overall arch span along X." width 20)
   ("Number. Extrusion depth along Y." depth 8)
   ("Number. Total height along Z (`>= width/2`)." height 20)
   ("Number. Radial arch wall thickness." thickness 4)
   ("Integer. Arch segments across 180 degrees." segments 24))
  :computed-slots
  ((%mesh% (%build-arch-mesh (the width) (the depth) (the height) (the thickness) (the segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 9. Rounded-Box (Sphere-Swept / Filleted Box with Welded Octant Grid)
;;; ---------------------------------------------------------------------------

(defun %rounded-box-axis (half r n)
  "Return two vectors (CORES . DIRS) of length (+ (* 2 n) 2) for one axis."
  (let* ((core (max 1d-5 (- half r)))
         (m (+ (* 2 n) 2))
         (cores (make-array m :element-type 'double-float))
         (dirs (make-array m :element-type 'double-float)))
    (dotimes (k (1+ n))
      (let* ((frac (/ (float (- n k) 1d0) n))
             (d (- (tan (* 0.25d0 pi frac)))))
        (setf (aref cores k) (- core)
              (aref dirs k) d
              (aref cores (- m 1 k)) (+ core)
              (aref dirs (- m 1 k)) (- d))))
    (cons cores dirs)))

(defun %build-rounded-box-mesh (width length height fillet-radius segments)
  (let* ((hx (* 0.5d0 (max 1d-3 (float width 1d0))))
         (hy (* 0.5d0 (max 1d-3 (float length 1d0))))
         (hz (* 0.5d0 (max 1d-3 (float height 1d0))))
         (r (min (max 1d-4 (float fillet-radius 1d0))
                 (* 0.499d0 (min width length height))))
         (n (max 1 (truncate segments)))
         (m-last (+ (* 2 n) 1))
         (ax (%rounded-box-axis hx r n))
         (ay (%rounded-box-axis hy r n))
         (az (%rounded-box-axis hz r n))
         (vtab (make-hash-table :test #'equal))
         (pts (make-array (* 6 (1+ m-last) (1+ m-last)) :adjustable t :fill-pointer 0))
         (tris (make-array (* 12 m-last m-last) :adjustable t :fill-pointer 0)))
    (flet ((vid (ix iy iz)
             (let ((key (logior ix (ash iy 8) (ash iz 16))))
               (or (gethash key vtab)
                   (let* ((dx (aref (cdr ax) ix))
                          (dy (aref (cdr ay) iy))
                          (dz (aref (cdr az) iz))
                          (len (sqrt (+ (* dx dx) (* dy dy) (* dz dz))))
                          (inv (if (plusp len) (/ r len) 0d0))
                          (px (+ (aref (car ax) ix) (* dx inv)))
                          (py (+ (aref (car ay) iy) (* dy inv)))
                          (pz (+ (aref (car az) iz) (* dz inv))))
                     (setf (gethash key vtab)
                           (vector-push-extend (%shape-pt px py pz) pts)))))))
      (dotimes (ix m-last)
        (dotimes (iy m-last)
          (%push-quad tris (vid ix iy m-last) (vid (1+ ix) iy m-last)
                      (vid (1+ ix) (1+ iy) m-last) (vid ix (1+ iy) m-last))
          (%push-quad tris (vid ix iy 0) (vid ix (1+ iy) 0)
                      (vid (1+ ix) (1+ iy) 0) (vid (1+ ix) iy 0))))
      (dotimes (ix m-last)
        (dotimes (iz m-last)
          (%push-quad tris (vid ix m-last iz) (vid ix m-last (1+ iz))
                      (vid (1+ ix) m-last (1+ iz)) (vid (1+ ix) m-last iz))
          (%push-quad tris (vid ix 0 iz) (vid (1+ ix) 0 iz)
                      (vid (1+ ix) 0 (1+ iz)) (vid ix 0 (1+ iz)))))
      (dotimes (iy m-last)
        (dotimes (iz m-last)
          (%push-quad tris (vid m-last iy iz) (vid m-last (1+ iy) iz)
                      (vid m-last (1+ iy) (1+ iz)) (vid m-last iy (1+ iz)))
          (%push-quad tris (vid 0 iy iz) (vid 0 iy (1+ iz))
                      (vid 0 (1+ iy) (1+ iz)) (vid 0 (1+ iy) iz)))))
    (%finalize-shape-mesh pts tris)))

(define-object rounded-box (mesh-solid)
  :documentation (:description "Faceted Triangle Mesh Solid (not an exact NURBS/B-rep solid). Closed filleted/rounded rectangular box centered at origin with sphere-swept corners and edges of `:fillet-radius` (`< min(width, length, height)/2`), suitable for real-time/WebXR scenes, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Overall extent along X." width 10)
   ("Number. Overall extent along Y." length 10)
   ("Number. Overall extent along Z." height 10)
   ("Number. Corner and edge fillet radius." fillet-radius 1.5)
   ("Integer. Subdivisions per 90-degree corner/edge octant." segments 4))
  :computed-slots
  ((%mesh% (%build-rounded-box-mesh (the width) (the length) (the height)
                                    (the fillet-radius) (the segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))
