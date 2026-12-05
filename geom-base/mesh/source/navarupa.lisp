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
;;; (`mesh-solid' subclasses, not exact B-rep solids) for furniture, architectural
;;; assemblies, STL/OpenUSD output, and Manifold CSG.
;;;
;;; A size must be a finite number greater than zero.  A segment count is an
;;; integer, or a float with no fraction (24.0 is taken as 24), of at least
;;; the smallest count that still closes a solid of positive volume; each
;;; shape's documentation gives its minimum.  A bad input signals an error
;;; when the mesh is first asked for, in one style:
;;; "rounded-box: :segments must be an integer >= 1, got 0."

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

(defun %input-error (shape input value requirement &rest arguments)
  "Signal the one error style of the shapes, \"SHAPE: INPUT must be
REQUIREMENT, got VALUE.\", with SHAPE and INPUT written as a user writes
them (rounded-box, :segments) and VALUE as the user gave it."
  (error "~(~a~): ~(~s~) must be ~?, got ~s." shape input requirement arguments value))

(defun %finite-real-p (value)
  "True when VALUE is a real number, neither infinite nor NaN.
A float is asked for its exponent, which the Lisp reads from the float's
bits without comparing it to anything: for an infinity or a NaN the
exponent is above that of the largest float of the same kind, or the
Lisp signals an error, and either way the answer is no.  The range test
after it is a second look.  Comparing alone does not tell a NaN from a
number everywhere: with floating-point traps masked, CCL 1.14 on x86-64
answers that a NaN equals zero, equals itself, and lies between the most
negative and the most positive float; and on Linux/arm64 a NaN was let
through as a width and as a radius."
  (typecase value
    (rational t)
    (float
     (let ((top (cond ((typep value 'double-float) most-positive-double-float)
                      ((typep value 'single-float) most-positive-single-float)
                      ((typep value 'short-float) most-positive-short-float)
                      (t most-positive-long-float))))
       (handler-case
           (and (<= (nth-value 1 (integer-decode-float value))
                    (nth-value 1 (integer-decode-float top)))
                (<= (- top) value top))
         (error () nil))))
    (t nil)))

(defun %require-positive (shape input value &optional hint)
  "VALUE as a double-float, once it is known to be a finite number
greater than zero.  HINT, a string, is added to the message."
  (unless (and (%finite-real-p value) (plusp value))
    (%input-error shape input value "a positive finite number~@[ (~a)~]" hint))
  (float value 1d0))

(defun %require-count (shape input value minimum)
  "VALUE as an integer, once it is known to be a whole number of at least
MINIMUM: an integer, or a float with no fraction (24.0 is taken as 24)."
  (let ((count (cond ((integerp value) value)
                     ((and (floatp value) (%finite-real-p value) (= value (ffloor value)))
                      (values (round value))))))
    (unless (and count (>= count minimum))
      (%input-error shape input value "an integer >= ~d" minimum))
    count))

(defun %half (value)
  "Half of VALUE, for a message: a number of the kind the user gave, and
where an odd integer gives a ratio, a float of the default format, so
that it prints as 7.5 under either default."
  (let ((half (/ value 2)))
    (if (typep half 'ratio) (coerce half *read-default-float-format*) half)))

(defun %transform-shape-vertices (object local-vertices)
  (let* ((o (the-object object (local-to-global (%shape-pt 0d0 0d0 0d0))))
         (px (the-object object (local-to-global (%shape-pt 1d0 0d0 0d0))))
         (py (the-object object (local-to-global (%shape-pt 0d0 1d0 0d0))))
         (pz (the-object object (local-to-global (%shape-pt 0d0 0d0 1d0))))
         (ox (float (get-x o) 1d0))
         (oy (float (get-y o) 1d0))
         (oz (float (get-z o) 1d0))
         (uxx (- (float (get-x px) 1d0) ox))
         (uxy (- (float (get-y px) 1d0) oy))
         (uxz (- (float (get-z px) 1d0) oz))
         (vyx (- (float (get-x py) 1d0) ox))
         (vyy (- (float (get-y py) 1d0) oy))
         (vyz (- (float (get-z py) 1d0) oz))
         (wzx (- (float (get-x pz) 1d0) ox))
         (wzy (- (float (get-y pz) 1d0) oy))
         (wzz (- (float (get-z pz) 1d0) oz)))
    (if (<= (max (abs ox) (abs oy) (abs oz)
                 (abs (- uxx 1d0)) (abs uxy) (abs uxz)
                 (abs vyx) (abs (- vyy 1d0)) (abs vyz)
                 (abs wzx) (abs wzy) (abs (- wzz 1d0)))
            1d-12)
        local-vertices
        (let* ((n (length local-vertices))
               (out (make-array n)))
          (dotimes (i n out)
            (let* ((p (aref local-vertices i))
                   (x (float (get-x p) 1d0))
                   (y (float (get-y p) 1d0))
                   (z (float (get-z p) 1d0)))
              (setf (aref out i)
                    (%shape-pt (+ ox (* x uxx) (* y vyx) (* z wzx))
                               (+ oy (* x uxy) (* y vyy) (* z wzy))
                               (+ oz (* x uxz) (* y vyz) (* z wzz))))))))))

;;; ---------------------------------------------------------------------------
;;; 1. Wedge (Right-Triangular Prism)
;;; ---------------------------------------------------------------------------

(defun %build-wedge-mesh (width length height)
  (let* ((hx (* 0.5d0 (%require-positive 'wedge :width width)))
         (hy (* 0.5d0 (%require-positive 'wedge :length length)))
         (hz (* 0.5d0 (%require-positive 'wedge :height height)))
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
  :documentation (:description "Faceted triangle mesh solid (not an exact B-rep solid). Closed right-triangular prism centered at origin, with full `:height` at the front (`-y`) sloping linearly to the rear bottom edge (`+y`, `-height/2`), suitable for faceted geometry, STL/OpenUSD export, and Manifold mesh booleans.")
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
  (let* ((hx (* 0.5d0 (%require-positive 'pyramid :width width)))
         (hy (* 0.5d0 (%require-positive 'pyramid :length length)))
         (hz (* 0.5d0 (%require-positive 'pyramid :height height)))
         (pts (list (%shape-pt (- hx) (- hy) (- hz))
                    (%shape-pt (+ hx) (- hy) (- hz))
                    (%shape-pt (+ hx) (+ hy) (- hz))
                    (%shape-pt (- hx) (+ hy) (- hz))
                    (%shape-pt 0d0 0d0 (+ hz))))
         (tris (list '(0 3 2) '(0 2 1)
                     '(0 1 4) '(1 2 4) '(2 3 4) '(3 0 4))))
    (%finalize-shape-mesh pts tris)))

(define-object pyramid (mesh-solid)
  :documentation (:description "Faceted triangle mesh solid (not an exact B-rep solid). Closed rectangular-base pyramid centered at origin from `z = -height/2` to its apex at `(0, 0, +height/2)`, suitable for faceted geometry, STL/OpenUSD export, and Manifold mesh booleans.")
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
  (let* ((r (%require-positive 'hemisphere :radius radius))
         (nu (%require-count 'hemisphere :u-segments u-segments 3))
         (nv (%require-count 'hemisphere :v-segments v-segments 1))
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
  :documentation (:description "Faceted triangle mesh solid (not an exact B-rep solid). Closed upper hemisphere resting on a flat disk at `z = 0` and rising to `z = +radius`, suitable for faceted geometry, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Hemisphere radius." radius 5)
   ("Integer. Azimuthal segments around Z, at least 3." u-segments 24)
   ("Integer. Latitudinal bands from equator to pole, at least 1 (one band makes the dome a cone)." v-segments 12))
  :computed-slots
  ((%mesh% (%build-hemisphere-mesh (the radius) (the u-segments) (the v-segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 4. Half-Cylinder & 5. Quarter-Cylinder
;;; ---------------------------------------------------------------------------

(defun %build-half-cylinder-mesh (radius height segments)
  (let* ((r (%require-positive 'half-cylinder :radius radius))
         (hz (* 0.5d0 (%require-positive 'half-cylinder :height height)))
         (n (%require-count 'half-cylinder :segments segments 2))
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
  :documentation (:description "Faceted triangle mesh solid (not an exact B-rep solid). Closed semicircular half-cylinder centered along Z (`z in [-height/2, +height/2]`) occupying the `y >= 0` half-space with a flat face on `y = 0`, suitable for faceted geometry, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Cylinder radius." radius 5)
   ("Number. Cylinder height along Z." height 10)
   ("Integer. Curved-arc facets across 180 degrees, at least 2." segments 24))
  :computed-slots
  ((%mesh% (%build-half-cylinder-mesh (the radius) (the height) (the segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

(defun %build-quarter-cylinder-mesh (radius height segments)
  (let* ((r (%require-positive 'quarter-cylinder :radius radius))
         (hz (* 0.5d0 (%require-positive 'quarter-cylinder :height height)))
         (n (%require-count 'quarter-cylinder :segments segments 1))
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
  :documentation (:description "Faceted triangle mesh solid (not an exact B-rep solid). Closed 90-degree quarter-cylinder wedge centered along Z (`z in [-height/2, +height/2]`) occupying the `x >= 0, y >= 0` quadrant, suitable for faceted geometry, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Cylinder radius." radius 5)
   ("Number. Cylinder height along Z." height 10)
   ("Integer. Curved-arc facets across 90 degrees, at least 1 (one facet makes a triangular prism)." segments 16))
  :computed-slots
  ((%mesh% (%build-quarter-cylinder-mesh (the radius) (the height) (the segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 6. Capsule
;;; ---------------------------------------------------------------------------

(defun %build-capsule-mesh (radius height u-segments v-segments)
  (let* ((r (%require-positive 'capsule :radius radius))
         (h (%require-positive 'capsule :height height))
         (nu (%require-count 'capsule :u-segments u-segments 3))
         (nv (%require-count 'capsule :v-segments v-segments 1))
         (half-cyl (progn
                     (when (< h (* 2d0 r))
                       (%input-error 'capsule :height height ">= 2 * :radius = ~s" (* 2 radius)))
                     (max 0d0 (- (* 0.5d0 h) r))))
         (split-eq? (> half-cyl 1d-6))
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
  :documentation (:description "Faceted triangle mesh solid (not an exact B-rep solid). Closed pill/capsule solid centered at origin along Z with total end-to-end `:height` (`>= 2 * radius`) and spherical end caps of `:radius`, suitable for faceted geometry, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Cap and cylinder radius." radius 5)
   ("Number. Total height along Z including hemispherical caps." height 20)
   ("Integer. Segments around Z, at least 3." u-segments 24)
   ("Integer. Latitudinal bands per hemisphere, at least 1 (one band makes each end a cone)." v-segments 12))
  :computed-slots
  ((%mesh% (%build-capsule-mesh (the radius) (the height) (the u-segments) (the v-segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 7. Tube (Hollow Annular Cylinder)
;;; ---------------------------------------------------------------------------

(defun %build-tube-mesh (outer-radius inner-radius height segments)
  (let* ((ro (%require-positive 'tube :outer-radius outer-radius))
         (ri (%require-positive 'tube :inner-radius inner-radius))
         (hz (* 0.5d0 (%require-positive 'tube :height height)))
         (n (%require-count 'tube :segments segments 3))
         (pts (make-array (* 4 n) :adjustable t :fill-pointer 0))
         (tris (make-array (* 8 n) :adjustable t :fill-pointer 0))
         (ob 0)
         (ot n)
         (ib (* 2 n))
         (it (* 3 n)))
    (unless (< ri ro)
      (%input-error 'tube :inner-radius inner-radius "< :outer-radius = ~s" outer-radius))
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
  :documentation (:description "Faceted triangle mesh solid (not an exact B-rep solid). Closed hollow annular cylinder centered at origin along Z (`inner-radius < outer-radius`), suitable for faceted geometry, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Outer radius." outer-radius 6)
   ("Number. Inner bore radius." inner-radius 4)
   ("Number. Tube height along Z." height 10)
   ("Integer. Segments around Z, at least 3." segments 32))
  :computed-slots
  ((%mesh% (%build-tube-mesh (the outer-radius) (the inner-radius) (the height) (the segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))

;;; ---------------------------------------------------------------------------
;;; 8. Arch (Extruded Semicircular Archway)
;;; ---------------------------------------------------------------------------

(defun %build-arch-mesh (width depth height thickness segments)
  (let* ((w (%require-positive 'arch :width width))
         (d (%require-positive 'arch :depth depth))
         (h (%require-positive 'arch :height height))
         (thick (%require-positive 'arch :thickness thickness))
         (n (%require-count 'arch :segments segments 2))
         (hy (* 0.5d0 d))
         (ro (* 0.5d0 w))
         (ri (progn
               (when (< h ro)
                 (%input-error 'arch :height height ">= :width / 2 = ~s" (%half width)))
               (when (>= thick ro)
                 (%input-error 'arch :thickness thickness "< :width / 2 = ~s" (%half width)))
               (- ro thick)))
         (z-bot (* -0.5d0 h))
         (z0 (- (* 0.5d0 h) ro))
         (has-legs? (> (- z0 z-bot) 1d-6))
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
  :documentation (:description "Faceted triangle mesh solid (not an exact B-rep solid). Closed semicircular archway extruded along Y (`depth`), spanning `:width` along X with vertical legs rising to a semicircular crown of `:thickness`, suitable for faceted geometry, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Overall arch span along X." width 20)
   ("Number. Extrusion depth along Y." depth 8)
   ("Number. Total height along Z (`>= width/2`)." height 20)
   ("Number. Radial arch wall thickness." thickness 4)
   ("Integer. Arch segments across 180 degrees, at least 2." segments 24))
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

(defun %rounded-box-weld-key (ix iy iz stride)
  (+ ix (* stride (+ iy (* stride iz)))))

(defun %build-rounded-box-mesh (width length height fillet-radius segments)
  (let* ((w (%require-positive 'rounded-box :width width))
         (l (%require-positive 'rounded-box :length length))
         (h (%require-positive 'rounded-box :height height))
         (r (%require-positive 'rounded-box :fillet-radius fillet-radius
                               "for a box with sharp edges use box"))
         (n (%require-count 'rounded-box :segments segments 1))
         (hx (* 0.5d0 w))
         (hy (* 0.5d0 l))
         (hz (* 0.5d0 h))
         (m-last (progn
                   (when (>= (* 2d0 r) (min w l h))
                     (%input-error 'rounded-box :fillet-radius fillet-radius
                                   "< half the smallest of :width, :length and :height = ~s"
                                   (%half (min width length height))))
                   (+ (* 2 n) 1)))
         (stride (1+ m-last))
         (ax (%rounded-box-axis hx r n))
         (ay (%rounded-box-axis hy r n))
         (az (%rounded-box-axis hz r n))
         (vtab (make-hash-table :test #'eql))
         (pts (make-array (+ 8 (* 6 stride stride)) :adjustable t :fill-pointer 0))
         (tris (make-array (* 12 m-last m-last) :adjustable t :fill-pointer 0)))
    (flet ((vid (ix iy iz)
             (let ((key (%rounded-box-weld-key ix iy iz stride)))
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
  :documentation (:description "Faceted triangle mesh solid (not an exact B-rep solid). Closed filleted/rounded rectangular box centered at origin with sphere-swept corners and edges of `:fillet-radius` (`< min(width, length, height)/2`), suitable for faceted geometry, STL/OpenUSD export, and Manifold mesh booleans.")
  :input-slots
  (("Number. Overall extent along X." width 10)
   ("Number. Overall extent along Y." length 10)
   ("Number. Overall extent along Z." height 10)
   ("Number. Corner and edge fillet radius." fillet-radius 1.5)
   ("Integer. Subdivisions per 90-degree corner/edge octant, at least 1." segments 4))
  :computed-slots
  ((%mesh% (%build-rounded-box-mesh (the width) (the length) (the height)
                                    (the fillet-radius) (the segments)))
   (vertices (%transform-shape-vertices self (first (the %mesh%))))
   (triangles (second (the %mesh%)))))
