;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; A trimmed-surface whose loops are made of several curves.
;;
;; The kernel takes one orientation for each trimming curve.  Until
;; 2026-12-04 trimmed-surface gave it one for each loop, so a loop given
;; as several curves (the four sides of a square, say) was refused, and
;; only a loop that is a single closed curve could be made.
;;
;; The face here is a flat 4 by 4 square.  Its island is the square's own
;; outline, given as four line segments or as one closed polyline; the
;; hole is a 1 by 1 square in the middle, given either way.  Each
;; case holds the face's area, known in closed form, and that the face
;; tessellates to something.
;;
;; Which way a hole must run is not changed here and is the same for a
;; hole of several curves as for a hole that is one curve: with
;; reverse-holes? at its default of nil the hole that is cut is the one
;; running counter-clockwise seen from the surface normal, the way the
;; island runs, and a clockwise one is cut with reverse-holes? t.  (A
;; hole given the other way is added to the face, not cut; see
;; empty-tessellation-test.)  The cases here give each hole the way its
;; setting cuts it.
;;
;; The polyline cases give a loop as one closed curve of degree 1.  The
;; kernel rounds a trimming curve at a corner inside the curve (the
;; square came out 16.0064, a triangle of area 8 came out 7.9992), so
;; since 2026-12-04 trimmed-surface hands the kernel a polyline as its
;; line segments, and the areas here are held to *ss-planar* like the
;; segments' own: the square both ways round, a triangle, and a polyline
;; hole both ways round.
;;
;; As in smlib-solids-test: a process with no kernel with solids answers
;; :ok unasked, and one meant to have it and lacking it :kernel-missing.
;;

(defparameter *tl-cases*
  '(:segments-area :segments-tessellates
    :segments-clockwise-reversed-area
    :segments-with-hole-area :segments-with-hole-tessellates
    :segments-with-clockwise-hole-reversed-area :segments-with-clockwise-hole-reversed-tessellates
    :polyline-with-segment-hole-area
    :segments-exact :polyline-exact :polyline-tessellates
    :polyline-clockwise-reversed-area
    :polyline-triangle-area
    :polyline-with-polyline-hole-area :polyline-with-polyline-hole-tessellates
    :polyline-with-clockwise-polyline-hole-reversed-area))

(defun tl-basis (kernel)
  (make-object 'b-spline-surface :geometry-kernel kernel
               :u-degree 1 :v-degree 1
               :control-points (list (list (make-point 0 0 0) (make-point 4 0 0))
                                     (list (make-point 0 4 0) (make-point 4 4 0)))))

(defun tl-segments (kernel points)
  "A list of line segments from each of POINTS to the next."
  (mapcar #'(lambda (from to) (make-object 'linear-curve :geometry-kernel kernel :start from :end to))
          (butlast points) (rest points)))

(defun tl-polyline (kernel points)
  (make-object 'b-spline-curve :geometry-kernel kernel :degree 1 :control-points points))

(defparameter *tl-outline*
  (list (make-point 0 0 0) (make-point 4 0 0) (make-point 4 4 0) (make-point 0 4 0) (make-point 0 0 0))
  "The square's outline, counter-clockwise seen from +z.")

(defparameter *tl-hole*
  (list (make-point 1.5 1.5 0) (make-point 2.5 1.5 0) (make-point 2.5 2.5 0) (make-point 1.5 2.5 0)
        (make-point 1.5 1.5 0))
  "A 1 by 1 square in the middle, counter-clockwise seen from +z.")

(defparameter *tl-triangle*
  (list (make-point 0 0 0) (make-point 4 0 0) (make-point 4 4 0) (make-point 0 0 0))
  "Half the square, counter-clockwise seen from +z; its area is 8.")

(defun tl-face (kernel island &key holes reverse-island? reverse-holes?)
  (make-object 'trimmed-surface :geometry-kernel kernel
               :basis-surface (tl-basis kernel)
               :island island :holes holes
               :reverse-island? reverse-island? :reverse-holes? reverse-holes?))

(defun tl-area (face want tolerance)
  (handler-case (ss-number (the-object face brep area) want tolerance)
    (error (condition) (format nil "~a" condition))))

(defun tl-tessellates (face)
  (handler-case
      (let ((points (length (getf (the-object face brep (tessellation)) :3d-points))))
        (if (plusp points) :ok (list :points points)))
    (error (condition) (format nil "~a" condition))))

(define-object trimmed-surface-curve-loops-test (base-object)

  :computed-slots
  ((regression-test-data
    (cond ((wk-kernel)
           (if (equal (plist-keys (the checks)) *tl-cases*)
               (the checks)
               (list :cases-out-of-step (plist-keys (the checks)))))
          (t (let ((answer (if (wk-kernel-expected?) :kernel-missing :ok)))
               (loop for key in *tl-cases* append (list key answer))))))

   (checks
    (let* ((kernel (wk-kernel))
           (segments (tl-face kernel (tl-segments kernel *tl-outline*)))
           (clockwise (tl-face kernel (tl-segments kernel (reverse *tl-outline*)) :reverse-island? t))
           (with-hole (tl-face kernel (tl-segments kernel *tl-outline*)
                               :holes (list (tl-segments kernel *tl-hole*))))
           (with-clockwise-hole (tl-face kernel (tl-segments kernel *tl-outline*)
                                         :holes (list (tl-segments kernel (reverse *tl-hole*)))
                                         :reverse-holes? t))
           (polyline-with-hole (tl-face kernel (list (tl-polyline kernel *tl-outline*))
                                        :holes (list (tl-segments kernel *tl-hole*))))
           (polyline (tl-face kernel (list (tl-polyline kernel *tl-outline*))))
           (polyline-clockwise (tl-face kernel (tl-polyline kernel (reverse *tl-outline*))
                                        :reverse-island? t))
           (polyline-triangle (tl-face kernel (tl-polyline kernel *tl-triangle*)))
           (polyline-hole (tl-face kernel (tl-polyline kernel *tl-outline*)
                                   :holes (list (tl-polyline kernel *tl-hole*))))
           (polyline-clockwise-hole (tl-face kernel (tl-polyline kernel *tl-outline*)
                                             :holes (list (tl-polyline kernel (reverse *tl-hole*)))
                                             :reverse-holes? t)))
      (list
       :segments-area (tl-area segments 16 *ss-planar*)
       :segments-tessellates (tl-tessellates segments)
       :segments-clockwise-reversed-area (tl-area clockwise 16 *ss-planar*)
       :segments-with-hole-area (tl-area with-hole 15 *ss-planar*)
       :segments-with-hole-tessellates (tl-tessellates with-hole)
       :segments-with-clockwise-hole-reversed-area (tl-area with-clockwise-hole 15 *ss-planar*)
       :segments-with-clockwise-hole-reversed-tessellates (tl-tessellates with-clockwise-hole)
       :polyline-with-segment-hole-area (tl-area polyline-with-hole 15 *ss-planar*)
       :segments-exact (tl-area segments 16 *ss-planar*)
       :polyline-exact (tl-area polyline 16 *ss-planar*)
       :polyline-tessellates (tl-tessellates polyline)
       :polyline-clockwise-reversed-area (tl-area polyline-clockwise 16 *ss-planar*)
       :polyline-triangle-area (tl-area polyline-triangle 8 *ss-planar*)
       :polyline-with-polyline-hole-area (tl-area polyline-hole 15 *ss-planar*)
       :polyline-with-polyline-hole-tessellates (tl-tessellates polyline-hole)
       :polyline-with-clockwise-polyline-hole-reversed-area
       (tl-area polyline-clockwise-hole 15 *ss-planar*))))))

(register-test-definition 'trimmed-surface-curve-loops-test)
