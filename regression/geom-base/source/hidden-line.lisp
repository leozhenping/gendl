;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; Vector hidden-line removal against answers worked out by hand.
;;
;; Each scene is drawn from the front (the eye toward -Y) and the visible
;; length of one object's lines is compared with its closed form.  The
;; results are T or NIL per scene, because the suite's own comparison is
;; loose for numbers and exact for symbols.  The tolerance is 1e-3: a
;; circle drawn as cubic beziers is already 1e-4 off by itself.
;;
;; Scenes where two silhouettes coincide in the drawing (a cylinder seen
;; end-on, equal spheres one behind another) are left out on purpose:
;; which of two coincident lines counts as visible is a matter of
;; rounding, and the drawing is the same either way.
;;

(defun hl-curve-length (curve &optional (steps 64))
  (let ((sum 0d0) (previous (geom-base::bezier-at curve 0)))
    (dotimes (k steps sum)
      (let ((point (geom-base::bezier-at curve (/ (1+ k) steps))))
        (incf sum (3d-distance previous point))
        (setq previous point)))))

(defun hl-front-visible-length (objects object)
  "Visible length of OBJECT's lines in a front view of OBJECTS, leaving out
lines that run along the view (they draw as points)."
  (let* ((result (geom-base::compute-hidden-lines
                  objects (getf *standard-views* :front)
                  (geom-base::view-transform :front) *nominal-y-vector*))
         (entry (find object (getf result :clipped) :key #'first)))
    (if entry
        (destructuring-bind (source visible hidden visible-curves hidden-curves) entry
          (declare (ignore source hidden hidden-curves))
          (+ (reduce #'+ (mapcar #'(lambda (segment)
                                     (let ((a (first segment)) (b (second segment)))
                                       (if (> (sqrt (+ (expt (- (get-x a) (get-x b)) 2)
                                                       (expt (- (get-z a) (get-z b)) 2)))
                                              1d-9)
                                           (3d-distance a b)
                                           0)))
                                 visible))
             (reduce #'+ (mapcar #'hl-curve-length visible-curves))))
        0)))

(defun hl-close? (expected measured &optional (tolerance 1d-3))
  (< (abs (- measured expected)) (* tolerance (max (abs expected) 1d-9))))

(define-object hidden-line-accuracy (base-object)

  :computed-slots
  ((regression-test-data
    (list
     ;; Two equal spheres side by side at one depth, overlapping in view:
     ;; each silhouette is hidden inside the other's disk.  They meet at
     ;; x = 0, z = +-4, so each loses 2 atan(4/3) of its turn.
     (list :side-by-side-spheres
           (hl-close? (* 5 (- (* 2 pi) (* 2 (atan 4 3))))
                      (hl-front-visible-length (list (the left-ball) (the right-ball)) (the left-ball))))
     ;; A sphere in front of another, overlapping in view: the nearer one's
     ;; silhouette is all visible, the farther one loses the same arc.
     (list :nearer-sphere
           (hl-close? (* 2 pi 5) (hl-front-visible-length (list (the far-ball) (the near-ball)) (the near-ball))))
     (list :farther-sphere
           (hl-close? (* 5 (- (* 2 pi) (* 2 (atan 4 3))))
                      (hl-front-visible-length (list (the far-ball) (the near-ball)) (the far-ball))))
     ;; A sphere behind a box covering its left half.
     (list :sphere-half-covered
           (hl-close? (* pi 5) (hl-front-visible-length (list (the ball) (the left-cover)) (the ball))))
     ;; A frustum seen end-on, big end nearer, its top half covered: the near
     ;; rim's lower half shows; the far rim lies inside it and is hidden.
     (list :frustum-end-half-covered
           (hl-close? (* pi 4) (hl-front-visible-length (list (the frustum) (the top-cover)) (the frustum))))
     ;; A box hiding the middle of a wider box behind it: the far front face
     ;; is 20 x 4, the near box covers x in [-5, 5].
     (list :box-behind-box
           (hl-close? 28 (hl-front-visible-length (list (the far-box) (the near-box)) (the far-box))))
     ;; A small assembly of the curved primitives -- a boss cylinder on a
     ;; slab, a cone on the boss, a sphere beside -- in a trimetric view: it
     ;; hides something, and it takes seconds at most.  A caller must never
     ;; hang here; the remover's exact tests on these solids run in a
     ;; fraction of a second (2026-11-03: a test that drew this assembly
     ;; once per pixel read its ten thousand drawings as a stall in here).
     (list :curved-assembly-in-seconds
           (let* ((start (get-internal-real-time))
                  (result (geom-base::compute-hidden-lines
                           (list (the slab) (the boss) (the tip) (the knob))
                           (getf *standard-views* :trimetric)
                           (geom-base::view-transform (getf *standard-views* :trimetric))
                           *nominal-y-vector*))
                  (seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
             (and (some #'(lambda (entry) (or (third entry) (fifth entry))) (getf result :clipped))
                  (< seconds 10)))))))

  :hidden-objects
  ((left-ball :type 'sphere :radius 5 :center (make-point -3 0 0))
   (right-ball :type 'sphere :radius 5 :center (make-point 3 0 0))
   (far-ball :type 'sphere :radius 5 :center (make-point -3 6 0))
   (near-ball :type 'sphere :radius 5 :center (make-point 3 -6 0))
   (ball :type 'sphere :radius 5)
   (left-cover :type 'box :width 10 :length 2 :height 20 :center (make-point -5 -8 0))
   (frustum :type 'cone :radius-1 4 :radius-2 2 :length 10)
   (top-cover :type 'box :width 20 :length 2 :height 10 :center (make-point 0 -10 5))
   (far-box :type 'box :width 20 :length 2 :height 4 :center (make-point 0 5 0))
   (near-box :type 'box :width 10 :length 2 :height 10 :center (make-point 0 -5 0))
   (slab :type 'box :width 40 :length 24 :height 6 :center (make-point 0 0 3))
   (boss :type 'cylinder :radius 6 :length 10 :center (make-point -8 0 11)
         :orientation (alignment :front (the (face-normal-vector :top))))
   (tip :type 'cone :radius-1 6 :radius-2 1.5 :length 8 :center (make-point -8 0 20)
        :orientation (alignment :front (the (face-normal-vector :top))))
   (knob :type 'sphere :radius 5 :center (make-point 12 0 11))))

(register-test-definition 'hidden-line-accuracy)
