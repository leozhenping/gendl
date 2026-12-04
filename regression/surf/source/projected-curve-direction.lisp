;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; Which way a projected-curve runs.
;;
;; The kernel finds a projection as an intersection and hands it out in
;; whichever direction the intersection was walked; with the SMLib kernel
;; that is against the curve projected, whichever way that curve runs.
;; Until 2026-12-03 projected-curve passed that on.  It now runs the way
;; its curve-in runs, and *reverse-projected-curve?* set to t gives the
;; kernel's own curve as before.
;;
;; Each default case projects a curve straight down onto a surface and
;; wants the projection to start under the curve's start and end under
;; its end, for a curve given in each direction, on a flat surface and on
;; a curved one, for the 3D curve and for the uv curve.  The cases with
;; the variable at t want the curve exactly as the kernel's project-curve
;; hands it out, control point for control point, whichever way that is:
;; no direction of the kernel's is written down here.
;;
;; As in smlib-solids-test: a process with no kernel with solids answers
;; :ok unasked, and one meant to have it and lacking it :kernel-missing.
;;

(defparameter *pd-cases*
  '(:flat-forward :flat-backward :flat-forward-uv :flat-backward-uv
    :curved-forward :curved-backward
    :old-forward :old-backward
    :settings-differ-only-in-direction))

(defparameter *pd-near* 1d-3
  "How near a projection's end must come to the point under the curve's
end: the kernel's default approximation tolerance for a projection.")

(defun pd-flat (kernel)
  (make-object 'planar-surface :geometry-kernel kernel
               :p00 (make-point 0 0 0) :p01 (make-point 0 10 0)
               :p10 (make-point 10 0 0) :p11 (make-point 10 10 0)))

(defun pd-curved (kernel)
  "A smooth surface over the square 0 to 10: z = 1 at the middle column, 0 at both sides."
  (make-object 'b-spline-surface :geometry-kernel kernel
               :u-degree 2 :v-degree 1
               :control-points (list (list (make-point 0 0 0) (make-point 5 0 2) (make-point 10 0 0))
                                     (list (make-point 0 10 0) (make-point 5 10 2) (make-point 10 10 0)))))

(defun pd-straight (kernel from to)
  (make-object 'linear-curve :geometry-kernel kernel :start from :end to))

(defun pd-bent (kernel points)
  (make-object 'b-spline-curve :geometry-kernel kernel :degree 2 :control-points points))

(defun pd-projected (kernel curve surface)
  (make-object 'projected-curve :geometry-kernel kernel
               :curve-in curve :surface surface :projection-vector (make-vector 0 0 -1)))

(defun pd-under? (point above)
  "Whether POINT lies straight under or over ABOVE, to within *pd-near*."
  (and (< (abs (- (get-x point) (get-x above))) *pd-near*)
       (< (abs (- (get-y point) (get-y above))) *pd-near*)))

(defun pd-runs-with (projected curve)
  ":ok when PROJECTED starts under CURVE's start and ends under its end."
  (let ((start (the-object projected start)) (end (the-object projected end)))
    (if (and (pd-under? start (the-object curve start)) (pd-under? end (the-object curve end)))
        :ok
        (list :projected-start start :projected-end end
              :curve-start (the-object curve start) :curve-end (the-object curve end)))))

(defun pd-uv-runs-with (projected curve surface)
  ":ok when PROJECTED's uv curve, taken to SURFACE, starts under CURVE's start and ends under its end."
  (flet ((on-surface (uv) (the-object surface (point (get-x uv) (get-y uv)))))
    (let ((start (on-surface (the-object projected uv-curve start)))
          (end (on-surface (the-object projected uv-curve end))))
      (if (and (pd-under? start (the-object curve start)) (pd-under? end (the-object curve end)))
          :ok
          (list :uv-start start :uv-end end)))))

(defun pd-kernel-points (kernel curve surface)
  "The control points of the first uv curve KERNEL's own project-curve hands out."
  (values (surf::get-b-spline-curve*-data
           kernel (first (surf::project-curve kernel curve surface (make-vector 0 0 -1) nil nil)))))

(defun pd-as-kernel (kernel curve surface)
  ":ok when, with *reverse-projected-curve?* t, the projection's uv control points are the kernel's own."
  (let ((got (let ((*reverse-projected-curve?* t))
               (the-object (pd-projected kernel curve surface) uv-curve control-points)))
        (want (pd-kernel-points kernel curve surface)))
    (if (and (= (length got) (length want))
             (every #'(lambda (g w) (and (= (get-x g) (get-x w)) (= (get-y g) (get-y w)))) got want))
        :ok
        (list :got got :kernel want))))

(define-object projected-curve-direction-test (base-object)

  :computed-slots
  ((regression-test-data
    (cond ((wk-kernel)
           (if (equal (plist-keys (the checks)) *pd-cases*)
               (the checks)
               (list :cases-out-of-step (plist-keys (the checks)))))
          (t (let ((answer (if (wk-kernel-expected?) :kernel-missing :ok)))
               (loop for key in *pd-cases* append (list key answer))))))

   (checks
    (let* ((kernel (wk-kernel))
           (flat (pd-flat kernel))
           (curved (pd-curved kernel))
           (forward (pd-straight kernel (make-point 2 3 5) (make-point 8 6 5)))
           (backward (pd-straight kernel (make-point 8 6 5) (make-point 2 3 5)))
           (bent-forward (pd-bent kernel (list (make-point 2 2 5) (make-point 6 3 5) (make-point 8 8 5))))
           (bent-backward (pd-bent kernel (list (make-point 8 8 5) (make-point 6 3 5) (make-point 2 2 5)))))
      (let ((*reverse-projected-curve?* nil))
        (list
         :flat-forward (pd-runs-with (pd-projected kernel forward flat) forward)
         :flat-backward (pd-runs-with (pd-projected kernel backward flat) backward)
         :flat-forward-uv (pd-uv-runs-with (pd-projected kernel forward flat) forward flat)
         :flat-backward-uv (pd-uv-runs-with (pd-projected kernel backward flat) backward flat)
         :curved-forward (pd-runs-with (pd-projected kernel bent-forward curved) bent-forward)
         :curved-backward (pd-runs-with (pd-projected kernel bent-backward curved) bent-backward)
         :old-forward (pd-as-kernel kernel forward flat)
         :old-backward (pd-as-kernel kernel backward flat)
         ;; the two settings give the same curve, traced one way or the other
         :settings-differ-only-in-direction
         (let ((new (pd-projected kernel bent-forward curved))
               (old (let ((*reverse-projected-curve?* t))
                      (let ((projected (pd-projected kernel bent-forward curved)))
                        (the-object projected start)
                        projected))))
           (let ((new-ends (list (the-object new start) (the-object new end)))
                 (old-ends (list (the-object old start) (the-object old end))))
             (if (and (ss-close? (the-object new total-length) (the-object old total-length) *ss-curved*)
                      (or (every #'(lambda (a b) (< (3d-distance a b) *pd-near*)) new-ends old-ends)
                          (every #'(lambda (a b) (< (3d-distance a b) *pd-near*)) new-ends (reverse old-ends))))
                 :ok
                 (list :new new-ends :old old-ends))))))))))

(register-test-definition 'projected-curve-direction-test)
