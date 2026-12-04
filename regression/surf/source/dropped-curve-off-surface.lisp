;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; A curve that lies off a closed surface, dropped onto it across its seam.
;;
;; dropped-curve-across-seam-test drops curves that lie on the surface,
;; which the kernel library breaks where they meet the seam.  A curve off
;; the surface never meets the seam, so the library made no curve for it,
;; and drop-curve answered an empty list as though that were success
;; (dropped-curve then failed with "no part of the curve-in drops onto
;; the surface").  drop-curve now breaks such a curve itself, where its
;; closest points on the surface cross the seam, and drops each stretch;
;; a curve it still cannot drop is an error, never an empty list.
;;
;; The surface is the wall of dropped-curve-across-seam-test: radius 5
;; about the z axis, its seam at y = 0 on the +x side.  The curves are
;; arcs about the same axis from the angle -1/2 to 1/2, climbing from
;; z = 3 to z = 5: one outside the wall (radius 6.25), the same given
;; backward, and one inside it (radius 3.75).  Beside them are an arc
;; outside the wall and clear of the seam, which drops whole, and one
;; outside the wall and above its top end (z = 10), no part of which
;; drops onto it.  The normal projection of a point onto the wall keeps
;; the point's z and its angle about the axis, and the pieces are held to
;; that.
;;
;; Stands aside, and answers :kernel-missing, as
;; dropped-curve-across-seam-test does, whose wall and helpers it uses.
;;

(defparameter *doff-cases*
  '(:outside-pieces :outside-ends :outside-meets-at-seam
    :outside-on-the-wall :outside-is-the-projection :outside-drop-curve-pieces
    :outside-backward-pieces :outside-backward-ends :outside-backward-is-the-projection
    :inside-pieces :inside-ends :inside-is-the-projection
    :outside-clear-of-seam-pieces :outside-clear-of-seam-ends
    :above-the-wall-is-an-error))

(defparameter *doff-wall-sag* 5d-3
  "How far a dropped piece's 3d curve may stray from the wall.  The 3d curve
is the B-spline whose control points are the uv curve's mapped onto the wall,
so between them it cuts inside the wall: by 3.3e-3 on these arcs, the same as
for the arc of the same angles dropped from the wall itself.")

(defparameter *doff-samples* 16
  "How many equal steps each piece is sampled in.")

(defmacro doff-try (&body body)
  "BODY's answer, or the text of the error it signals."
  `(handler-case (progn ,@body)
     (error (condition) (format nil "~a" condition))))

(defun doff-arc (kernel radius from to z0 z1)
  "A curve about the z axis at RADIUS from the angle FROM to the angle TO,
climbing from Z0 to Z1."
  (make-object 'fitted-curve :geometry-kernel kernel
               :points (mapcar #'(lambda (n)
                                   (let ((angle (float (+ from (* (/ n 8) (- to from))) 1d0)))
                                     (make-point (* radius (cos angle)) (* radius (sin angle))
                                                 (float (+ z0 (* (/ n 8) (- z1 z0))) 1d0))))
                               (list-of-numbers 0 8))))

(defun doff-onto-wall (point &optional (radius 5))
  "POINT moved along its normal line to the wall, or to another RADIUS about
the wall's axis."
  (let ((scale (/ radius (sqrt (+ (expt (get-x point) 2) (expt (get-y point) 2))))))
    (make-point (* scale (get-x point)) (* scale (get-y point)) (get-z point))))

(defun doff-samples (curve)
  (let ((u1 (the-object curve u1)) (u2 (the-object curve u2)))
    (mapcar #'(lambda (n) (the-object curve (point (+ u1 (* (/ n *doff-samples*) (- u2 u1))))))
            (list-of-numbers 0 *doff-samples*))))

(defun doff-ends (dropped curve)
  ":ok when the first piece starts where the start of CURVE projects onto the
wall, and the last piece ends where its end does."
  (let* ((pieces (list-elements (the-object dropped 3d-curves)))
         (start-off (3d-distance (the-object (first pieces) start)
                                 (doff-onto-wall (the-object curve start))))
         (end-off (3d-distance (the-object (first (last pieces)) end)
                               (doff-onto-wall (the-object curve end)))))
    (if (and (< start-off *dc-near*) (< end-off *dc-near*))
        :ok
        (list :start-off start-off :end-off end-off))))

(defun doff-is-the-projection (dropped curve radius wall)
  ":ok when every piece is the normal projection of CURVE: each sampled point
of each uv curve, mapped onto WALL and then out along its normal line to
RADIUS, where CURVE lies, is a point of CURVE."
  (let ((worst (reduce #'max
                       (mapcan #'(lambda (uv-curve)
                                   (mapcar #'(lambda (uv)
                                               (getf (the-object curve
                                                                 (minimum-distance-to-point
                                                                  (doff-onto-wall
                                                                   (the-object wall (point (get-x uv) (get-y uv)))
                                                                   radius)))
                                                     :distance))
                                           (doff-samples uv-curve)))
                               (list-elements (the-object dropped uv-curves))))))
    (if (< worst *dc-near*) :ok (list :farthest-from-the-curve worst))))

(defun doff-on-the-wall (dropped)
  ":ok when each sampled point of each 3d piece lies on the wall, the first
piece's on the side y < 0 and the second's on the side y > 0."
  (let ((answers
          (mapcar #'(lambda (piece sign)
                      (let* ((points (doff-samples piece))
                             (off-wall (reduce #'max (mapcar #'(lambda (point)
                                                                 (abs (- (sqrt (+ (expt (get-x point) 2)
                                                                                  (expt (get-y point) 2)))
                                                                         5)))
                                                             points)))
                             (wrong-side (reduce #'max (mapcar #'(lambda (point) (* sign (get-y point))) points))))
                        (if (and (< off-wall *doff-wall-sag*) (< wrong-side *dc-near*))
                            :ok
                            (list :off-wall off-wall :wrong-side wrong-side))))
                  (list-elements (the-object dropped 3d-curves))
                  (list 1 -1))))
    (if (every #'(lambda (answer) (eql answer :ok)) answers) :ok answers)))

(defun doff-meets-at-seam (dropped wall)
  (let ((leaves (the-object dropped (3d-curves 0) end))
        (returns (the-object dropped (3d-curves 1) start))
        (leaves-u (get-x (the-object dropped (uv-curves 0) end)))
        (returns-u (get-x (the-object dropped (uv-curves 1) start))))
    (if (and (< (3d-distance leaves returns) *dc-near*)
             (< (abs (get-y leaves)) *dc-near*)
             (< (abs (- (get-x leaves) 5)) *dc-near*)
             (< (abs (- (abs (- leaves-u returns-u))
                        (- (the-object wall u-max) (the-object wall u-min))))
                *dc-near*))
        :ok
        (list :leaves leaves :returns returns :leaves-u leaves-u :returns-u returns-u))))

(define-object dropped-curve-off-surface-test (base-object)

  :computed-slots
  ((regression-test-data
    (cond ((and (wk-kernel) (dc-in-pieces-here?))
           (if (equal (plist-keys (the checks)) *doff-cases*)
               (the checks)
               (list :cases-out-of-step (plist-keys (the checks)))))
          (t (let ((answer (if (and (not (wk-kernel)) (wk-kernel-expected?)) :kernel-missing :ok)))
               (mapcan #'(lambda (key) (list key answer)) *doff-cases*)))))

   (checks
    (let* ((kernel (wk-kernel))
           (wall (dc-wall kernel))
           (outside (doff-arc kernel 6.25 -1/2 1/2 3 5))
           (backward (doff-arc kernel 6.25 1/2 -1/2 3 5))
           (inside (doff-arc kernel 3.75 -1/2 1/2 3 5))
           (clear (doff-arc kernel 6.25 1 2 3 5))
           (above (doff-arc kernel 6.25 -1/2 1/2 11 13))
           (outside-dropped (dc-dropped kernel outside wall))
           (backward-dropped (dc-dropped kernel backward wall))
           (inside-dropped (dc-dropped kernel inside wall))
           (clear-dropped (dc-dropped kernel clear wall)))
      (list
       :outside-pieces (doff-try (dc-count outside-dropped 2))
       :outside-ends (doff-try (doff-ends outside-dropped outside))
       :outside-meets-at-seam (doff-try (doff-meets-at-seam outside-dropped wall))
       :outside-on-the-wall (doff-try (doff-on-the-wall outside-dropped))
       :outside-is-the-projection (doff-try (doff-is-the-projection outside-dropped outside 6.25 wall))
       ;; the kernel's own answer, beneath dropped-curve
       :outside-drop-curve-pieces (doff-try (let ((pieces (length (surf::drop-curve kernel outside wall))))
                                              (if (= pieces 2) :ok (list :pieces pieces :want 2))))
       :outside-backward-pieces (doff-try (dc-count backward-dropped 2))
       :outside-backward-ends (doff-try (doff-ends backward-dropped backward))
       :outside-backward-is-the-projection (doff-try (doff-is-the-projection backward-dropped backward 6.25 wall))
       :inside-pieces (doff-try (dc-count inside-dropped 2))
       :inside-ends (doff-try (doff-ends inside-dropped inside))
       :inside-is-the-projection (doff-try (doff-is-the-projection inside-dropped inside 3.75 wall))
       :outside-clear-of-seam-pieces (doff-try (dc-count clear-dropped 1))
       :outside-clear-of-seam-ends (doff-try (doff-ends clear-dropped clear))
       ;; nothing drops: an error, not an empty list taken for success
       :above-the-wall-is-an-error
       (handler-case (list :answered (surf::drop-curve kernel above wall))
         (error () :ok)))))))

(register-test-definition 'dropped-curve-off-surface-test)
