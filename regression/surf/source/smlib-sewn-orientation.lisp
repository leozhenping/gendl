;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; A solid sewn from surfaces is right side out.
;;
;; Sewing a closed set of surfaces leaves the kernel to say which of the
;; solid's two regions is the infinite one, the outside.  For a thin ring
;; of elliptic section about certain oblique axes it says the inside: the
;; solid's volume is then the right size and negative, a box minus the
;; ring is the ring, and nothing reports an error.  Since 2026-12-04 the
;; smlib system asks a newly sewn solid for the sign of its volume and
;; changes the two regions over when it is negative
;; (smlib/source/iw-methods.lisp, correct-inside-out-brep).
;;
;; The ring here: its center line a circle of radius 0.004 about the axis,
;; its section an ellipse 0.0001 across the axis and 0.012 along it, in
;; sixteen rational biquadratic patches that are exact.  Its volume is
;; that of any ring, the area of the section times the length of the
;; center line: 2 pi^2 * 0.004 * 0.0001 * 0.012, 9.4748e-8.  About the
;; axis (3 -5 2) the kernel takes it inside out; about (2 -3 1), which is
;; near, and about z it does not, and those two cases are here to stay as
;; they were.  A second ring it takes inside out is half as thick, about
;; (2 3 -5).  The ring about (3 -5 2) is then put through the booleans in
;; both orders and through the kernel's own file, where an inside-out
;; solid gives answers of the wrong sign or the other solid's volume.
;;
;; The numbers are small, so they are compared relative to what is wanted
;; (so-number), not with ss-number, whose tolerance is absolute below 1.
;;
;; The correction needs an entry of the kernel library that one built
;; before 2026-12-04 does not have, so the test stands aside (:ok unasked)
;; where smlib::reset-infinite-region-present? is not defined or answers
;; nil.  As in smlib-solids-test, a process with no kernel answers :ok
;; unasked, and one that is meant to have it and lacks it answers
;; :kernel-missing.
;;

(defparameter *so-cases*
  '(:oblique-volume :oblique-stitched-volume :oblique-off-origin-volume
    :near-axis-volume :z-axis-volume
    :oblique-half :box-minus-oblique
    :second-ring-volume
    :oblique-minus-half :half-union-oblique
    :box-intersect-oblique :oblique-intersect-box
    :file-round-trip)
  "The cases of smlib-sewn-orientation-test, in the order its data lists them.")

(defparameter *so-ring-radius* 0.004d0)
(defparameter *so-radial* 1d-4)
(defparameter *so-axial* 0.012d0)

(defun so-corrected-here? ()
  (let ((symbol (and (find-package :smlib)
                     (find-symbol (string '#:reset-infinite-region-present?) :smlib))))
    (and symbol (fboundp symbol) (funcall symbol))))

(defun so-number (got want tolerance)
  ":ok when GOT is WANT to within TOLERANCE of WANT's size, else both."
  (if (and (realp got) (<= (abs (- got want)) (* tolerance (abs want))))
      :ok
      (list :got got :want want)))

(defun so-quarter (k)
  "The three control points (x y) of the K-th quarter of the unit circle, a
rational quadratic arc whose middle weight is the square root of 1/2."
  (let* ((corners '((1 0) (0 1) (-1 0) (0 -1)))
         (from (nth (mod k 4) corners))
         (to (nth (mod (1+ k) 4) corners)))
    (list from (mapcar #'+ from to) to)))

(defun so-ring-surfaces (kernel &key (center (make-point 0 0 0)) axis across)
  "The sixteen patches of the ring about AXIS through CENTER: four quarter
turns about the axis, each of four quarters of the section.  ACROSS says
where the first quarter turn starts."
  (let* ((axis (unitize-vector axis))
         (across (unitize-vector (orthogonal-component across axis)))
         (third (cross-vectors axis across))
         (weights (list 1d0 (/ (sqrt 2d0) 2) 1d0))
         (result nil))
    (dotimes (turn 4 (nreverse result))
      (dotimes (side 4)
        (push (make-object
               'b-spline-surface
               :geometry-kernel kernel
               :u-degree 2 :v-degree 2
               :control-points
               (mapcar #'(lambda (around)
                           (let ((outward (add-vectors (scalar*vector (first around) across)
                                                       (scalar*vector (second around) third))))
                             (mapcar #'(lambda (section)
                                         (add-vectors
                                          center
                                          (add-vectors
                                           (scalar*vector (+ *so-ring-radius*
                                                             (* *so-radial* (first section)))
                                                          outward)
                                           (scalar*vector (* *so-axial* (second section)) axis))))
                                     (so-quarter side))))
                       (so-quarter turn))
               :weights (mapcar #'(lambda (w1) (mapcar #'(lambda (w2) (* w1 w2)) weights))
                                weights))
              result)))))

(defun so-ring (kernel axis &key (type 'surf::sewn-solid) (center (make-point 0 0 0)))
  "The ring as a solid of TYPE: sewn-solid, or stitched-solid, which sews
with a tolerance."
  (let ((surfaces (so-ring-surfaces kernel :center center :axis axis
                                    :across (make-vector 1 0.3 0))))
    (if (eql type 'stitched-solid)
        (make-object type :geometry-kernel kernel :faces-in surfaces)
        (make-object type :geometry-kernel kernel :surfaces surfaces))))

(defun so-box (kernel x)
  "A box 0.1 a side, centered X along the x axis: about the ring when X is
0, and the half-space x > 0 as far as the ring reaches when X is 0.05."
  (make-object 'box-solid :geometry-kernel kernel :width 0.1d0 :length 0.1d0 :height 0.1d0
               :center (make-point x 0 0)))

(define-object smlib-sewn-orientation-test (base-object)

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (ring-volume (* 2 *ss-pi* *ss-pi* *so-ring-radius* *so-radial* *so-axial*))

   (regression-test-data
    (cond ((and (wk-kernel) (so-corrected-here?))
           (if (equal (plist-keys (the checks)) *so-cases*)
               (the checks)
               (list :cases-out-of-step (plist-keys (the checks)))))
          (t (let ((answer (if (and (not (wk-kernel)) (wk-kernel-expected?)) :kernel-missing :ok)))
               (loop for key in *so-cases* append (list key answer))))))

   (checks
    (let* ((kernel (the kernel))
           (want (the ring-volume))
           (oblique (make-vector 3 -5 2))
           (ring (so-ring kernel oblique)))
      (list
       ;; The ring the kernel takes inside out, by each way of sewing, and away
       ;; from the origin.
       :oblique-volume (so-number (the-object ring volume) want *ss-curved*)
       :oblique-stitched-volume
       (so-number (the-object (so-ring kernel oblique :type 'stitched-solid) volume)
                  want *ss-curved*)
       :oblique-off-origin-volume
       (so-number (the-object (so-ring kernel oblique :center (make-point 0.3 -0.2 0.1)) volume)
                  want *ss-curved*)
       ;; Rings it always took right side out.
       :near-axis-volume
       (so-number (the-object (so-ring kernel (make-vector 2 -3 1)) volume) want *ss-curved*)
       :z-axis-volume
       (so-number (the-object (so-ring kernel (make-vector 0 0 1)) volume) want *ss-curved*)
       ;; What a boolean makes of it.  A plane through the ring's center halves
       ;; it; the box is the half-space x > 0 as far as the ring reaches.
       :oblique-half
       (so-number (the-object (make-object 'intersected-solid :geometry-kernel kernel
                                           :brep ring
                                           :other-brep (make-object 'box-solid
                                                                    :geometry-kernel kernel
                                                                    :width 1 :length 1 :height 1
                                                                    :center (make-point 0.5 0 0)))
                              volume)
                  (/ want 2) 1d-2)
       ;; A unit box about the ring, less the ring: the volume taken out is the
       ;; ring's.  Inside out, what is left is the ring.
       :box-minus-oblique
       (let ((left (the-object (make-object 'subtracted-solid :geometry-kernel kernel
                                            :brep (make-object 'box-solid :geometry-kernel kernel
                                                               :width 1 :length 1 :height 1)
                                            :other-brep ring)
                               volume)))
         (if (realp left) (so-number (- 1 left) want 1d-2) (list :got left)))
       ;; A second ring the kernel takes inside out: half as thick, about
       ;; another axis.
       :second-ring-volume
       (so-number (let ((*so-radial* (/ *so-radial* 2)))
                    (the-object (so-ring kernel (make-vector 2 3 -5)) volume))
                  (/ want 2) *ss-curved*)
       ;; The booleans with the ring given first and second.  The half box
       ;; holds half the ring; the whole box holds all of it.
       :oblique-minus-half
       (so-number (the-object (make-object 'subtracted-solid :geometry-kernel kernel
                                           :brep ring :other-brep (so-box kernel 0.05d0))
                              volume)
                  (/ want 2) 1d-2)
       :half-union-oblique
       (let ((joined (the-object (make-object 'united-solid :geometry-kernel kernel
                                              :brep (so-box kernel 0.05d0) :other-brep ring)
                                 volume)))
         (if (realp joined) (so-number (- joined 1d-3) (/ want 2) 2d-2) (list :got joined)))
       :box-intersect-oblique
       (so-number (the-object (make-object 'intersected-solid :geometry-kernel kernel
                                           :brep (so-box kernel 0) :other-brep ring)
                              volume)
                  want 1d-2)
       :oblique-intersect-box
       (so-number (the-object (make-object 'intersected-solid :geometry-kernel kernel
                                           :brep ring :other-brep (so-box kernel 0))
                              volume)
                  want 1d-2)
       ;; Written to the kernel's own file and read back, the ring is still
       ;; right side out: reading sews nothing, so this is the file's doing.
       :file-round-trip
       (let ((file (namestring (glisp:temporary-file :extension "iwp"))))
         (unwind-protect
              (progn
                (with-format (native file) (write-the-object ring cad-output))
                (let ((breps (list-elements
                              (the-object (make-object 'native-reader :geometry-kernel kernel
                                                       :file-name file)
                                          breps))))
                  (if (= (length breps) 1)
                      (so-number (the-object (first breps) volume) want *ss-curved*)
                      (list :breps (length breps)))))
           (when (probe-file file) (delete-file file)))))))))

(register-test-definition 'smlib-sewn-orientation-test)
