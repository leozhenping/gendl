;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; Solids on the kernel with solids (the smlib system), judged against
;; answers known in closed form.
;;
;; The test judges for itself and answers :ok or what it got.  It holds no
;; number that the kernel computed: a seed of kernel output would pin one
;; release's integrator and one release's way of handing out a curve, on
;; one processor, and would have to be made again for each.  What is
;; compared is what any correct kernel must agree on:
;;
;;   - volumes and areas of solids whose volume and area have a formula;
;;   - how many faces and edges a solid with plane faces has (a round
;;     face may be split at a seam or not, so those are not counted);
;;   - the lengths of the edges of such a solid;
;;   - that a solid written to the kernel's own file format and read back
;;     is the solid that was written.
;;
;; TOLERANCES, relative to the size of the answer (ss-close?):
;;
;;   *ss-planar*  1e-9   a solid of plane faces.  Its volume and area are
;;                       sums of polygons; nothing is approximated, and
;;                       what is left is rounding.
;;   *ss-curved*  1e-5   a solid with a cylinder or a cone in it.  The
;;                       kernel integrates over curved faces to a
;;                       tolerance of its own, and how near it comes
;;                       depends on the release.  Measured on the cases
;;                       below: the kernel this repository builds comes
;;                       within 2.2e-7 of every formula (a box less a
;;                       cylinder, 3e-10); an earlier SMLib, 8.11.0, which
;;                       other programs run this suite on, within 1.8e-6
;;                       (the intersection is its furthest).  1e-5 passes
;;                       both and still catches a wrong solid, since the
;;                       nearest wrong answer here (a hole not cut, a
;;                       cylinder twice) is off by seven percent or more.
;;   *ss-same*    1e-8   one number against the same number computed
;;                       again: a solid read back from its own file.  The
;;                       kernel this repository builds gives the volume
;;                       back to 1e-12; the earlier SMLib computes the
;;                       volume of the solid it read afresh and comes
;;                       7e-10 from the one it wrote.
;;
;; Like writers-kernel-test, whose helpers are used here: the cases need a
;; kernel that writes files (which is the kernel with solids); a process
;; without one answers :ok for them unasked, and one that says it is MEANT
;; to have it (GENDL_SOLIDS, which the Gendl images set to "smlib")
;; answers :kernel-missing.
;;

(defparameter *ss-planar* 1d-9)
(defparameter *ss-curved* 1d-5)
(defparameter *ss-same* 1d-8)

(defparameter *ss-pi* (float pi 1d0)
  "Pi as a double: ECL's own pi is a long float.")

(defparameter *ss-cases*
  '(:box-volume :box-area :box-faces :box-edges :box-edge-lengths
    :cylinder-volume :cylinder-area
    :difference :union :intersection :difference-and-intersection :difference-faces
    :notched-volume :notched-area :notched-faces :notched-edges :notched-edge-lengths
    :file-round-trip)
  "The cases of smlib-solids-test, in the order its data lists them.")

(defun ss-close? (got want tolerance)
  (<= (abs (- got want)) (* tolerance (max 1 (abs want)))))

(defun ss-number (got want tolerance)
  ":ok when GOT is WANT to within TOLERANCE, else both."
  (if (and (realp got) (ss-close? got want tolerance)) :ok (list :got got :want want)))

(defun ss-count (got want)
  (if (eql got want) :ok (list :got got :want want)))

(defun ss-faces (brep) (length (list-elements (the-object brep faces))))
(defun ss-edges (brep) (length (list-elements (the-object brep edges))))

(defun ss-edge-lengths (brep)
  "The lengths of BREP's edges, shortest first."
  (sort (mapcar #'(lambda (edge) (the-object edge total-length))
                (list-elements (the-object brep edges)))
        #'<))

(defun ss-lengths (got want tolerance)
  ":ok when GOT, sorted lengths, are WANT, a list of (count length) from the
shortest up, each to within TOLERANCE."
  (let ((expanded (loop for (count length) in want append (make-list count :initial-element length))))
    (if (and (= (length got) (length expanded))
             (every #'(lambda (g w) (ss-close? g w tolerance)) got expanded))
        :ok
        (list :got got :want expanded))))


(define-object smlib-solids-test (base-object)

  :input-slots
  ((box-width 20) (box-length 20) (box-height 10)
   (pin-radius 3) (pin-length 12)
   (notch 1))

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (box-volume (* (the box-width) (the box-length) (the box-height)))
   (box-area (* 2 (+ (* (the box-width) (the box-length))
                     (* (the box-width) (the box-height))
                     (* (the box-length) (the box-height)))))
   ;; the part of the pin that is inside the box, and the part outside
   (pin-inside (* *ss-pi* (expt (the pin-radius) 2) (the box-height)))
   (pin-outside (* *ss-pi* (expt (the pin-radius) 2) (- (the pin-length) (the box-height))))
   ;; the notch is half of the small box each way: one eighth of it
   (notch-volume (/ (expt (the notch) 3) 8))

   ;; The same keys whether or not there is a kernel, so that one seed
   ;; serves both: every case :ok unasked where there is none and none is
   ;; expected, every case :kernel-missing where one is expected.
   (regression-test-data
    (cond ((wk-kernel)
           (if (equal (plist-keys (the checks)) *ss-cases*)
               (the checks)
               (list :cases-out-of-step (plist-keys (the checks)))))
          (t (let ((answer (if (wk-kernel-expected?) :kernel-missing :ok)))
               (loop for key in *ss-cases* append (list key answer))))))

   (checks
      (list
       ;; A box: six faces, twelve edges, four of each length.
       :box-volume (ss-number (the box volume) (the box-volume) *ss-planar*)
       :box-area (ss-number (the box area) (the box-area) *ss-planar*)
       :box-faces (ss-count (ss-faces (the box)) 6)
       :box-edges (ss-count (ss-edges (the box)) 12)
       :box-edge-lengths
       (ss-lengths (ss-edge-lengths (the box))
                   (list (list 4 (the box-height)) (list 8 (the box-width)))
                   *ss-planar*)

       ;; A cylinder: pi r^2 h, and 2 pi r h + 2 pi r^2.
       :cylinder-volume
       (ss-number (the pin volume)
                  (* *ss-pi* (expt (the pin-radius) 2) (the pin-length))
                  *ss-curved*)
       :cylinder-area
       (ss-number (the pin area)
                  (+ (* 2 *ss-pi* (the pin-radius) (the pin-length))
                     (* 2 *ss-pi* (expt (the pin-radius) 2)))
                  *ss-curved*)

       ;; The three booleans of the box and the pin through it.  The three
       ;; volumes are tied together too: difference + intersection is the
       ;; box, union - difference is the pin.
       :difference (ss-number (the drilled volume) (- (the box-volume) (the pin-inside)) *ss-curved*)
       :union (ss-number (the fused volume) (+ (the box-volume) (the pin-outside)) *ss-curved*)
       :intersection (ss-number (the common volume) (the pin-inside) *ss-curved*)
       :difference-and-intersection
       (ss-number (+ (the drilled volume) (the common volume)) (the box-volume) *ss-curved*)
       ;; A hole right through adds one face to the box (the wall of the
       ;; hole, in one piece or two, so the count is not held to one).
       :difference-faces (let ((faces (ss-faces (the drilled))))
                           (if (<= 7 faces 8) :ok (list :got faces :want "7 or 8")))

       ;; A box with a small box cut out of one corner: plane faces only,
       ;; so everything about it is exact.  Three faces of the box each
       ;; lose a corner and three new faces close the notch: nine faces,
       ;; twenty-one edges.
       :notched-volume (ss-number (the notched volume) (- (the box-volume) (the notch-volume)) *ss-planar*)
       :notched-area (ss-number (the notched area) (the box-area) *ss-planar*)
       :notched-faces (ss-count (ss-faces (the notched)) 9)
       :notched-edges (ss-count (ss-edges (the notched)) 21)
       :notched-edge-lengths
       (let ((half (/ (the notch) 2)))
         (ss-lengths (ss-edge-lengths (the notched))
                     (list (list 9 half)
                           (list 1 (- (the box-height) half))
                           (list 3 (the box-height))
                           (list 2 (- (the box-width) half))
                           (list 6 (the box-width)))
                     *ss-planar*))

       ;; Written to the kernel's own format and read back: one solid, the
       ;; same volume, the same faces and edges.
       :file-round-trip
       (let ((file (namestring (glisp:temporary-file :extension "iwp"))))
         (unwind-protect
              (progn
                (with-format (native file) (write-the drilled cad-output))
                (let* ((read (make-object 'native-reader :geometry-kernel (the kernel) :file-name file))
                       (breps (list-elements (the-object read breps))))
                  (cond ((/= (length breps) 1) (list :breps (length breps)))
                        ((not (ss-close? (the-object (first breps) volume) (the drilled volume) *ss-same*))
                         (list :volume (the-object (first breps) volume) :written (the drilled volume)))
                        ((/= (ss-faces (first breps)) (ss-faces (the drilled))) :faces-differ)
                        ((/= (ss-edges (first breps)) (ss-edges (the drilled))) :edges-differ)
                        (t :ok))))
           (when (probe-file file) (delete-file file)))))))

  :hidden-objects
  ((box :type 'box-solid
        :geometry-kernel (the kernel)
        :width (the box-width) :length (the box-length) :height (the box-height))
   ;; along the box's height, and longer than it: it goes right through
   (pin :type 'cylinder-solid
        :geometry-kernel (the kernel)
        :radius (the pin-radius) :length (the pin-length)
        :orientation (alignment :top (the (face-normal-vector :rear))))
   (drilled :type 'subtracted-solid :geometry-kernel (the kernel)
            :brep (the box) :other-brep (the pin))
   (fused :type 'united-solid :geometry-kernel (the kernel)
          :brep (the box) :other-brep (the pin))
   (common :type 'intersected-solid :geometry-kernel (the kernel)
           :brep (the box) :other-brep (the pin))
   ;; a small box centered on one corner of the box
   (corner :type 'box-solid
           :geometry-kernel (the kernel)
           :width (the notch) :length (the notch) :height (the notch)
           :center (make-point (/ (the box-width) 2) (/ (the box-length) 2) (/ (the box-height) 2)))
   (notched :type 'subtracted-solid :geometry-kernel (the kernel)
            :brep (the box) :other-brep (the corner))))

(register-test-definition 'smlib-solids-test)
