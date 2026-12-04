;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; A brep's area and volume are as accurate for a large model as for a
;; small one.
;;
;; The kernel computes a brep's properties to a relative accuracy, a
;; fraction of the answer.  Until 2026-12-04 it was handed a hundredth of
;; the brep's tolerance for that, a length that grows with the model: a
;; solid a few units across was asked for about 1e-7 and answered well,
;; one ten thousand units across was asked for about 1e-3, and a torus of
;; that size answered a volume wrong by three parts in a thousand, with
;; no error.  The kernel is now asked for
;; *precise-properties-relative-accuracy*, 1e-6, whatever the size.
;;
;; Each case is a solid with a closed-form area and volume, made ten
;; thousand units across, and one a thousandth of a unit across, held to
;; *ss-curved*, the tolerance smlib-solids-test holds curved solids of
;; ordinary size to.  The last case gives precise-properties a :tolerance
;; of a thousand units, which must not loosen the answer.
;;
;; The answer comes from the kernel library, so the test stands aside
;; (:ok unasked) wherever *precise-properties-relative-accuracy* is not
;; defined: a program built on an earlier surf and smlib.  As in
;; smlib-solids-test, a process with no kernel answers :ok unasked, and
;; one that is meant to have it and lacks it answers :kernel-missing.
;;

(defparameter *pa-cases*
  '(:large-sphere-area :large-sphere-volume
    :large-cylinder-area :large-cylinder-volume
    :large-cone-area :large-cone-volume
    :large-torus-area :large-torus-volume
    :small-sphere-area :small-sphere-volume
    :small-cylinder-area :small-cylinder-volume
    :small-torus-area :small-torus-volume
    :tolerance-does-not-loosen))

(defun pa-relative-here? ()
  (let ((symbol (and (find-package :surf)
                     (find-symbol (string '#:*precise-properties-relative-accuracy*) :surf))))
    (and symbol (boundp symbol))))

(defun pa-sphere (kernel radius)
  "A sphere as a closed shell: one face that closes on itself."
  (the-object (make-object 'spherical-surface :geometry-kernel kernel :radius radius) brep))

(defun pa-cylinder (kernel radius)
  (make-object 'cylinder-solid :geometry-kernel kernel :radius radius :length (* 2 radius)))

(defun pa-cone (kernel radius)
  (make-object 'cone-solid :geometry-kernel kernel :radius-1 radius :radius-2 0 :length (* 2 radius)))

(defun pa-torus (kernel minor)
  (make-object 'torus-solid :geometry-kernel kernel :major-radius (* 5 minor) :minor-radius minor))

(defun pa-number (got want)
  ":ok when GOT is within *ss-curved* of WANT as a fraction of WANT, whatever WANT's size; else both."
  (if (and (realp got) (<= (abs (- got want)) (* *ss-curved* (abs want))))
      :ok
      (list :got got :want want :off-by (when (realp got) (/ (- got want) want)))))

(defun pa-answers (prefix-area prefix-volume brep area volume)
  (list prefix-area (pa-number (the-object brep area) area)
        prefix-volume (pa-number (the-object brep volume) volume)))

(define-object smlib-properties-accuracy-test (base-object)

  :computed-slots
  ((regression-test-data
    (cond ((and (wk-kernel) (pa-relative-here?))
           (if (equal (plist-keys (the checks)) *pa-cases*)
               (the checks)
               (list :cases-out-of-step (plist-keys (the checks)))))
          (t (let ((answer (if (and (not (wk-kernel)) (wk-kernel-expected?)) :kernel-missing :ok)))
               (loop for key in *pa-cases* append (list key answer))))))

   (checks
    (let ((kernel (wk-kernel)) (large 1d4) (small 1d-3) (pi2 (* *ss-pi* *ss-pi*)))
      (flet ((sphere-area (r) (* 4 *ss-pi* r r))
             (sphere-volume (r) (* 4/3 *ss-pi* r r r))
             ;; a cylinder of radius r and length 2r; a cone of base r and height 2r
             (cylinder-area (r) (* 6 *ss-pi* r r))
             (cylinder-volume (r) (* 2 *ss-pi* r r r))
             (cone-area (r) (* *ss-pi* r r (+ 1 (sqrt 5d0))))
             (cone-volume (r) (* 2/3 *ss-pi* r r r))
             ;; a torus of major radius 5r and minor radius r
             (torus-area (r) (* 20 pi2 r r))
             (torus-volume (r) (* 10 pi2 r r r)))
        (append
         (pa-answers :large-sphere-area :large-sphere-volume (pa-sphere kernel large)
                     (sphere-area large) (sphere-volume large))
         (pa-answers :large-cylinder-area :large-cylinder-volume (pa-cylinder kernel large)
                     (cylinder-area large) (cylinder-volume large))
         (pa-answers :large-cone-area :large-cone-volume (pa-cone kernel large)
                     (cone-area large) (cone-volume large))
         (pa-answers :large-torus-area :large-torus-volume (pa-torus kernel large)
                     (torus-area large) (torus-volume large))
         (pa-answers :small-sphere-area :small-sphere-volume (pa-sphere kernel small)
                     (sphere-area small) (sphere-volume small))
         (pa-answers :small-cylinder-area :small-cylinder-volume (pa-cylinder kernel small)
                     (cylinder-area small) (cylinder-volume small))
         (pa-answers :small-torus-area :small-torus-volume (pa-torus kernel small)
                     (torus-area small) (torus-volume small))
         (list :tolerance-does-not-loosen
               (pa-number (the-object (pa-sphere kernel large) (volume :tolerance 1000))
                          (sphere-volume large)))))))))

(register-test-definition 'smlib-properties-accuracy-test)
