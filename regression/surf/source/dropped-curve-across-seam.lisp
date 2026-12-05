;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; A curve dropped onto a closed surface across its seam.
;;
;; The kernel's DropCurve makes a uv curve only for a curve that drops
;; wholly within the surface's parameter domain; for one that crosses the
;; seam it answers success and no curves.  Until 2026-12-03 the kernel
;; library passed that on, and dropped-curve then failed on the missing
;; curve with no word about the seam.  The library now asks again with
;; DropAndTrimCurve, which makes a curve for each stretch within the
;; domain, and dropped-curve carries the pieces in uv-curves and
;; 3d-curves.
;;
;; The surface is the wall of a cylinder of radius 5 about the z axis,
;; whose seam is where the generating line stands, at y = 0, x = 5.  The
;; curves lie on it, climbing from z = 4 to z = 5: one clear of the seam,
;; and one across it given in each direction.
;;
;; Each stretch is dropped into a native array of curves that the Lisp
;; side makes for the library to fill.  Until 2026-12-05 that array was
;; never deleted.  :stretch-array-deleted counts, around one drop, the
;; arrays made and the arrays deleted, and wants them equal;
;; :stretch-array-deleted-on-error wants the same of a drop that is left
;; by an error after the library has filled the array.  The counting is
;; done by standing in front of the smlib system's own three array
;; functions for the length of the drop (dc-array-counts).
;;
;; The answer comes from the kernel library, so the test stands aside
;; (:ok unasked) wherever smlib::*dropped-curve-in-pieces?* is not
;; defined: a program built on an earlier smlib system.  As in
;; smlib-solids-test, a process with no kernel answers :ok unasked, and
;; one that is meant to have it and lacks it answers :kernel-missing.
;;

(defparameter *dc-cases*
  '(:clear-of-seam-pieces :clear-of-seam-ends
    :across-seam-pieces :across-seam-ends :across-seam-meets-at-seam
    :across-seam-backward-pieces :across-seam-backward-ends
    :across-seam-single-uv-curve-refused
    :across-seam-is-a-curve
    :stretch-array-deleted :stretch-array-deleted-on-error))

(defparameter *dc-near* 2d-3
  "How near a dropped piece's end must come to the point it was dropped
from: twice the tolerance drop-curve asks the kernel for.")

(defun dc-in-pieces-here? ()
  (let ((symbol (and (find-package :smlib)
                     (find-symbol (string '#:*dropped-curve-in-pieces?*) :smlib))))
    (and symbol (boundp symbol) (symbol-value symbol))))

(defun dc-wall (kernel)
  (make-object 'revolved-surface :geometry-kernel kernel
               :curve (make-object 'linear-curve :geometry-kernel kernel
                                   :start (make-point 5 0 0) :end (make-point 5 0 10))
               :axis-point (make-point 0 0 0)
               :axis-vector (make-vector 0 0 1)))

(defun dc-on-wall (kernel from to)
  "A curve on the wall from the angle FROM to the angle TO, climbing from z = 4 to z = 5."
  (make-object 'fitted-curve :geometry-kernel kernel
               :points (loop with spans = 8
                             for n from 0 to spans
                             for angle = (+ from (* (/ n spans) (- to from)))
                             collect (make-point (* 5 (cos angle)) (* 5 (sin angle)) (+ 4 (/ n spans))))))

(defun dc-dropped (kernel curve wall)
  (make-object 'dropped-curve :geometry-kernel kernel :curve-in curve :surface wall))

(defun dc-count (dropped want)
  (let ((got (the-object dropped uv-curves number-of-elements)))
    (if (= got want) :ok (list :pieces got :want want))))

(defun dc-ends (dropped curve)
  ":ok when the first piece starts where CURVE starts and the last ends where it ends."
  (let* ((pieces (list-elements (the-object dropped 3d-curves)))
         (start (the-object (first pieces) start))
         (end (the-object (first (last pieces)) end))
         (start-off (3d-distance start (the-object curve start)))
         (end-off (3d-distance end (the-object curve end))))
    (if (and (< start-off *dc-near*) (< end-off *dc-near*))
        :ok
        (list :start start :start-off start-off :end end :end-off end-off))))

(defun dc-smlib (name)
  "The symbol NAME of the smlib package."
  (find-symbol (string name) (find-package :smlib)))

(defun dc-array-counts (function &key fail-reading?)
  "List of two numbers: how many native curve arrays the smlib system made
and how many it deleted while FUNCTION, of no arguments, ran.  With
FAIL-READING? the first reading of an array's curves signals an error, as a
drop left half way would.  An error from FUNCTION ends the count and is not
passed on.  The smlib system's three array functions are put back as they
were before this returns."
  (let* ((names (mapcar #'dc-smlib '(#:make-tarraybsplinecurvep #:delete-tarraybsplinecurvep
                                     #:extract-tarraybsplinecurvep)))
         (originals (mapcar #'fdefinition names))
         (made 0) (deleted 0) (failed? nil))
    (destructuring-bind (make delete extract) originals
      (unwind-protect
           (progn
             (setf (fdefinition (first names))
                   #'(lambda (&rest arguments) (incf made) (apply make arguments))
                   (fdefinition (second names))
                   #'(lambda (&rest arguments) (incf deleted) (apply delete arguments)))
             (when fail-reading?
               (setf (fdefinition (third names))
                     #'(lambda (&rest arguments)
                         (unless failed?
                           (setq failed? t)
                           (error "reading the array fails, for the test"))
                         (apply extract arguments))))
             (handler-case (funcall function) (error () nil)))
        (mapc #'(lambda (name original) (setf (fdefinition name) original)) names originals)))
    (list made deleted)))

(defun dc-arrays-judged (counts)
  ":ok when COUNTS, from dc-array-counts, shows at least one array made and all deleted."
  (destructuring-bind (made deleted) counts
    (if (and (plusp made) (= made deleted)) :ok (list :arrays-made made :deleted deleted))))

(define-object dropped-curve-across-seam-test (base-object)

  :computed-slots
  ((regression-test-data
    (cond ((and (wk-kernel) (dc-in-pieces-here?))
           (if (equal (plist-keys (the checks)) *dc-cases*)
               (the checks)
               (list :cases-out-of-step (plist-keys (the checks)))))
          (t (let ((answer (if (and (not (wk-kernel)) (wk-kernel-expected?)) :kernel-missing :ok)))
               (loop for key in *dc-cases* append (list key answer))))))

   (checks
    (let* ((kernel (wk-kernel))
           (wall (dc-wall kernel))
           (sixth (/ *ss-pi* 6))
           (clear (dc-on-wall kernel sixth (* 3 sixth)))
           (across (dc-on-wall kernel (- sixth) sixth))
           (backward (dc-on-wall kernel sixth (- sixth)))
           (clear-dropped (dc-dropped kernel clear wall))
           (across-dropped (dc-dropped kernel across wall))
           (backward-dropped (dc-dropped kernel backward wall)))
      (list
       :clear-of-seam-pieces (dc-count clear-dropped 1)
       :clear-of-seam-ends (let ((start (the-object clear-dropped start)) (end (the-object clear-dropped end)))
                             (if (and (< (3d-distance start (the-object clear start)) *dc-near*)
                                      (< (3d-distance end (the-object clear end)) *dc-near*))
                                 :ok
                                 (list :start start :end end)))
       :across-seam-pieces (dc-count across-dropped 2)
       :across-seam-ends (dc-ends across-dropped across)
       ;; the two pieces meet in space, on the seam, at opposite sides of the parameter domain
       :across-seam-meets-at-seam
       (let ((leaves (the-object across-dropped (3d-curves 0) end))
             (returns (the-object across-dropped (3d-curves 1) start))
             (leaves-u (get-x (the-object across-dropped (uv-curves 0) end)))
             (returns-u (get-x (the-object across-dropped (uv-curves 1) start))))
         (if (and (< (3d-distance leaves returns) *dc-near*)
                  (< (abs (get-y leaves)) *dc-near*)
                  (< (abs (- (get-x leaves) 5)) *dc-near*)
                  (ss-close? (abs (- leaves-u returns-u))
                             (- (the-object wall u-max) (the-object wall u-min))
                             *ss-curved*))
             :ok
             (list :leaves leaves :returns returns :leaves-u leaves-u :returns-u returns-u)))
       :across-seam-backward-pieces (dc-count backward-dropped 2)
       :across-seam-backward-ends (dc-ends backward-dropped backward)
       ;; no single uv curve can cross the seam: asking for one is refused in words
       :across-seam-single-uv-curve-refused
       (handler-case (progn (the-object across-dropped uv-curve control-points) :no-error)
         (error (condition)
           (if (search "pieces" (format nil "~a" condition)) :ok (format nil "~a" condition))))
       ;; the object itself is the whole curve, start to end
       :across-seam-is-a-curve
       (let ((start (the-object across-dropped start)) (end (the-object across-dropped end)))
         (if (and (< (3d-distance start (the-object across start)) *dc-near*)
                  (< (3d-distance end (the-object across end)) *dc-near*))
             :ok
             (list :start start :end end)))
       :stretch-array-deleted
       (dc-arrays-judged
        (dc-array-counts
         #'(lambda ()
             (the-object (dc-dropped kernel (dc-on-wall kernel sixth (* 3 sixth)) wall)
                         uv-curves number-of-elements))))
       :stretch-array-deleted-on-error
       (dc-arrays-judged
        (dc-array-counts
         #'(lambda ()
             (the-object (dc-dropped kernel (dc-on-wall kernel sixth (* 3 sixth)) wall)
                         uv-curves number-of-elements))
         :fail-reading? t)))))))

(register-test-definition 'dropped-curve-across-seam-test)
