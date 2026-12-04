;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; A brep with faces whose tessellation is empty says so.
;;
;; A trimmed-surface whose hole runs the way its island runs is not cut:
;; the kernel adds the hole to the face (a 4 by 4 square with a hole of
;; radius one half reports an area of 16.79 where 15.21 is right) and
;; tessellates it to nothing, with no error.  Until 2026-12-03 nothing
;; said so.  The brep's tessellation now warns.
;;
;; The test makes the same face twice, its hole clockwise and
;; counter-clockwise, and asks each for its tessellation.  It does not
;; hold which of the two the kernel cuts, which is the kernel's
;; convention and may differ from one release of it to another; it holds
;; that a tessellation is empty exactly when a warning was given
;; (:warned-when-empty), and that at least one of the two is a face with
;; triangles (:one-is-cut).
;;
;; As in smlib-solids-test: a process with no kernel with solids answers
;; :ok unasked, and one meant to have it and lacking it :kernel-missing.
;;

(defparameter *et-cases* '(:warned-when-empty :one-is-cut))

(defmacro et-with-kernel (&body body)
  "BODY's answer where a kernel writes files; elsewhere each of *et-cases*
with :ok, or with :kernel-missing where a kernel is expected."
  `(cond ((wk-kernel) (progn ,@body))
         (t (let ((answer (if (wk-kernel-expected?) :kernel-missing :ok)))
              (loop for key in *et-cases* append (list key answer))))))

(defun et-circle (center radius counter-clockwise?)
  "A closed curve through 65 points of a circle in the plane z = 0."
  (make-object 'fitted-curve
               :points (mapcar #'(lambda (n)
                                   (let ((angle (* (if counter-clockwise? 1 -1) 2 *ss-pi* (/ n 64))))
                                     (make-point (+ (get-x center) (* radius (cos angle)))
                                                 (+ (get-y center) (* radius (sin angle)))
                                                 0)))
                               (list-of-numbers 0 64))))

(defun et-tessellation (kernel hole-counter-clockwise?)
  "For a 4 by 4 square face with one round hole: how many points its
tessellation has, and whether asking for it gave a warning."
  (let* ((basis (make-object 'b-spline-surface :geometry-kernel kernel
                             :u-degree 1 :v-degree 1
                             :control-points (list (list (make-point 0 0 0) (make-point 4 0 0))
                                                   (list (make-point 0 4 0) (make-point 4 4 0)))))
         (island (make-object 'b-spline-curve :geometry-kernel kernel :degree 1
                              :control-points (list (make-point 0 0 0) (make-point 4 0 0)
                                                    (make-point 4 4 0) (make-point 0 4 0)
                                                    (make-point 0 0 0))))
         (face (make-object 'trimmed-surface :geometry-kernel kernel
                            :basis-surface basis
                            :island (list island)
                            :holes (list (et-circle (make-point 2 2 0) 1/2 hole-counter-clockwise?))))
         (warned? nil)
         (points (handler-bind ((warning #'(lambda (warning)
                                             (setq warned? t)
                                             (muffle-warning warning))))
                   (length (getf (the-object face brep (tessellation)) :3d-points)))))
    (list points warned?)))

(define-object empty-tessellation-test (base-object)

  :computed-slots
  ((regression-test-data
    (et-with-kernel
      (let ((answers (list (et-tessellation (wk-kernel) nil)
                           (et-tessellation (wk-kernel) t))))
        (list :warned-when-empty
              (if (every #'(lambda (answer)
                             (destructuring-bind (points warned?) answer
                               (eq (zerop points) warned?)))
                         answers)
                  :ok
                  (list :points-and-warned answers))
              :one-is-cut
              (if (some #'(lambda (answer) (plusp (first answer))) answers)
                  :ok
                  (list :points-and-warned answers))))))))

(register-test-definition 'empty-tessellation-test)
