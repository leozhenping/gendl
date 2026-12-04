;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;
;;; The Batten geometry kernel: Gendl's surf objects on Batten, the portable
;;; Common Lisp port of NLib.  It implements the part of surf's
;;; geometry-kernel protocol that NLib carries -- NURBS curves and surfaces
;;; -- so those objects work on every implementation with no foreign
;;; library.  Breps, solids, booleans and intersections stay with the SMLib
;;; kernel; here they fall through to vanilla-geometry-kernel's errors.
;;;
;;; GDL's SMLib kernel answers the same protocol through NLib's C, and Batten
;;; is NLib bit for bit, so where both kernels call the same NLib routine
;;; they return the same numbers.  This file mirrors that kernel's
;;; conventions exactly (weights, sentinels, control points handed back
;;; unweighted) for that reason.
;;;
;;; A native curve or surface here is a batten:curve or batten:surface.
;;; There is no separate C++ ("iw") object: native-curve-iw is the curve.
;;;

(in-package :surf)

(defclass batten-geometry-kernel (vanilla-geometry-kernel) ()
  (:documentation "Geometry Kernel. Pure Common Lisp geometry kernel for Gendl NURBS curves and surfaces (`batten`, a bit-identical port of NLib)."))

(defvar *batten-geometry-kernel* (make-instance 'batten-geometry-kernel)
  "Geometry Kernel. Singleton `batten-geometry-kernel` instance passed as `:geometry-kernel` (e.g., `(make-object 'b-spline-curve :geometry-kernel *batten-geometry-kernel* ...)`) to compute NURBS on Batten regardless of `*geometry-kernel*`. Holds no mutable state.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(batten-geometry-kernel *batten-geometry-kernel*)))

(defmethod make-geometry-kernel ((type (eql :batten)) &key (in-memory t) (host nil) (login nil) (password nil))
  "Make Batten the global kernel, for every object not given another."
  (declare (ignore in-memory host login password))
  (setq *geometry-kernel* *batten-geometry-kernel*))

;;; Loaded into an image whose only kernel is the skeleton (or none yet),
;;; Batten becomes the global one, so free Gendl has NURBS curves and
;;; surfaces from the start; surf's initialize keeps a kernel already set.
;;; A real kernel already in place stays the global one -- and so does
;;; the kernel to come where an SMLib layer is loaded (GDL), even before
;;; its kernel exists: GDL builds its images with Batten loaded and the
;;; SMLib kernel not yet made, and a saved image must not start on Batten.
;;; There Batten is the alternate kernel, given to an object as its
;;; :geometry-kernel or made global with (make-geometry-kernel :batten).
;;; The SMLib layer is known by its kernel class, smlib::geometry-kernel:
;;; the smlib PACKAGE alone is no sign of it, since formats.lisp makes an
;;; empty one in every image.
(defun smlib-layer-loaded-p ()
  (let ((symbol (and (find-package :smlib)
                     (find-symbol (symbol-name '#:geometry-kernel) :smlib))))
    (and symbol (find-class symbol nil) t)))

(when (and (not (smlib-layer-loaded-p))
           (or (null *geometry-kernel*)
               (eq (class-of *geometry-kernel*) (find-class 'vanilla-geometry-kernel))))
  (setq *geometry-kernel* *batten-geometry-kernel*))

;;;
;;; Gendl points (simple vectors of doubles) <-> Batten points
;;; ((simple-array double-float (3)))
;;;

(defun %bk-point (point)
  "Batten point from a Gendl 3D point or vector."
  (batten:make-point (get-x point) (get-y point) (get-z point)))

(defun %bk-gdl-point (point)
  "Gendl 3D point from a Batten point, NLib's sentinels (+no-z+ and the like)
reading as 0, as the SMLib kernel's nlib-point-to-gdl does."
  (flet ((coord (x) (if (= (abs x) most-positive-double-float) 0 x)))
    (make-vector (coord (aref point 0)) (coord (aref point 1)) (coord (aref point 2)))))

(defun %bk-gdl-cpoint* (x y z w)
  "Gendl (x y z w) from a homogeneous control point, unweighted as the SMLib
kernel's nlib-cpoint-to-gdl does: +no-w+ reads as weight 1, sentinel
coordinates as 0, and a weighted point is multiplied by 1/w."
  (flet ((coord (x) (if (= (abs x) most-positive-double-float) 0 x)))
    (let ((w (if (= (abs w) most-positive-double-float) 1 w))
          (point (make-vector (coord x) (coord y) (coord z))))
      (when (/= w 1)
        (setq point (scalar*vector (/ 1 w) point)))
      (make-vector (get-x point) (get-y point) (get-z point) w))))

(defun %bk-gdl-cpoint (cpoints i)
  "%bk-gdl-cpoint* of row I of a Batten cpoint-array."
  (%bk-gdl-cpoint* (aref cpoints i 0) (aref cpoints i 1) (aref cpoints i 2) (aref cpoints i 3)))

(defun %bk-gdl-net-cpoint (net i j)
  "%bk-gdl-cpoint* of control point [I][J] of a Batten cpoint-net."
  (%bk-gdl-cpoint* (aref net i j 0) (aref net i j 1) (aref net i j 2) (aref net i j 3)))

(defmacro with-batten ((routine) &body body)
  "BODY, under C's float environment, with a Batten nurbs-error turned into a
Gendl error naming ROUTINE (as the SMLib kernel reports NLib's error codes)."
  `(handler-case (batten::with-c-float-environment ,@body)
     (batten:nurbs-error (e)
       (error "Failed in ~a: the NLib error was ~s (in ~s)."
              ',routine (batten:nurbs-error-code e) (batten:nurbs-error-routine e)))))

(defun %bk-parameterization (parameterization)
  "NLib's flag for a Gendl parameterization keyword (get-parameterization-flag)."
  (ecase parameterization
    (:uniform batten::+uniform+) (:chord-length batten::+chordlength+)
    (:centripetal batten::+centripetal+) (:inherited batten::+inherited+)))

(defun %bk-tolerance-flag (tolerance-type)
  (ecase tolerance-type (:absolute batten::+absolute+) (:relative batten::+relative+)))
