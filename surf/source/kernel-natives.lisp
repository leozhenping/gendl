;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;
;;; Natives across kernels.  Each object computes its native curve or surface
;;; on its own geometry-kernel; an object on another kernel that uses it asks
;;; through kernel-native-curve and friends, which hand back the native as
;;; that kernel sees it -- the same one when the kernels agree, else a copy
;;; made through the b-spline data (exact for a non-rational curve or surface;
;;; a rational one is re-weighted, so a point may move in its last bit).
;;; Copies are kept on the producing object until its native changes.
;;;

(in-package :surf)

(defparameter *convert-natives-across-kernels?* t
  "Boolean. When true (the default), a native curve or surface used by an
object on a different geometry kernel from the one that made it is converted
to that kernel.  When nil, such a use is an error instead.  Read when the
using object computes, so set it before making the objects it should govern.")

(defun same-kernel-p (kernel-1 kernel-2)
  "True when natives of KERNEL-1 serve KERNEL-2 as they are."
  (or (eq kernel-1 kernel-2) (eq (class-of kernel-1) (class-of kernel-2))))

(defun %object-kernel (object)
  (if (typep object 'geometry-kernel-mixin) (the-object object geometry-kernel) *geometry-kernel*))

(defun %cross-kernel (object kernel what)
  (unless *convert-natives-across-kernels?*
    (error "~s computes its ~a on ~s, but is used by an object on ~s, and
*convert-natives-across-kernels?* is nil." object what (%object-kernel object) kernel)))

(defun %cached-conversion (object kernel what thunk)
  (let ((cache (and (or (typep object 'curve) (typep object 'surface))
                    (the-object object %native-conversions%))))
    (if cache
        (let ((key (cons (class-of kernel) what)))
          (or (gethash key cache) (setf (gethash key cache) (funcall thunk))))
        (funcall thunk))))

(defgeneric convert-native-curve (to-kernel from-kernel native)
  (:documentation "NATIVE, a curve of FROM-KERNEL, as a curve of TO-KERNEL.")
  (:method (to-kernel from-kernel native)
    (multiple-value-bind (control-points weights knots degree)
        (get-curve-b-spline-data from-kernel native)
      (make-b-spline-curve to-kernel control-points (mapcar #'to-double-float weights) degree knots))))

(defgeneric convert-native-surface (to-kernel from-kernel native)
  (:documentation "NATIVE, a surface of FROM-KERNEL, as a surface of TO-KERNEL.")
  (:method (to-kernel from-kernel native)
    (multiple-value-bind (control-points weights u-knots v-knots u-degree v-degree)
        (get-surface-b-spline-data from-kernel native)
      (make-b-spline-surface to-kernel control-points
                             (mapcar #'(lambda (row) (mapcar #'to-double-float row)) weights)
                             u-degree u-knots v-degree v-knots))))

(defun kernel-native-curve (kernel object)
  "OBJECT's native curve as KERNEL sees it."
  (let ((own (%object-kernel object)))
    (if (same-kernel-p own kernel)
        (the-object object native-curve)
        (progn (%cross-kernel object kernel "native curve")
               (%cached-conversion object kernel :curve
                                   #'(lambda () (convert-native-curve kernel own (the-object object native-curve))))))))

(defun kernel-native-curve-iw (kernel object)
  "OBJECT's native-curve-iw as KERNEL sees it."
  (let ((own (%object-kernel object)))
    (if (same-kernel-p own kernel)
        (the-object object native-curve-iw)
        (progn (%cross-kernel object kernel "native curve")
               (%cached-conversion object kernel :curve-iw
                                   #'(lambda () (make-b-spline-curve* kernel (kernel-native-curve kernel object))))))))

(defun kernel-native-surface (kernel object)
  "OBJECT's native surface as KERNEL sees it."
  (let ((own (%object-kernel object)))
    (if (same-kernel-p own kernel)
        (the-object object native-surface)
        (progn (%cross-kernel object kernel "native surface")
               (%cached-conversion object kernel :surface
                                   #'(lambda () (convert-native-surface kernel own (the-object object native-surface))))))))

(defun kernel-native-surface-iw (kernel object)
  "OBJECT's native-surface-iw as KERNEL sees it."
  (let ((own (%object-kernel object)))
    (if (same-kernel-p own kernel)
        (the-object object native-surface-iw)
        (progn (%cross-kernel object kernel "native surface")
               (%cached-conversion object kernel :surface-iw
                                   #'(lambda () (make-b-spline-surface* kernel (kernel-native-surface kernel object))))))))

;;;
;;; Breps do not convert.  A brep is its kernel's own structure, with no
;;; neutral data to rebuild it from, so one used by an object on a kernel of
;;; another class is refused by name: its native is never handed to a kernel
;;; that did not make it.
;;;

(defun kernel-native-brep (kernel object)
  "OBJECT's native brep for KERNEL: the brep itself when OBJECT's kernel is
of KERNEL's class, and an error otherwise."
  (let ((own (%object-kernel object)))
    (if (same-kernel-p own kernel)
        (the-object object %native-brep%)
        (error "~s has a brep of ~s, and is used by an object on ~s.
Breps are not converted from one geometry kernel to another: give both
objects the same :geometry-kernel." object own kernel))))

(defun same-kernel-brep (kernel object)
  "OBJECT, which has a brep, when KERNEL can take that brep as it is; an
error otherwise (kernel-native-brep's)."
  (kernel-native-brep kernel object)
  object)

;;;
;;; The kernel that writes a file.  One file is written by one kernel.
;;;

(defparameter *file-writing-kernel-classes* nil
  "Names of the geometry kernel classes whose kernels write curves, surfaces
and breps to files: their own format, and IGES or STEP where they have
translators.  A kernel's system adds its class when it is loaded.  A list,
and not a generic function on the kernel: a kernel may run every one of its
generic functions under a lock (the smlib kernel does), and asking whether a
kernel writes files must not wait for that lock.")

(defun kernel-writes-files-p (kernel)
  "True when KERNEL writes files: its class is one of
*file-writing-kernel-classes*."
  (and (some #'(lambda (class) (typep kernel class)) *file-writing-kernel-classes*) t))

(defun writing-kernel (objects)
  "The geometry kernel that writes OBJECTS to one file: the kernel the
objects themselves compute on, when it writes files (the first of theirs
that does), and otherwise the global one.  Either way the writing kernel
takes curves and surfaces of other kernels through kernel-native-curve and
its kin; an object with a brep of a kernel of another class is refused,
since breps do not convert.  OBJECTS that name no kernel (a point, an
object from outside surf) are passed over."
  (let* ((objects (remove-if-not #'(lambda (object) (typep object 'geometry-kernel-mixin))
                                 (ensure-list objects)))
         (kernel (or (some #'(lambda (object)
                               (let ((own (the-object object geometry-kernel)))
                                 (and (kernel-writes-files-p own) own)))
                           objects)
                     *geometry-kernel*)))
    (dolist (object objects kernel)
      (when (and (or (typep object 'brep) (typep object 'face) (typep object 'trimmed-surface))
                 (not (same-kernel-p (the-object object geometry-kernel) kernel)))
        (error "~s has a brep of ~s, and its file is being written by ~s.
Breps are not converted from one geometry kernel to another: write it to a
file of its own, or give the objects one :geometry-kernel."
               object (the-object object geometry-kernel) kernel)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*convert-natives-across-kernels?* kernel-native-curve kernel-native-curve-iw
            kernel-native-surface kernel-native-surface-iw convert-native-curve convert-native-surface
            kernel-native-brep *file-writing-kernel-classes* kernel-writes-files-p writing-kernel)))
