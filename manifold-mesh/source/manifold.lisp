;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :manifold-mesh)

;; The mesh boolean engine of geom-base (geom-base/mesh/source/
;; mesh-solid.lisp), done by Manifold (https://github.com/elalish/manifold,
;; Apache License 2.0) through its C binding, libmanifoldc.  Written to
;; the binding of the 3.5 releases, in which the caller allocates each
;; object (manifold_alloc_...) and hands the memory to the function that
;; fills it.
;;
;; Loading this file loads no foreign library.  The library is opened the
;; first time a boolean is asked for, by its usual name
;; (libmanifoldc.so.3 on Linux) or from *library-path*; the Gendl images
;; carry it (docker/build-build/build-manifold.sh).  Where it is absent
;; the boolean signals geom-base:mesh-boolean-error saying so, and
;; everything else works as before.
;;
;; One boolean is one call from Lisp's side: the operands' meshes are
;; copied out to foreign memory, the operation is done, the result is
;; copied back as Lisp vectors, and every foreign object is freed before
;; the call returns, however it ends.  Nothing foreign is kept in an
;; object or in a saved image.  The foreign functions are looked up by
;; name at each call, so compiled code holds no address either.
;;
;; Manifold takes a mesh only when it is closed and its triangles agree
;; which way they face (geom-base checks that first, and says what it
;; found), and what it returns is closed in the same sense.

(defparameter *library-path* nil
  "String, Pathname, or NIL. Explicit path to the Manifold C binding shared library (`libmanifoldc`), or `nil` to locate it by standard library search.")

(cffi:define-foreign-library manifoldc
  (:darwin (:or "libmanifoldc.3.dylib" "libmanifoldc.dylib"))
  (:windows (:or "manifoldc.dll" "libmanifoldc.dll"))
  (:unix (:or "libmanifoldc.so.3" "libmanifoldc.so"))
  (t (:default "libmanifoldc")))

(defvar *library* nil
  "The foreign library once it is open.")

(defvar *library-lock* (bordeaux-threads:make-lock "manifold library"))

(defun load-library ()
  "Boolean. Open the Manifold C binding (`libmanifoldc`) if not already open, returning true or signaling a foreign-loader error."
  (or (and *library* (cffi:foreign-library-loaded-p *library*))
      (bordeaux-threads:with-lock-held (*library-lock*)
        (or (and *library* (cffi:foreign-library-loaded-p *library*))
            (progn
              (setq *library* (cffi:load-foreign-library (or (and *library-path* (namestring *library-path*))
                                                             'manifoldc)))
              t)))))

(defun available? ()
  "Boolean. Return true when the Manifold C binding library (`libmanifoldc`) is open or can be opened."
  (and (ignore-errors (load-library)) t))

(defmacro without-float-traps (&body body)
  "BODY with the floating-point traps off, as C++ code expects them: the
library divides by zero and makes NaNs on its way to right answers, and a
Lisp that traps those would signal an arithmetic error from inside it."
  #+sbcl `(sb-int:with-float-traps-masked (:divide-by-zero :invalid :overflow :underflow :inexact)
            ,@body)
  #+ccl (let ((saved (gensym "FPU-MODE")))
          `(let ((,saved (ccl:get-fpu-mode)))
             (unwind-protect
                  (progn
                    (ccl:set-fpu-mode :overflow nil :underflow nil :division-by-zero nil
                                      :invalid nil :inexact nil)
                    ,@body)
               (apply #'ccl:set-fpu-mode ,saved))))
  #-(or sbcl ccl) `(progn ,@body))

(defmacro call (name return-type &rest arguments)
  "Call the library's function NAME: ARGUMENTS are a type and a value by
turns, as cffi:foreign-funcall takes them."
  `(cffi:foreign-funcall-pointer (function-pointer ,name) () ,@arguments ,return-type))

(defun function-pointer (name)
  (or (cffi:foreign-symbol-pointer name)
      (geom-base::mesh-boolean-error "the Manifold library has no function ~a: not a 3.5 release?" name)))

(defparameter *statuses*
  #("no error" "a vertex is not a finite number" "the mesh is not manifold"
    "a triangle names a vertex that is not there" "the properties have the wrong length"
    "the positions are missing" "the merge vectors differ in length"
    "a merge index is out of bounds" "a transform has the wrong length"
    "the run index has the wrong length" "the face ids have the wrong length"
    "the construction is not valid" "the result is too large" "the tangents are not valid"
    "the operation was cancelled")
  "Manifold's error codes in words, by number (ManifoldError, types.h).")

(defun status-text (status)
  (if (< -1 status (length *statuses*)) (aref *statuses* status) (format nil "error ~d" status)))

(defun make-manifold (mesh)
  "A foreign Manifold for MESH, a cons of vertices and triangles; the
caller deletes it.  Signals mesh-boolean-error when Manifold refuses the
mesh."
  (let* ((vertices (car mesh))
         (triangles (cdr mesh))
         (vertex-count (length vertices))
         (triangle-count (length triangles))
         (positions (cffi:foreign-alloc :double :count (max 1 (* 3 vertex-count))))
         (indices (cffi:foreign-alloc :uint64 :count (max 1 (* 3 triangle-count)))))
    (unwind-protect
         (progn
           (dotimes (v vertex-count)
             (let ((point (aref vertices v)))
               (dotimes (k 3)
                 (setf (cffi:mem-aref positions :double (+ (* 3 v) k))
                       (coerce (aref point k) 'double-float)))))
           (let ((index -1))
             (map nil #'(lambda (triangle)
                          (dolist (corner triangle)
                            (setf (cffi:mem-aref indices :uint64 (incf index)) corner)))
                  triangles))
           (let ((foreign-mesh (call "manifold_meshgl64" :pointer
                                     :pointer (call "manifold_alloc_meshgl64" :pointer)
                                     :pointer positions :size vertex-count :size 3
                                     :pointer indices :size triangle-count)))
             (unwind-protect
                  (let* ((manifold (call "manifold_of_meshgl64" :pointer
                                         :pointer (call "manifold_alloc_manifold" :pointer)
                                         :pointer foreign-mesh))
                         (status (call "manifold_status" :int :pointer manifold)))
                    (unless (zerop status)
                      (call "manifold_delete_manifold" :void :pointer manifold)
                      (geom-base::mesh-boolean-error "Manifold refused an operand: ~a." (status-text status)))
                    manifold)
               (call "manifold_delete_meshgl64" :void :pointer foreign-mesh))))
      (cffi:foreign-free positions)
      (cffi:foreign-free indices))))

(defun manifold-mesh (manifold)
  "MANIFOLD's surface as Lisp data.  Values: a vector of vertices (3D
points) and a vector of triangles (lists of three indices)."
  (let ((foreign-mesh (call "manifold_get_meshgl64" :pointer
                            :pointer (call "manifold_alloc_meshgl64" :pointer)
                            :pointer manifold)))
    (unwind-protect
         (let* ((vertex-count (call "manifold_meshgl64_num_vert" :size :pointer foreign-mesh))
                (property-count (call "manifold_meshgl64_num_prop" :size :pointer foreign-mesh))
                (triangle-count (call "manifold_meshgl64_num_tri" :size :pointer foreign-mesh))
                (positions (cffi:foreign-alloc :double :count (max 1 (* property-count vertex-count))))
                (indices (cffi:foreign-alloc :uint64 :count (max 1 (* 3 triangle-count))))
                (vertices (make-array vertex-count))
                (triangles (make-array triangle-count)))
           (unwind-protect
                (progn
                  (when (plusp vertex-count)
                    (call "manifold_meshgl64_vert_properties" :pointer :pointer positions :pointer foreign-mesh))
                  (when (plusp triangle-count)
                    (call "manifold_meshgl64_tri_verts" :pointer :pointer indices :pointer foreign-mesh))
                  (dotimes (v vertex-count)
                    (let ((base (* property-count v)))
                      (setf (aref vertices v)
                            (geom-base:make-point (cffi:mem-aref positions :double base)
                                                  (cffi:mem-aref positions :double (+ base 1))
                                                  (cffi:mem-aref positions :double (+ base 2))))))
                  (dotimes (i triangle-count)
                    (let ((base (* 3 i)))
                      (setf (aref triangles i)
                            (list (cffi:mem-aref indices :uint64 base)
                                  (cffi:mem-aref indices :uint64 (+ base 1))
                                  (cffi:mem-aref indices :uint64 (+ base 2))))))
                  (values vertices triangles))
             (cffi:foreign-free positions)
             (cffi:foreign-free indices)))
      (call "manifold_delete_meshgl64" :void :pointer foreign-mesh))))

(defun mesh-boolean (operation operands)
  "Vector and Vector (Values). Manifold boolean engine implementing `geom-base:*mesh-boolean-engine*`: performs OPERATION (`:union`, `:difference`, `:intersection`, or `:probe`) on OPERANDS and returns `(values vertices triangles)`. Each operand's meshes are unioned first, then combined according to OPERATION."
  (when (eq operation :probe)
    (return-from mesh-boolean (available?)))
  (handler-case (load-library)
    (error (condition)
      (geom-base::mesh-boolean-error "the Manifold library (libmanifoldc) could not be opened: ~a" condition)))
  (let ((code (ecase operation (:union 0) (:difference 1) (:intersection 2)))
        (live nil))
    (unwind-protect
         (without-float-traps
           (flet ((keep (manifold) (push manifold live) manifold))
           (flet ((combine (a b code)
                    (keep (call "manifold_boolean" :pointer
                                :pointer (call "manifold_alloc_manifold" :pointer)
                                :pointer a :pointer b :int code))))
             (let* ((bodies (mapcar #'(lambda (meshes)
                                        (reduce #'(lambda (a b) (combine a b 0))
                                                (mapcar #'(lambda (mesh) (keep (make-manifold mesh))) meshes)))
                                    operands))
                    (result (reduce #'(lambda (a b) (combine a b code)) bodies))
                    (status (call "manifold_status" :int :pointer result)))
               (unless (zerop status)
                 (geom-base::mesh-boolean-error "Manifold could not do the ~(~a~): ~a." operation (status-text status)))
               (manifold-mesh result)))))
      (dolist (manifold live)
        (call "manifold_delete_manifold" :void :pointer manifold)))))

(setq geom-base::*mesh-boolean-engine* 'mesh-boolean)
