;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :cl-user)

(defpackage :manifold-mesh
  (:use :common-lisp)
  (:documentation "Boolean operations on closed triangle meshes, done by the
Manifold library through its C binding; the engine behind geom-base's
united-mesh, subtracted-mesh and intersected-mesh.")
  (:export #:mesh-boolean
           #:available?
           #:load-library
           #:*library-path*))
