;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

(define-format raster (2d-output)
  ;; The raster pipeline renders to a temp PDF, shells out to
  ;; ghostscript, then copies the resulting image bytes to *stream*
  ;; with write-byte -- so the output file must be opened as a binary
  ;; stream. Override the text element-type inherited from 2d-output,
  ;; and suppress external-format (meaningless with a binary stream).
  :slots ((element-type '(unsigned-byte 8))
          (external-format nil)))

(define-format png (raster)
  :documentation (:author "David J Cooper Jr [Genworks]"
                  :description "PNG is Portable Network Graphics. Using PNG you can produce wireframe
renderings for geometric objects and text output with specified fonts and sizes"))


(define-format jpeg (raster)
  :documentation (:author "David J Cooper Jr [Genworks]"
                  :description "JPEG is a lossy format. Using JPEG you can produce wireframe
renderings for geometric objects and text output with specified fonts and sizes"))
