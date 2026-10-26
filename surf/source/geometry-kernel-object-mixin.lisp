;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object geometry-kernel-mixin ()

  :documentation (:description "This mixin provides the geometry kernel an object computes its geometry
with.  It trickles down: an object given a geometry-kernel passes it to every descendant that does not
say otherwise, through objects that do not use a kernel themselves.  Mix it into an assembly of your own
to choose the kernel for everything under it.")

  :input-slots
  (("Geometry kernel instance. The kernel that computes this object's native geometry (curves, surfaces,
breps). Defaults to the geometry-kernel of the nearest ancestor that has one, else to the global
<tt>*geometry-kernel*</tt>."
    geometry-kernel *geometry-kernel* :defaulting))

  :trickle-down-slots (geometry-kernel))


(define-object geometry-kernel-object-mixin (geometry-kernel-mixin)

  :documentation (:description "This mixin provides messages common to all NURBS-based objects whose underlying implementation
comes from a modular geometry kernel such as SMLib.")
  
  :input-slots ((from-iges? nil))
  
  :input-slots
  (
   ("List of integers. The IGES-compatible levels (layers) on which this object resides. GDL does not currently support writing
out multiple levels (layers) through the IGES writer ; only the first of these will be output if the object is exported with
the IGES output-format (please contact Genworks if you need all levels (layers) to be written out)."
    levels (get-levels (the geometry-kernel) self))
   
   ("Integer. The primary IGES-compatible level (layer) on which this object resides. Defaults to the first of the levels. This 
slot can be overridden in user code to specify a new layer which will be written out when this object is exported with the IGES
output-format."
    layer (first (the levels)))
   
   ("Integer. Synonym for the layer."
    iges-level (the layer))
   
   (color-hex (lookup-color (the color-decimal) :format :hex))

   
   ("Vector of three real numbers. The RGB color of this object as imported from an external format (e.g. IGES) or as specified in :display-controls. 
Defaults to the foreground color specified in <tt>*colors-default*</tt>. This message should not normally be overridden in user application code."
    color-decimal (let ((color (when (the from-iges?) (get-color (the geometry-kernel) self))))
                    (or color (multiple-value-bind (result found?) (lookup-color (getf (the display-controls) :color))
                                (when found? result))))))
  
  :computed-slots
  ((%line-vertex-indices% (let ((count -1))
                            (mapcar #'(lambda(line)
                                        (declare (ignore line))
                                        (list (incf count) (incf count)))
                                    (the %lines-to-draw%))))

   (%vertex-array% (append (flatten-lines (the %lines-to-draw%)) (flatten-curves (the %curves-to-draw%))))


   (%unique-id% (or (get-long (the geometry-kernel) self)
		    (let ((id (read-from-string (subseq (string (gensym)) 1))))
		      (format t "Setting object %unique-id% on-demand for object ~s.~%" self)
		      (set-long (the geometry-kernel) self id)
		      id)))))
   
   
