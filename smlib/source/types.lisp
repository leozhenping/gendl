;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

;;
;; From datastr.h
;;

(uffi:def-foreign-type c-integer :long)

(uffi:def-foreign-type index 'c-integer)

(uffi:def-foreign-type flag :short)

(uffi:def-foreign-type c-boolean 'c-integer)

#-cmu
(uffi:def-foreign-type void :void)
#+cmu
(uffi:def-foreign-type void :char)

#-cmu
(uffi:def-foreign-type x-void :void)
#+cmu
(uffi:def-foreign-type x-void :char)

(uffi:def-foreign-type enumtype :int) 

(uffi:def-foreign-type matrixtype :int)

(uffi:def-foreign-type file :int)

(uffi:def-foreign-type c-real :double)

(uffi:def-foreign-type x-degree :short)
(uffi:def-foreign-type parameter c-real)


(uffi:def-struct cpoint
    (x c-real) 
  (y c-real) 
  (z c-real) 
  (w c-real))
  
(uffi:def-struct point
    (x c-real) 
  (y c-real) 
  (z c-real))


(uffi:def-struct minmaxbox
    (xl c-real)
  (xr c-real)
  (yb c-real)
  (yt c-real)
  (zn c-real)
  (zf c-real))


(uffi:def-foreign-type cvector cpoint)

(uffi:def-foreign-type x-vector point)

(uffi:def-foreign-type nl_point point)

(uffi:def-array-pointer cpoint-array cpoint)
(def-array-pointer-ref cpoint-array-ref cpoint-array)

(uffi:def-array-pointer cpoint-array-2d cpoint-array-ref)
(def-array-pointer-ref cpoint-array-2d-ref cpoint-array-2d)

(uffi:def-array-pointer double-array :double)
(def-array-pointer-ref double-array-ref double-array)

(uffi:def-array-pointer double-array-2d double-array-ref)
(def-array-pointer-ref double-array-2d-ref double-array-2d)

(uffi:def-array-pointer point-array point)
(def-array-pointer-ref point-array-ref point-array)

(uffi:def-array-pointer point-array-2d point-array-ref)
(def-array-pointer-ref point-array-2d-ref point-array-2d)

(uffi:def-struct cpolygon
    (n index)
  (pw cpoint-array-ref))  

(uffi:def-struct cnet
    (n index)
  (m index)
  (pw cpoint-array-2d-ref))

(uffi:def-struct knotvector
    (m index)
  (u double-array-ref))


(uffi:def-struct nurbs-curve
    (pol (* cpolygon))
  (p x-degree)
  (knt (* knotvector)))

(uffi:def-struct nurbs-surface
    (net (* cnet))
  (p x-degree)
  (q x-degree)
  (knu (* knotvector))
  (knv (* knotvector)))

(uffi:def-array-pointer nurbs-array (* nurbs-curve))

(uffi:def-array-pointer curve-array nurbs-curve)

(def-array-pointer-ref nurbs-array-ref nurbs-array)

(uffi:def-array-pointer surface-array (* nurbs-surface))



(uffi:def-struct stacks
	(MemPool (* void))
	(f1d (* void))	
        (f2d (* void))
        (i1d (* void))
        (i2d (* void))
        (i3d (* void))
        (r1d (* void))
        (r2d (* void))
        (r3d (* void))
        (r4d (* void))
        (p1d (* void))
        (p2d (* void))
        (p3d (* void))
        (p4d (* void))
        (c1d (* void))
        (c2d (* void))
        (c3d (* void))
        (c4d (* void))
        (cur (* void))
        (cu2 (* void))
        (cu3 (* void))
        (cu4 (* void))
        (sur (* void))
        (vol (* void))
        (su2 (* void))
        (su3 (* void))
        (pol (* void))
        (ppl (* void))
        (pp2 (* void))
        (net (* void))
        (msh (* void))
        (knt (* void))
        (kn2 (* void))
        (cvl (* void))
        (svl (* void))
        (vvl (* void))
        (cfn (* void))
        (cf2 (* void))
        (sfn (* void))
        (sf2 (* void))
        (sf3 (* void))
        (ima (* void))
        (rma (* void))
        (pma (* void))
        (cma (* void)))




#+nil
(uffi:def-struct stacks
    (f1d (* void))
  (f2d (* void))
  (i1d (* void))
  (i2d (* void))
  (i3d (* void))
  (r1d (* void))
  (r2d (* void))
  (r3d (* void))
  (r4d (* void))
  (p1d (* void))
  (p2d (* void))
  (p3d (* void))
  (c1d (* void))
  (c2d (* void))
  (c3d (* void))
  (cur (* void))
  (cu2 (* void))
  (cu3 (* void))
  (cu4 (* void))
  (sur (* void))
  (su2 (* void))
  (su3 (* void))
  (pol (* void))
  (net (* void))
  (knt (* void))
  (kn2 (* void))
  (cvl (* void))
  (svl (* void))
  (cfn (* void))
  (cf2 (* void))
  (sfn (* void))
  (sf2 (* void))
  (sf3 (* void))
  (ima (* void))
  (rma (* void))
  (pma (* void))
  (cma (* void))
  )



(uffi:def-foreign-type void-function (* void))
