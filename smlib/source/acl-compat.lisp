;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

(defun tag-pointer (pointer type)
  #+allegro (ff:make-foreign-pointer :foreign-address pointer :foreign-type type)
  #-allegro (declare (ignore type))
  #-allegro pointer)

(defun foreign-pointer? (maybe-tagged-pointer)
  #+allegro (ff:foreign-pointer-p maybe-tagged-pointer)
  #+(or lispworks cmu) (declare (ignore maybe-tagged-pointer))
  #+(or lispworks cmu) nil
  ;; CFFI pointers (cffi-uffi-compat) on SBCL, CCL and EGCL.
  #-(or allegro lispworks cmu) (cffi:pointerp maybe-tagged-pointer))

(defun tagged-pointer-address (tagged-pointer)
  #+allegro (typecase tagged-pointer
              (integer tagged-pointer)
              (otherwise (ff:foreign-pointer-address tagged-pointer)))
  ;; Everywhere else the pointer object is what the foreign calls take.
  #-allegro tagged-pointer)

;;
;; Finalization Queue System for SMP Thread Safety
;;
(defparameter *smlib-free-queue* #+allegro (make-instance 'mp:queue) #-allegro nil)
(defparameter *smlib-finalizer-sleep-time* 5)

(defun free-smlib-queue ()
  "Process all pending finalizations from the queue, each under the kernel lock:
a native free must not run while another thread is inside SMLib."
  #+allegro
  (do ((finalization (mp:dequeue *smlib-free-queue* :wait 0 :empty-queue-result nil)
                     (mp:dequeue *smlib-free-queue* :wait 0 :empty-queue-result nil)))
      ((null finalization))
    (with-smlib-lock (excl:call-finalizer finalization))))

(defun start-smlib-finalizer ()
  "Start background thread to process finalization queue"
  #+allegro
  (mp:process-run-function
   "smlib-finalizer"
   #'(lambda()
       (loop
         (free-smlib-queue)
         (sleep *smlib-finalizer-sleep-time*)))))

;; for foreign pointers with destructor functions
(defun finalize (fobject func)
  "Arrange for FUNC to be called on FOBJECT (a tagged foreign pointer with a
destructor) once it is garbage.  On Allegro the finalizations go through
*smlib-free-queue* and the finalizer thread; elsewhere trivial-garbage runs
them under the kernel lock, since a native free must not run while another
thread is inside SMLib."
  #+allegro (excl:schedule-finalization fobject func :queue *smlib-free-queue*)
  #+cmu
  (let ((addr (alien:alien-sap fobject)))
    (ext:finalize fobject #'(lambda () (funcall func addr))))
  #-(or allegro cmu)
  (let ((object fobject))
    (tg:finalize fobject #'(lambda ()
                             (with-smlib-lock
                               (funcall func object))))))


;;for other things
(defun finalize* (fobject func)
  "As FINALIZE, for objects that are not tagged pointers."
  #+allegro (excl:schedule-finalization fobject func :queue *smlib-free-queue*)
  #+cmu (ext:finalize fobject func)
  #-(or allegro cmu)
  (let ((object fobject))
    (tg:finalize fobject #'(lambda ()
                             (with-smlib-lock
                               (funcall func object))))))


(defun null-pointer-p (ptr)
  #+allegro (and (numberp ptr) (zerop ptr))
  #+lispworks (fli:null-pointer-p ptr)
  #+cmu (zerop (sys:sap-int (alien:alien-sap ptr)))
  #-(or allegro lispworks cmu) (or (null ptr) (and (cffi:pointerp ptr) (cffi:null-pointer-p ptr))))


(defun file-name-cstring (file-name)
  "A C string for FILE-NAME (a string or pathname) for the kernel's file calls.
Those calls used to take (uffi:with-cstring (f file-name) f) -- the foreign
string returned out of its own extent: on Allegro excl:with-native-string's
buffer, which happened to survive, and on the CFFI Lisps a freed pointer
(every IGES, STEP and native read failed with IwStatus 1001).  UFFI's
def-function passes :cstring arguments with :strings-convert nil on Allegro
too, so a raw Lisp string there is NOT a C string (nine segmentation
faults in the file-reading regression tests).  convert-to-cstring
is the right call on every Lisp -- excl:string-to-native on Allegro, a CFFI
foreign string elsewhere -- allocated and never freed: a few dozen bytes per
file call."
  (uffi:convert-to-cstring (namestring file-name)))


(defun same-native-pointer? (a b)
  "True when A and B name the same native object.  EQUALP serves on Allegro,
where a pointer is an integer or a tagged structure with one; on the CFFI
Lisps SBCL's pointers are fresh objects per call that EQUALP cannot match,
so compare addresses."
  #+(or allegro lispworks cmu) (equalp a b)
  #-(or allegro lispworks cmu)
  (if (and (cffi:pointerp a) (cffi:pointerp b)) (cffi:pointer-eq a b) (equalp a b)))


;;debugging aid
(defun examine-curve (native-curve)
  (uffi:with-cast-pointer (curve native-curve 'nurbs-curve)
    (let ((pol (uffi:get-slot-value curve 'nurbs-curve 'pol))
          (p (uffi:get-slot-value curve 'nurbs-curve 'p))
          (knt (uffi:get-slot-value curve 'nurbs-curve 'knt)))
      (when (/= p -1)
        (let ((knt-m (uffi:get-slot-value knt 'knotvector 'm))
              (knt-u (uffi:get-slot-value knt 'knotvector 'u))
              (pol-n (uffi:get-slot-value pol 'cpolygon 'n))
              (pol-pw (uffi:get-slot-value pol 'cpolygon 'pw))
              (knt-us)
              (pol-pws))
          (dotimes (i (1+ knt-m))
            (push (uffi:with-cast-pointer (knt knt-u ':double) (uffi:deref-array knt 'double-array i)) knt-us))
          (dotimes (i (1+ pol-n))
            (push (uffi:with-cast-pointer (pw pol-pw 'cpoint) (nlib-cpoint-to-gdl (uffi:deref-array pw 'cpoint-array i))) pol-pws))
          (list p
                (list knt-m (reverse knt-us))
                (list pol-n (reverse pol-pws))))))))

;;debugging aid
(defun examine-surface (native-surface)
  (uffi:with-cast-pointer (surface native-surface 'nurbs-surface)
    (let ((net (uffi:get-slot-value surface 'nurbs-surface 'net))
          (p (uffi:get-slot-value surface 'nurbs-surface 'p))
          (q (uffi:get-slot-value surface 'nurbs-surface 'q))
          (knu (uffi:get-slot-value surface 'nurbs-surface 'knu))
          (knv (uffi:get-slot-value surface 'nurbs-surface 'knv)))
      (let ((knu-m (if (null-pointer-p knu) -1 (uffi:get-slot-value knu 'knotvector 'm)))
            (knu-u (if (null-pointer-p knu) -1 (uffi:get-slot-value knu 'knotvector 'u)))
            (knv-m (if (null-pointer-p knv) -1 (uffi:get-slot-value knv 'knotvector 'm)))
            (knv-u (if (null-pointer-p knv) -1 (uffi:get-slot-value knv 'knotvector 'u)))
            (net-m (if (null-pointer-p net) -1 (uffi:get-slot-value net 'cnet 'm)))
            (net-n (if (null-pointer-p net) -1 (uffi:get-slot-value net 'cnet 'n)))
            (net-pw (if (null-pointer-p net) -1 (uffi:get-slot-value net 'cnet 'pw)))
            (knu-us)
            (knv-us)
            (net-pws))
        (dotimes (i (1+ knu-m))
          (push (uffi:with-cast-pointer (knu knu-u ':double) (uffi:deref-array knu 'double-array i)) knu-us))
        (dotimes (i (1+ knv-m))
          (push (uffi:with-cast-pointer (knv knv-u ':double) (uffi:deref-array knv 'double-array i)) knv-us))
        (dotimes (m (1+ net-m))
          (dotimes (n (1+ net-n))
            (push (nlib-cpoint-to-gdl (uffi:deref-array (uffi:with-cast-pointer (pw net-pw '(* cpoint)) (uffi:deref-array pw 'cpoint-array-2d n)) 'cpoint-array m)) net-pws)))
        (list p q
              (list knu-m (reverse knu-us))
              (list knv-m (reverse knv-us))
              (list net-m net-n (reverse net-pws)))))))
