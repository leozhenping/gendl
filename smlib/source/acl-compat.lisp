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

(defun native-address (pointer)
  "The address POINTER names, as an integer wherever the Lisp can give one:
the key to use when native objects are counted or looked up by address.
tagged-pointer-address will not do for that on the CFFI Lisps, where it
answers the pointer object itself, and SBCL makes a fresh pointer object
for each foreign call's result: two of them to one address are not EQL."
  #+allegro (tagged-pointer-address pointer)
  #+(or lispworks cmu) pointer
  #-(or allegro lispworks cmu)
  (if (cffi:pointerp pointer) (cffi:pointer-address pointer) pointer))

;;
;; Finalization Queue System for SMP Thread Safety
;;
;; Allegro CL 11.0 runs a finalization with a :queue through two helpers it
;; looks up by name in the package "multiprocessing", spelled in lowercase:
;; one when the finalization is scheduled, one when the collector queues it.
;; An ANSI (case-insensitive upper) image knows that package as
;; "MULTIPROCESSING" and "MP" only, so there both lookups end in "NIL is
;; not a package": the first from schedule-finalization, the second from
;; any later gc.  A modern-mode image is not affected.  The lowercase name
;; is given to the package as a nickname, once, where it is missing; nothing
;; else about the package changes.
#+allegro
(eval-when (:load-toplevel :execute)
  (unless (find-package "multiprocessing")
    (let ((mp (find-package :mp)))
      (excl:without-package-locks
        (rename-package mp (package-name mp)
                        (adjoin "multiprocessing" (package-nicknames mp) :test #'string=))))))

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

;;
;; Native frees on the CFFI Lisps (SBCL, CCL, EGCL)
;;
;; A finalizer there must not hold the object it is for.  One that does
;; keeps the object reachable, so the object is never collected, the
;; finalizer never runs, and the native memory behind every curve,
;; surface and solid stays for the life of the process.  That is what
;; the closures here did until 2026-12-03: 60 MB of resident memory for
;; each thousand box-solids on SBCL, the Lisp heap flat.  The finalizer
;; keeps the pointer's address instead and FUNC gets a new pointer to it.
;;
;; Nor does the finalizer free anything itself.  It runs on whatever
;; thread the Lisp runs finalizers on, which may hold locks of the
;; Lisp's own (CCL calls termination functions holding its termination
;; lock, which a thread inside the kernel needs in order to register the
;; next finalizer), and a native free needs the kernel lock.  So it only
;; notes the free, under a small lock of its own, and the notes are
;; worked off under the kernel lock by free-pending-natives: at every
;; outermost entry to the kernel (install-kernel-lock, zzinit.lisp),
;; where no kernel call of any thread is under way, and whenever a
;; program calls it.  No thread is started for it.  Allegro CL does the
;; same with *smlib-free-queue* and its finalizer thread.
;;
(defvar *pending-frees* nil
  "Native frees noted by finalizers and not yet done: a list of (FUNC . ADDRESS),
ADDRESS nil for an object that was not a foreign pointer.  Changed only under
*pending-frees-lock*.")

(defvar *pending-frees-lock* (bt:make-lock "smlib pending frees"))

(defvar *natives-freed* 0
  "How many noted native frees free-pending-natives has done in this process.")

(defvar *native-free-failures* 0
  "How many noted native frees have signaled an error in free-pending-natives
in this process.  Each was reported with a warning and passed over.")

(defvar *in-kernel?* nil
  "True on a thread while it is inside a kernel call (install-kernel-lock).")

(defun note-pending-free (fobject func)
  "Register with the garbage collector that FUNC is to be called for FOBJECT
once FOBJECT is garbage.  The finalizer holds FOBJECT's address, never FOBJECT."
  #-(or allegro cmu lispworks)
  (let ((address (and (cffi:pointerp fobject) (cffi:pointer-address fobject))))
    (tg:finalize fobject #'(lambda ()
                             (bt:with-lock-held (*pending-frees-lock*)
                               (push (cons func address) *pending-frees*)))))
  #+(or allegro cmu lispworks) (declare (ignore fobject func))
  nil)

(defun free-pending-natives ()
  "Do the native frees that finalizers have noted, each under the kernel lock,
and answer how many were done.  Called at every outermost entry to the kernel;
a program that has dropped many solids and will not call the kernel again
soon may call it after a garbage collection.  On Allegro CL this works off
*smlib-free-queue*, as its finalizer thread does.

Each free stands alone.  One that signals an error is reported with a
warning, counted in *native-free-failures* and passed over (its native
object is not freed), and the rest are done; the answer and *natives-freed*
count the frees that were done.  If the call is left before all are tried
(a handler of that warning that transfers control, an interrupt), the
frees not yet tried are noted again for the next call.  Until 2026-12-05
the first error left every later free of the batch undone for good and
none of the batch counted."
  #+allegro (progn (free-smlib-queue) 0)
  #-allegro
  (let ((count 0))
    (when *pending-frees*
      (let ((jobs (bt:with-lock-held (*pending-frees-lock*)
                    (shiftf *pending-frees* nil))))
        (with-smlib-lock
          (unwind-protect
               (do () ((null jobs))
                 (let ((job (pop jobs)))
                   (handler-case
                       (progn
                         (funcall (car job)
                                  #-(or cmu lispworks) (and (cdr job) (cffi:make-pointer (cdr job)))
                                  #+(or cmu lispworks) (cdr job))
                         (incf count))
                     (error (condition)
                       (incf *native-free-failures*)
                       (warn "A native free signaled an error and was passed over; ~
                              its native object is not freed: ~a" condition)))))
            (incf *natives-freed* count)
            (when jobs
              (bt:with-lock-held (*pending-frees-lock*)
                (setq *pending-frees* (append *pending-frees* jobs))))))))
    count))

;; for foreign pointers with destructor functions
(defun finalize (fobject func)
  "Arrange for FUNC to be called on a pointer to what FOBJECT (a tagged foreign
pointer with a destructor) points to, once FOBJECT is garbage.  On Allegro
the finalizations go through *smlib-free-queue* and the finalizer thread; on
the CFFI Lisps through *pending-frees* (above).  Either way the free runs
under the kernel lock, since a native free must not run while another
thread is inside SMLib.

FOBJECT is the pointer object the caller goes on to keep: the free is done
when that object is collected, so a second pointer object to the same
address must not be what is kept instead."
  #+allegro (excl:schedule-finalization fobject func :queue *smlib-free-queue*)
  #+cmu
  (let ((addr (alien:alien-sap fobject)))
    (ext:finalize fobject #'(lambda () (funcall func addr))))
  #+lispworks
  (let ((object fobject))
    (tg:finalize fobject #'(lambda ()
                             (with-smlib-lock
                               (funcall func object)))))
  #-(or allegro cmu lispworks)
  (note-pending-free fobject func))


;;for other things
(defun finalize* (fobject func)
  "As FINALIZE, for objects that need not be tagged pointers.  On the CFFI
Lisps FUNC is called with a pointer to the same address when FOBJECT was a
foreign pointer, and with nil when it was anything else: the object itself
is gone by then."
  #+allegro (excl:schedule-finalization fobject func :queue *smlib-free-queue*)
  #+cmu (ext:finalize fobject func)
  #+lispworks
  (let ((object fobject))
    (tg:finalize fobject #'(lambda ()
                             (with-smlib-lock
                               (funcall func object)))))
  #-(or allegro cmu lispworks)
  (note-pending-free fobject func))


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
file call.  A caller that makes its kernel call in one place uses
with-file-name-cstring below, which gives the string back."
  (uffi:convert-to-cstring (namestring file-name)))

(defmacro with-file-name-cstring ((variable file-name) &body body)
  "Runs BODY with VARIABLE bound to a C string for FILE-NAME (a string or
pathname), for a kernel file call made inside BODY, and gives the C string
back when BODY is left, however it is left.  VARIABLE is good only inside
BODY: this is uffi:with-cstring used within its extent, where
file-name-cstring above answers a string that is never freed."
  `(uffi:with-cstring (,variable (namestring ,file-name))
     ,@body))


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
