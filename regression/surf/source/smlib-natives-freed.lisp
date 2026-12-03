;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; The native memory of a solid is given back once the solid is garbage.
;;
;; Until 2026-12-03 it never was on SBCL and CCL: the finalizer the smlib
;; system registered for each native pointer held that pointer, so the
;; pointer was never collected and its finalizer never ran.  A thousand
;; box-solids cost 60 MB of resident memory that no garbage collection
;; returned, the Lisp heap staying flat.
;;
;; What is tested, on the Lisps where the frees are noted by finalizers
;; and worked off by smlib::free-pending-natives (SBCL and CCL):
;;
;;   :natives-freed   solids are built and dropped, the garbage collector
;;                    is run, and the kernel's count of native frees done
;;                    goes up by at least half the number of solids
;;                    dropped.  Half, not all: a conservative collector
;;                    may keep a few alive from the stack, and the count
;;                    is taken as soon as that many are in.
;;   :kept-solid      a solid held throughout, and a boolean of it, give
;;                    the same volume after all that as before: nothing
;;                    still in use was freed.
;;
;; A process without the kernel, a Lisp whose frees go another way
;; (Allegro CL's finalizer thread), and a program built on an smlib
;; system from before the count existed answer :ok for both unasked, as
;; smlib-solids-test does; one that is MEANT to have the kernel
;; (GENDL_SOLIDS) and lacks it answers :kernel-missing.
;;

(defparameter *nf-cases* '(:natives-freed :kept-solid))

(defparameter *nf-solids* 200
  "How many solids the test builds and drops.")

(defun nf-symbol (name)
  "The symbol NAME of the smlib package, or nil."
  (let ((package (find-package :smlib)))
    (and package (find-symbol (string name) package))))

(defun nf-judged-here? ()
  "True where native frees are noted by finalizers and counted."
  (and #+(or sbcl ccl) t #-(or sbcl ccl) nil
       (let ((count (nf-symbol '#:*natives-freed*))
             (free (nf-symbol '#:free-pending-natives)))
         (and count (boundp count) free (fboundp free)))))

(defun nf-freed () (symbol-value (nf-symbol '#:*natives-freed*)))

(defun nf-collect ()
  "One full garbage collection, then the frees its finalizers noted."
  (let ((gc (find-symbol (string '#:gc) (find-package :trivial-garbage))))
    (funcall gc :full t))
  (sleep 0.1)
  (funcall (nf-symbol '#:free-pending-natives)))

(defun nf-build-and-drop (kernel count)
  "Build COUNT box-solids on KERNEL, ask each its native solid, keep none."
  (dotimes (n count)
    (the-object (make-object 'box-solid :geometry-kernel kernel
                             :width (+ 1 n) :length 2 :height 3)
                %native-brep%)))

(define-object smlib-natives-freed-test (base-object)

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (regression-test-data
    (cond ((and (wk-kernel) (nf-judged-here?)) (the checks))
          (t (let ((answer (if (and (not (wk-kernel)) (wk-kernel-expected?)) :kernel-missing :ok)))
               (loop for key in *nf-cases* append (list key answer))))))

   (checks
    (let* ((before-volume (the kept volume))
           (before-drilled (the drilled volume))
           (start (nf-freed)))
      (nf-build-and-drop (the kernel) *nf-solids*)
      ;; Finalizers run when the Lisp gets to them: collect until enough
      ;; frees are in, for at most about ten seconds.
      (do ((tries 0 (1+ tries)))
          ((or (>= (- (nf-freed) start) (floor *nf-solids* 2)) (>= tries 40)))
        (nf-collect))
      (let ((freed (- (nf-freed) start)))
        (list :natives-freed
              (if (>= freed (floor *nf-solids* 2))
                  :ok
                  (list :freed freed :of *nf-solids*))
              :kept-solid
              ;; asked afresh of the kernel, not read from the slots' caches
              (let ((volume (the-object (make-object 'subtracted-solid :geometry-kernel (the kernel)
                                                     :brep (the kept) :other-brep (the pin))
                                        volume)))
                (if (and (= (the kept volume) before-volume)
                         (<= (abs (- volume before-drilled)) (* 1d-9 before-drilled)))
                    :ok
                    (list :volume volume :before before-drilled))))))))

  :hidden-objects
  ((kept :type 'box-solid :geometry-kernel (the kernel)
         :width 20 :length 20 :height 10)
   (pin :type 'cylinder-solid :geometry-kernel (the kernel)
        :radius 3 :length 12
        :orientation (alignment :top (the (face-normal-vector :rear))))
   (drilled :type 'subtracted-solid :geometry-kernel (the kernel)
            :brep (the kept) :other-brep (the pin))))

(register-test-definition 'smlib-natives-freed-test)
