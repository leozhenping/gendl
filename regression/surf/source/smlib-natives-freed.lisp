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
;;   :stacks-counted-once  one stacks registered for two owners through
;;                    two pointer objects to its address is counted as one
;;                    stacks with two owners.  SBCL makes a fresh pointer
;;                    object for each foreign call's result, and until
;;                    2026-12-05 the owners were counted by pointer object:
;;                    each owner then had a count of its own.
;;   :stacks-freed-once    and it is freed once, when the second owner
;;                    lets go, not once for each.
;;   :failed-free-others-run  of three frees noted, the second signaling
;;                    an error, the first and the third are done and
;;                    counted, and nothing is left noted.  Until 2026-12-05
;;                    the error left the third undone and none counted.
;;   :failed-free-reported    the failure is counted and reported with a
;;                    warning, not passed over in silence.
;;
;; The address the stacks cases use is not a stacks and not memory at all;
;; the two switches that make a free touch the kernel are bound off around
;; them, and the owners are kept for the life of the process so that no
;; finalizer ever releases it.
;;
;; A process without the kernel, a Lisp whose frees go another way
;; (Allegro CL's finalizer thread), and a program built on an smlib
;; system from before the count existed answer :ok for all unasked, as
;; smlib-solids-test does; one that is MEANT to have the kernel
;; (GENDL_SOLIDS) and lacks it answers :kernel-missing.  The stacks cases
;; and the failed-free cases each stand aside (:ok unasked) where the smlib
;; system is from before their own counts existed.
;;

(defparameter *nf-cases* '(:natives-freed :kept-solid
                           :stacks-counted-once :stacks-freed-once
                           :failed-free-others-run :failed-free-reported))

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

(defun nf-value (name)
  "The value of the smlib variable NAME, or nil where there is none."
  (let ((symbol (nf-symbol name)))
    (and symbol (boundp symbol) (symbol-value symbol))))

(defvar *nf-stacks-owners* nil
  "Every owner the stacks check has registered, kept for the life of the
process: an owner that became garbage would have its finalizer release an
address that was never a stacks.")

(defun nf-stacks-checks ()
  "Plist of the two stacks cases."
  (if (not (and (nf-symbol '#:*stacks-freed*) (boundp (nf-symbol '#:*stacks-freed*))
                (find-package :cffi)))
      (list :stacks-counted-once :ok :stacks-freed-once :ok)
      (let* ((make-pointer (find-symbol (string '#:make-pointer) (find-package :cffi)))
             ;; above any address a process has, and new for each run
             (address (+ (expt 2 62) (* 4096 (1+ (length *nf-stacks-owners*)))))
             (first (funcall make-pointer address))
             (second (funcall make-pointer address))
             (first-owner (list :stacks-check address 1))
             (second-owner (list :stacks-check address 2))
             (owners (nf-value '#:*stacks-owners*)))
        (push first-owner *nf-stacks-owners*)
        (push second-owner *nf-stacks-owners*)
        (progv (list (nf-symbol '#:*do-n_enurbs?*) (nf-symbol '#:*free-foreign-objects?*))
            (list nil nil)
          (let ((freed (nf-value '#:*stacks-freed*)))
            (funcall (nf-symbol '#:add-stacks) first-owner first)
            (funcall (nf-symbol '#:add-stacks) second-owner second)
            (let ((counted (gethash address owners)))
              (funcall (nf-symbol '#:release-stacks) first)
              (let ((freed-by-first (- (nf-value '#:*stacks-freed*) freed)))
                (funcall (nf-symbol '#:release-stacks) second)
                (let ((freed-by-both (- (nf-value '#:*stacks-freed*) freed))
                      (left (gethash address owners)))
                  (list :stacks-counted-once
                        (if (eql counted 2) :ok (list :owners-counted-at-the-address counted))
                        :stacks-freed-once
                        (if (and (= freed-by-first 0) (= freed-by-both 1) (null left))
                            :ok
                            (list :freed-by-first freed-by-first :freed-by-both freed-by-both
                                  :left left)))))))))))

(defun nf-failed-free-checks ()
  "Plist of the two failed-free cases."
  (if (not (and (nf-symbol '#:*native-free-failures*) (boundp (nf-symbol '#:*native-free-failures*))))
      (list :failed-free-others-run :ok :failed-free-reported :ok)
      (let* ((ran nil) (warned nil)
             (lock (nf-value '#:*pending-frees-lock*))
             (pending (nf-symbol '#:*pending-frees*))
             ;; the newest note is worked off first
             (jobs (list (cons #'(lambda (pointer) (declare (ignore pointer)) (push :first ran)) nil)
                         (cons #'(lambda (pointer) (declare (ignore pointer))
                                   (error "this free fails, for the test"))
                               nil)
                         (cons #'(lambda (pointer) (declare (ignore pointer)) (push :third ran)) nil)))
             (freed (nf-freed))
             (failures (nf-value '#:*native-free-failures*)))
        (bt:with-lock-held (lock)
          (dolist (job (reverse jobs)) (push job (symbol-value pending))))
        ;; A real free that a finalizer noted meanwhile is worked off by the
        ;; same call, so the counts are held to the three noted here from
        ;; below and to each other, not to exact figures.
        (let* ((answer (handler-bind ((warning #'(lambda (condition)
                                                   (push (format nil "~a" condition) warned)
                                                   (muffle-warning condition))))
                         (handler-case (funcall (nf-symbol '#:free-pending-natives))
                           (error (condition) (list :signaled (format nil "~a" condition))))))
               (counted (- (nf-freed) freed))
               (failed (- (nf-value '#:*native-free-failures*) failures))
               (left (count-if #'(lambda (job) (member job jobs)) (symbol-value pending)))
               (reported (count-if #'(lambda (text) (search "this free fails" text)) warned)))
          (list :failed-free-others-run
                (if (and (equal (reverse ran) '(:first :third))
                         (integerp answer) (>= answer 2) (= counted answer) (zerop left))
                    :ok
                    (list :ran (reverse ran) :answer answer :counted counted :left left))
                :failed-free-reported
                (if (and (>= failed 1) (= reported 1))
                    :ok
                    (list :failures failed :warnings warned)))))))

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
        (append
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
                     (list :volume volume :before before-drilled))))
         (nf-stacks-checks)
         (nf-failed-free-checks))))))

  :hidden-objects
  ((kept :type 'box-solid :geometry-kernel (the kernel)
         :width 20 :length 20 :height 10)
   (pin :type 'cylinder-solid :geometry-kernel (the kernel)
        :radius 3 :length 12
        :orientation (alignment :top (the (face-normal-vector :rear))))
   (drilled :type 'subtracted-solid :geometry-kernel (the kernel)
            :brep (the kept) :other-brep (the pin))))

(register-test-definition 'smlib-natives-freed-test)
