;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; Which geometry kernel writes a file, and what happens to a brep that
;; meets another kernel (surf/source/kernel-natives.lisp: writing-kernel,
;; kernel-native-brep).
;;
;; One file is written by one kernel, and it is the kernel of the objects
;; written when that kernel writes files, not whichever is global.  The
;; cases bind the global kernel to Batten around a write of objects that
;; are on the kernel with solids, which is the arrangement that used to
;; stop with "Don't know how to ...".
;;
;; The test judges for itself and answers :ok or what it got, as
;; mesh-booleans-test does.  The first cases need no kernel with solids.
;; The rest need one that writes files (the SMLib kernel of the smlib
;; system); a process without one answers :ok for them unasked, so one
;; seed serves both.  A place that is MEANT to have that kernel says so in
;; its environment (GENDL_SOLIDS, which the Gendl images set to "smlib"),
;; and there a missing kernel is the failure :kernel-missing.
;;

(defun wk-kernel ()
  "A kernel of this process that writes files, or nil: the global one, else
the smlib system's own."
  (flet ((writes? (kernel) (and kernel (surf:kernel-writes-files-p kernel) kernel)))
    (or (writes? *geometry-kernel*)
        (let ((symbol (and (find-package :smlib)
                           (find-symbol (symbol-name '#:*smlib-geometry-kernel*) :smlib))))
          (and symbol (boundp symbol) (writes? (symbol-value symbol)))))))

(defun wk-kernel-expected? ()
  (let ((said (ignore-errors (uiop:getenv "GENDL_SOLIDS"))))
    (and said (plusp (length said)) (not (member said '("false" "none" "0" "nil") :test #'string-equal)))))

(defmacro wk-with-kernel (&body body)
  "BODY's answer where a kernel writes files; :ok where there is none and
none is expected; :kernel-missing where one is expected."
  `(cond ((wk-kernel) (progn ,@body))
         ((wk-kernel-expected?) :kernel-missing)
         (t :ok)))

(defun wk-ok (value)
  (if value :ok (list :got value)))

(defun wk-error-saying (text thunk)
  ":ok when THUNK signals an error whose report holds TEXT, else what happened."
  (handler-case (list :no-error (funcall thunk))
    (error (condition)
      (let ((report (princ-to-string condition)))
        (if (search text report) :ok (list :another-error report))))))

(defun wk-native-text (&rest objects)
  "OBJECTS written together in the kernel's native format, as a string."
  (with-output-to-string (out)
    (with-format (native out)
      (dolist (object objects) (write-the-object object cad-output)))))


(define-object writers-kernel-test (base-object)

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (regression-test-data
    (list
     ;; Nothing to write, or only objects whose kernel does not write
     ;; files: the global kernel writes, as it always has.
     :no-objects (wk-ok (eq (surf:writing-kernel nil) *geometry-kernel*))
     :batten-objects (wk-ok (eq (surf:writing-kernel (list (the batten-curve))) *geometry-kernel*))
     ;; A solid asked of a kernel without solids: the error says what to do.
     :remedy (wk-error-saying "SMLib kernel" #'(lambda () (the batten-box volume)))

     ;; The objects' own kernel, whatever is global.
     :own-kernel
     (wk-with-kernel
       (let ((*geometry-kernel* *batten-geometry-kernel*))
         (wk-ok (eq (surf:writing-kernel (list (the batten-curve) (the kernel-curve) (the kernel-box)))
                    (the kernel)))))
     ;; The same file comes out under another global kernel.
     :same-file
     (wk-with-kernel
       (let ((plain (wk-native-text (the kernel-curve) (the kernel-box)))
             (other (let ((*geometry-kernel* *batten-geometry-kernel*))
                      (wk-native-text (the kernel-curve) (the kernel-box)))))
         (cond ((zerop (length plain)) :nothing-written)
               ((string= plain other) :ok)
               (t :differs))))
     ;; A curve of another kernel in the same file is taken across; the
     ;; file holds one curve more.
     :curve-taken-across
     (wk-with-kernel
       (let ((one (wk-native-text (the kernel-curve)))
             (two (let ((*geometry-kernel* *batten-geometry-kernel*))
                    (wk-native-text (the kernel-curve) (the batten-curve)))))
         (wk-ok (> (length two) (length one) 0))))
     ;; A brep used by an object on a kernel of another class is refused
     ;; by name, not handed over.
     :brep-refused
     (wk-with-kernel
       (wk-error-saying "not converted" #'(lambda () (the mixed volume))))
     :brep-refused-natively
     (wk-with-kernel
       (wk-error-saying "not converted"
                        #'(lambda () (surf:kernel-native-brep *batten-geometry-kernel* (the kernel-box))))))))

  :hidden-objects
  ((batten-curve :type 'b-spline-curve
                 :geometry-kernel *batten-geometry-kernel*
                 :control-points (list (make-point 0 0 0) (make-point 1 2 0)
                                       (make-point 3 2 1) (make-point 4 0 1)))
   (batten-box :type 'box-solid
               :geometry-kernel *batten-geometry-kernel*
               :width 2 :length 3 :height 4)
   (kernel-curve :type 'b-spline-curve
                 :geometry-kernel (the kernel)
                 :control-points (list (make-point 0 0 0) (make-point 1 2 0)
                                       (make-point 3 2 1) (make-point 4 0 1)))
   (kernel-box :type 'box-solid
               :geometry-kernel (the kernel)
               :width 2 :length 3 :height 4)
   (kernel-pin :type 'box-solid
               :geometry-kernel (the kernel)
               :width 1 :length 1 :height 6)
   ;; an object on Batten given breps of the other kernel
   (mixed :type 'subtracted-solid
          :geometry-kernel *batten-geometry-kernel*
          :brep (the kernel-box) :other-brep (the kernel-pin))))

(register-test-definition 'writers-kernel-test)
