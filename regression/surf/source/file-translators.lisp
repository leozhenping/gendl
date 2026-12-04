;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; A STEP or an IGES file asked of a geometry kernel that has no
;; translator for it (surf/source/methods.lisp, the methods on
;; vanilla-geometry-kernel; surf/source/formats.lisp,
;; check-step-assembly-writer).
;;
;; The step format hands every kernel the application protocol it is to
;; write (:step-ap).  The method that answers for a kernel with no STEP
;; translator did not take that keyword, so the write stopped with an
;; unknown keyword argument and never said what was missing; and the
;; assembly output stopped on the first assembly operation the kernel
;; lacks, or on an undefined function.  Each now signals
;; surf:no-file-translator, a condition of its own that carries the format
;; and the kernel and whose report says the kernel has no STEP translator.
;;
;; The cases answer :ok or what they got, with writers-kernel-test's
;; helpers.  A process whose kernel does have a STEP translator stands
;; aside (:ok unasked): what is tested is the error, not a translator.
;; The -solid cases write a solid of the kernel with solids and stand
;; aside, as that test's cases do, where there is no such kernel.
;;

(defun ft-step-translator? ()
  "True when this process has the function a STEP assembly is written
with, which comes with a kernel's STEP translator."
  (let ((symbol (and (find-package :smlib)
                     (find-symbol (symbol-name '#:write-hw-file-assembly) :smlib))))
    (and symbol (fboundp symbol) t)))

(defmacro ft-without-step-translator (&body body)
  `(if (ft-step-translator?) :ok (progn ,@body)))

(defun ft-no-translator (format thunk)
  ":ok when THUNK signals surf:no-file-translator for FORMAT (:step or
:iges), naming a kernel, with a report that says which translator is
missing; else what happened."
  (handler-case (list :no-error (funcall thunk))
    (surf:no-file-translator (condition)
      (let ((report (princ-to-string condition)))
        (cond ((not (eql (surf:no-file-translator-format condition) format))
               (list :format (surf:no-file-translator-format condition)))
              ((null (surf:no-file-translator-kernel condition)) :no-kernel)
              ((search (format nil "no ~a translator" (string-upcase format)) report) :ok)
              (t (list :report report)))))
    (error (condition) (list :another-error (princ-to-string condition)))))

(defun ft-step-text (object &key (step-ap :ap203) assembly?)
  "OBJECT's cad-output in the step format, as a string."
  (with-output-to-string (out)
    (with-format (step out :step-ap step-ap :assembly? assembly?)
      (write-the-object object cad-output))))


(define-object file-translators-test (base-object)

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (regression-test-data
    (list
     ;; The write that used to stop on the keyword.
     :step
     (ft-without-step-translator
       (ft-no-translator :step #'(lambda () (ft-step-text (the curve)))))
     :step-ap242
     (ft-without-step-translator
       (ft-no-translator :step
                        #'(lambda () (ft-step-text (the curve) :step-ap :ap242))))
     ;; The assembly output, entered by the tree and without one.
     :step-assembly-tree
     (ft-without-step-translator
       (ft-no-translator :step
                        #'(lambda ()
                            (with-output-to-string (out)
                              (with-format (step out :assembly? t)
                                (write-the cad-output-tree))))))
     :step-assembly
     (ft-without-step-translator
       (ft-no-translator :step
                        #'(lambda () (ft-step-text (the curve) :assembly? t))))
     ;; A solid of the kernel with solids, written as a tester wrote it.
     :step-solid
     (ft-without-step-translator
       (wk-with-kernel
         (ft-no-translator :step #'(lambda () (ft-step-text (the kernel-box))))))
     :step-solid-assembly
     (ft-without-step-translator
       (wk-with-kernel
         (ft-no-translator :step
                          #'(lambda ()
                              (with-output-to-string (out)
                                (with-format (step out :assembly? t)
                                  (write-the kernel-box cad-output-tree)))))))
     ;; IGES takes the keywords its format passes; its error is as plain.
     :iges
     (ft-without-step-translator
       (ft-no-translator :iges
                        #'(lambda ()
                            (with-output-to-string (out)
                              (with-format (iges out)
                                (write-the curve cad-output)))))))))

  :hidden-objects
  ((curve :type 'b-spline-curve
          :control-points (list (make-point 0 0 0) (make-point 1 2 0)
                                (make-point 3 2 1) (make-point 4 0 1)))
   (kernel-box :type 'box-solid
               :geometry-kernel (the kernel)
               :width 2 :length 3 :height 4)))

(register-test-definition 'file-translators-test)
