;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; The operator's switch: GENDL_SOLIDS=none in the environment keeps a
;; process off the kernel with solids though that kernel's library is
;; there (smlib/source/initialize.lisp).
;;
;; start-gendl! reaches the switch through the smlib system's initialize.
;; The test calls that function itself, with the variable set and the
;; global kernel bound to nothing around the call, so the kernel this
;; process really runs on is not touched; the variable is put back.
;;
;; Answers :ok or what it got, as writers-kernel-test does (its helpers
;; are used here).  Where the smlib system is not loaded there is no
;; switch to test, and every case answers :ok unasked.
;;

(defun ss-smlib-function (name)
  "The function NAME of the smlib system, or nil where it is not loaded."
  (let* ((package (find-package :smlib))
         (symbol (and package (find-symbol (symbol-name name) package))))
    (and symbol (fboundp symbol) (symbol-function symbol))))

(defun ss-call-with-solids (value thunk)
  "THUNK's answer with GENDL_SOLIDS set to VALUE, and the variable put back."
  (let ((was (uiop:getenv "GENDL_SOLIDS")))
    (unwind-protect
         (progn (setf (uiop:getenv "GENDL_SOLIDS") value)
                (funcall thunk))
      (setf (uiop:getenv "GENDL_SOLIDS") (or was "")))))

(defmacro ss-with-solids ((value) &body body)
  `(ss-call-with-solids ,value #'(lambda () ,@body)))


(define-object solids-switch-test (base-object)

  :computed-slots
  ((regression-test-data
    (let ((initialize (ss-smlib-function '#:initialize))
          (switched-off? (ss-smlib-function '#:solids-switched-off?)))
      (if (not (and initialize switched-off?))
          (list :answers-nil :ok :batten-global :ok :solid-refused :ok :values :ok)
          (list
           ;; initialize answers nil: no kernel was made.
           :answers-nil
           (ss-with-solids ("none")
             (let ((*geometry-kernel* nil))
               (wk-ok (null (funcall initialize)))))
           ;; The global kernel is Batten afterwards.
           :batten-global
           (ss-with-solids ("none")
             (let ((*geometry-kernel* nil))
               (funcall initialize)
               (wk-ok (eq *geometry-kernel* *batten-geometry-kernel*))))
           ;; A solid asked of it stops with the kernel's own error.
           :solid-refused
           (ss-with-solids ("none")
             (let ((*geometry-kernel* nil))
               (funcall initialize)
               (wk-error-saying
                "Don't know how to make brep"
                #'(lambda ()
                    (the-object (make-object 'box-solid :width 1 :length 2 :height 3) volume)))))
           ;; What counts as off, in either case; what does not.
           :values
           (wk-ok (and (every #'(lambda (value) (ss-with-solids (value) (funcall switched-off?)))
                              '("none" "NONE" "false" "0" "nil"))
                       (notany #'(lambda (value) (ss-with-solids (value) (funcall switched-off?)))
                               '("" "smlib" "yes"))))))))))

(register-test-definition 'solids-switch-test)
