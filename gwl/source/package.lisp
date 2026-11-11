(in-package :common-lisp-user)

;;
;; FLAG -- clean out symbol dependencies of (:net.aserve :net.aserve.client :net.uri :net.html.generator :cl-who)
;;

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package (list :gwl :net.aserve :net.aserve.client :net.uri :net.html.generator :cl-who) :gwl))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro gwl:define-package (name &rest args)
    `(gdl:define-package ,name 
	 (:shadow #:define-package)
       (:use :gwl :net.aserve :net.aserve.client :net.uri :net.html.generator :cl-who)
       ,@args)))

(gwl:define-package :gwl-user)

;;
;; Because every gwl:define-package package uses aserve's packages
;; wholesale (the FLAG above), a DEFUN in such a package whose name is
;; one of their exports does not make a new function: it replaces
;; aserve's, for every caller in the image (BASE64-ENCODE, 2026-11-04 to
;; 11-11).  This records each exported aserve function as it stands
;; before any gwl code has run; the regression test
;; aserve-functions-unreplaced (regression/gwl/source/aserve-functions-intact.lisp)
;; compares it with what the image holds once Gendl has loaded.  A
;; DEFVAR, so reloading this file does not bless a replacement made since.
;;
(defvar gwl::*aserve-functions-at-load*
  (let ((result nil))
    (dolist (name '(:net.aserve :net.aserve.client :net.uri :net.html.generator)
                  (nreverse result))
      (let ((package (find-package name)))
        (when package
          (do-external-symbols (symbol package)
            (when (and (eq (symbol-package symbol) package)
                       (fboundp symbol)
                       (not (macro-function symbol))
                       (not (special-operator-p symbol)))
              (push (cons symbol (symbol-function symbol)) result))))))))

