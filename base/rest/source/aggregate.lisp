;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(defmacro the-element (&rest args)
  "Lisp Object [Macro]. Acts similarly to `the-object` for each element of an aggregate,
within the context of a `list-elements`, `append-elements`, `max-of-elements`,
`min-of-elements`, `sum-elements`, or a query operator (query operators are not
yet documented).

:arguments (args \"(&rest). Standard reference chain applicable to the element.\")"
  `(the-object %object% ,@args))

;; The classic answer to the question list-elements and its kin ask
;; (base/macros/source/kernel.lisp); the MOP kernel adds a method for its
;; own aggregate class.
(defmethod kernel-aggregate-p ((object t))
  (typep object 'quantification))

(defmacro list-elements (aggregate &optional expression filter)
  "List of GDL Objects [Macro]. Returns a listing of the elements of an aggregate, 
with an optional `the-element` expression and filter. If an expression is given,
the list of results from the expressions is returned. If no expression is given, a list
of the objects themselves is returned.

:arguments (aggregate \"GDL aggregate object. (e.g. from a `:sequence (:size ..)` `:object` specification).\")
:&optional (expression \"Expression using `the-element`. Similar to a `the-object` reference.\"
            filter     \"Function of one argument. Can be used to filter the result list.\")"
  (cond ((and expression filter)
         `(let ((%objects% (if (kernel-aggregate-p ,aggregate) (the-object ,aggregate :list-elements)
                             (the-object ,aggregate :children))))
            (mapcar #'(lambda(%object%) ,expression)
                    (remove-if-not #'(lambda(%object%) ,filter) %objects%))))
        (expression
         `(mapcar #'(lambda(%object%)
                      ,expression)
                  (if (kernel-aggregate-p ,aggregate) (the-object ,aggregate :list-elements)
                    (the-object ,aggregate :children))))
        (t `(if (kernel-aggregate-p ,aggregate) (the-object ,aggregate :list-elements)
              (the-object ,aggregate :children)))))

(defmacro le (&rest arguments) `(list-elements ,@arguments))

;;
;; FLAG -- rewrite the following without using apply so we don't risk
;;         hitting function argument limit.
;;



(defmacro append-elements (aggregate &optional expression filter)
  "List of Objects [Macro]. Returns an appended list of `expression` from each element of an aggregate, 
with an optional filter.

:arguments (aggregate \"GDL aggregate object. (e.g. from a `:sequence (:size ..)` `:object` specification).\")
:&optional (expression \"Expression using `the-element`. Similar to a `the-object` reference, which should return a list.\")"
  (unless expression (error "append-elements requires an expression keyword argument, using the-element.~%"))
  (let ((result '+result+ #+nil (gensym))  (value '+value+ #+nil (gensym)))
    `(let ((,result nil))
       (dolist (%object% (the-object ,aggregate :list-elements))
	 (let ((,value (copy-list ,expression)))
	   (let ((,value (funcall (or ,filter #'identity) ,value)))
	     (if (null ,result) 
		 (setq ,result ,value)
		 (nconc ,result ,value)))))
       ,result)))


#+nil
(defmacro append-elements (aggregate &optional expression filter)
  "List of Objects [Macro]. Returns an appended list of `expression` from each element of an aggregate, 
with an optional filter.

:arguments (aggregate \"GDL aggregate object. (e.g. from a `:sequence (:size ..)` `:object` specification).\")
:&optional (expression \"Expression using `the-element`. Similar to a `the-object` reference, which should return a list.\")"
  (cond ((and expression filter)
         `(let ((%objects% (the-object ,aggregate :list-elements)))
            (apply #'append
                   (mapcar #'(lambda(%object%) ,expression)
                           (remove-if-not #'(lambda(%object%) ,filter) %objects%)))))
        (expression
         `(apply #'append
                 (mapcar #'(lambda(%object%)
                             ,expression)
                         (the-object ,aggregate :list-elements))))
        (t (error "Macro append-elements requires an expression."))))


(defmacro max-of-elements (aggregate &optional expression filter)
  "Number [Macro]. Returns the maximum of `expression` from each element of an aggregate, 
with an optional filter.

:arguments (aggregate \"GDL aggregate object. (e.g. from a `:sequence (:size ..)` `:object` specification).\")
:&optional (expression \"Expression using `the-element`. Similar to a `the-object` reference, which should return a number.\")"
  (cond ((and expression filter)
         `(let ((%objects% (the-object ,aggregate :list-elements)))
            (apply #'max
                   (mapcar #'(lambda(%object%) ,expression)
                           (remove-if-not #'(lambda(%object%) ,filter) %objects%)))))
        (expression
         `(apply #'max
                 (mapcar #'(lambda(%object%)
                             ,expression)
                         (the-object ,aggregate :list-elements))))
        (t (error "Macro max-of-elements requires an expression."))))  

(defmacro min-of-elements (aggregate &optional expression filter)
  "Number [Macro]. Returns the minimum of `expression` from each element of an aggregate, 
with an optional filter.

:arguments (aggregate \"GDL aggregate object. (e.g. from a `:sequence (:size ..)` `:object` specification).\")
:&optional (expression \"Expression using `the-element`. Similar to a `the-object` reference, which should return a number.\")"
  (cond ((and expression filter)
         `(let ((%objects% (the-object ,aggregate :list-elements)))
            (apply #'min
                   (mapcar #'(lambda(%object%) ,expression)
                           (remove-if-not #'(lambda(%object%) ,filter) %objects%)))))
        (expression
         `(apply #'min
                 (mapcar #'(lambda(%object%)
                             ,expression)
                         (the-object ,aggregate :list-elements))))
        (t (error "Macro max-of-elements requires an expression."))))

(defmacro sum-elements (aggregate &optional expression filter)
  "Number [Macro]. Returns the sum of `expression` from each element of an aggregate, 
with an optional filter.

:arguments (aggregate \"GDL aggregate object. (e.g. from a `:sequence (:size ..)` `:object` specification).\")
:&optional (expression \"Expression using `the-element`. Similar to a `the-object` reference, which should return a number.\")"
  (cond ((and expression filter)
         `(let ((%objects% (the-object ,aggregate :list-elements)))
            (apply #'+
                   (mapcar #'(lambda(%object%) ,expression)
                           (remove-if-not #'(lambda(%object%) ,filter) %objects%)))))
        (expression
         `(apply #'+
                 (mapcar #'(lambda(%object%)
                             ,expression)
                         (the-object ,aggregate :list-elements))))
        (t (error "Macro sum-elements requires an expression."))))
