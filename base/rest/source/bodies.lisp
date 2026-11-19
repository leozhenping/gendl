;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(defun instantiate-part-on-demand (self self-type attr-sym)
  (let ((current-object (previous-value self attr-sym)))
    (if current-object
        (prog1 (change-class current-object self-type) 
          (unless (eql attr-sym 'gdl-acc::root-object-object)
            ;; The kernel's own change, made while the child is being
            ;; demanded: not one of the application's to be counted.
            (let ((*set-inside-computation-exempt?* t))
              (the-object current-object (update! :replace-bashed-values? nil)))))
      (make-object-internal self-type 
                            :%name% (list attr-sym nil t) 
                            :%parent% (list self nil t) 
                            :%root% (gdl-acc::%root% self)))))



(defun chase-up-trickle-down (slot-symbol self args)
  (let ((keyword (symbol-keyword slot-symbol)))
    (let ((parent (the-object self parent)))
      ;;
      ;; FLAG -- make sure 'args' below is correct - it was removed in 1590 p002.lisp (which is now gone). 
      ;;
      (if (null parent) (not-handled self keyword args)
          (let ((result
                 (let (*error-on-not-handled?*)
                   (funcall (symbol-function (glisp:intern slot-symbol :gdl-inputs)) parent (the %name%) self))))
            (if (eql result 'gdl-rule:%not-handled%)
                (let ((result
                       (let (*error-on-not-handled?*)
                         (cond (;;(member keyword (the-object parent %trickle-down-slots%))
                                (gethash keyword (the-object parent %trickle-down-slots%))
                                (apply (symbol-function slot-symbol) parent args))
                               (t (apply (symbol-function (glisp:intern slot-symbol :gdl-trickle-downs)) parent args))))))
                  (if (eql result 'gdl-rule:%not-handled%) (not-handled self keyword args) result))
                result))))))


(defun trickle-down-basis (self slot args)
  (let ((keyword (symbol-keyword slot)))
    (let (*error-on-not-handled?* (parent (the parent)))
      (cond ((null parent) (not-handled self keyword args))
            (;;(member keyword (the-object parent %trickle-down-slots%))
             (gethash keyword (the-object parent %trickle-down-slots%))
             (apply (symbol-function (glisp:intern slot :gdl-slots)) parent args))
            (t (apply (symbol-function (glisp:intern slot :gdl-trickle-downs)) parent args))))))
