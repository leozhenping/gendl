;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(defun functions-section (name functions)
  (mapcar 
   #'(lambda(function)
       (let ((second (second (strip-strings function))))
         (etypecase second
           (list (uncached-function name function))
           (keyword (ecase second
                      ((:cached :cached-equalp) (cached-function name function :test 'equalp))
                      (:cached-=   (cached-function name function :test '=))
                      (:cached-eq  (cached-function name function :test 'eq))
                      (:cached-eql (cached-function name function :test 'eql))
                      (:cached-equal (cached-function name function :test 'equal)))))))
   functions))


(defun uncached-function (name function)
  (let* ((attr-remarks (message-strings function))
         (attr-sym (glisp:intern (symbol-name (message-symbol function)) :gdl-acc))
         (lambda-list (second (strip-strings function)))
         (body (rest (rest (strip-strings function))))
         (has-declare? (and (consp body)
                            (consp (first body))
                            (eql (first (first body)) 'declare))))
    `(progn
       ,@(remove 
          nil
          (list
           (when (and *compile-documentation-database?* attr-remarks)
             `(when *load-documentation-database?*
                (let ((ht (or (message-documentation (find-class ',name))
                              (setf (message-documentation (find-class ',name)) (make-hash-table)))))
                  (setf (gethash (make-keyword ',attr-sym) ht) ,attr-remarks))))
           (when *compile-source-code-database?*
             `(when *load-source-code-database?*
                (let ((ht (or (message-source (find-class ',name))
                              (setf (message-source (find-class ',name)) (make-hash-table)))))
                  (setf (gethash (make-keyword ',attr-sym) ht) ',(cons lambda-list body)))))
           
           
           
           `(defmethod ,(glisp:intern (symbol-name attr-sym) :gdl-slots) ((self ,name) &rest ,args-arg)
              (apply #'(lambda ,lambda-list
                         ,(if has-declare? (first body) `(declare))
                         
                         ,(when *compile-circular-reference-detection?*
                                `(when (and *run-with-circular-reference-detection?*
                                            (member (list self ',attr-sym) *till-now* :test #'equalp))
                                   (error "Circular reference detected")))
                         
                         (let ,(remove nil
                                       (list (when *compile-circular-reference-detection?*
                                               `(*till-now* (when *run-with-circular-reference-detection?*
                                                              (cons (list self ',attr-sym) *till-now*))))))
                           (block ,(make-keyword attr-sym) 
                             (let ((*error-on-not-handled?* t))
                               ,@(if has-declare? (rest body) body))))) ,args-arg))
           

           (when (and *compile-for-dgdl?* (not (string-equal (symbol-name name) "remote-object")))
             `(when (or (not (fboundp ',(glisp:intern attr-sym :gdl-slots)))
                        (not (find-method (symbol-function ',(glisp:intern attr-sym :gdl-slots))
                                          nil (list (find-class 'gdl-remote)) nil)))
                (defmethod ,(glisp:intern attr-sym :gdl-slots) ((,self-arg gdl-remote) &rest ,args-arg)
                  (the-object ,self-arg (send (:apply (cons ,(make-keyword (symbol-name attr-sym)) ,args-arg)))))))
           
           ;;
           ;; FLAG -- why is this needed?? 
           ;;
           `(when (or (not (fboundp ',(glisp:intern (symbol-name attr-sym) :gdl-slots)))
                      (not (find-method (symbol-function ',(glisp:intern (symbol-name attr-sym) :gdl-slots))
                                        nil (list (find-class 'gdl-basis)) nil)))
              (defmethod ,(glisp:intern (symbol-name attr-sym) :gdl-slots) ((,self-arg gdl-basis) &rest ,args-arg)
                ;;(declare (ignore ,args-arg))
                (let ((,parent-arg (the-object ,self-arg %parent%)))
                  (if (or (null ,parent-arg) ,args-arg) (not-handled ,self-arg ,(make-keyword attr-sym) ,args-arg)
                      (,(glisp:intern (symbol-name attr-sym) :gdl-inputs) 
                        ,parent-arg (the-object ,self-arg :%name%) ,self-arg))))))))))



(defun cached-function (name function &key (test #'eql))
  (let* ((attr-remarks (message-strings function))
         (attr-sym (glisp:intern (symbol-name (message-symbol function)) :gdl-acc))
         (lambda-list (third (strip-strings function)))
         (body (rest (rest (rest (strip-strings function)))))
         (has-declare? (and (consp body)
                            (consp (first body))
                            (eql (first (first body)) 'declare))))
    
    `(progn
       ,@(remove 
          nil
          (list
           (when (and *compile-documentation-database?* attr-remarks)
             `(when *load-documentation-database?*
                (let ((ht (or (message-documentation (find-class ',name))
                              (setf (message-documentation (find-class ',name)) (make-hash-table)))))
                  (setf (gethash (make-keyword ',attr-sym) ht) ,attr-remarks))))
           (when *compile-source-code-database?*
             `(when *load-source-code-database?*
                (let ((ht (or (message-source (find-class ',name))
                              (setf (message-source (find-class ',name)) (make-hash-table)))))
                  (setf (gethash (make-keyword ',attr-sym) ht) ',(cons lambda-list body)))))
           
           ;;
           ;; The cache table is the value of the message's gdl-acc slot,
           ;; demanded through with-dependency-tracking like any computed
           ;; slot: the table is made, invalidated and recorded for its
           ;; callers by the same code as a slot, structural
           ;; thread-safety included.  What the body reads is recorded
           ;; against the whole message, so any change empties the
           ;; table.  The table itself must take concurrent use: CCL's
           ;; tables do by default; SBCL's, EGCL's and ECL's must be made
           ;; synchronized (EGCL's spec leaves concurrent use of an
           ;; unsynchronized table undefined, and four reader threads
           ;; read back wrong values from one; on ECL three of four
           ;; reader threads signalled, in every run).
           ;; Two threads missing on the same key both compute it, and
           ;; the last store stands.  All the values are kept and
           ;; returned, as an uncached function returns them.
           ;;
           (let ((table '+table+) (value '+value+) (found? '+found?+)
                 (key (ecase test
                        ((eql eq =)
                         (let ((parameters (remove-if #'(lambda(item) (member item lambda-list-keywords))
                                                      (subseq lambda-list 0 (position '&aux lambda-list)))))
                           (when (or (rest parameters) (intersection lambda-list '(&rest &key &body)))
                             (error "~s in ~s keys its cache with ~s on its first argument alone,
but its lambda list ~s takes more than one argument. Use :cached
(equalp on the whole argument list) or :cached-equal."
                                    (make-keyword attr-sym) name test lambda-list)))
                         `(first ,args-arg))
                        ((equalp equal) args-arg))))
             `(defmethod ,(glisp:intern (symbol-name attr-sym) :gdl-slots) ((self ,name) &rest ,args-arg)
                (let ((,table (with-dependency-tracking (,attr-sym)
                                ;; = is no hash-table test; equalp
                                ;; compares numbers by =.
                                (make-hash-table :test ',(if (eql test '=) 'equalp test)
                                                 #+(or sbcl egcl ecl dotcl) :synchronized #+(or sbcl egcl ecl dotcl) t))))
                  (multiple-value-bind (,value ,found?) (gethash ,key ,table)
                    (values-list
                     (if ,found? ,value
                         (setf (gethash ,key ,table)
                               (let ,(remove nil (list (when *compile-dependency-tracking?*
                                                         `(*notify-cons* (when *run-with-dependency-tracking?*
                                                                           (list self ',attr-sym))))))
                                 (multiple-value-list
                                  (apply #'(lambda ,lambda-list
                                             ,(if has-declare? (first body) `(declare))
                                             (block ,(make-keyword attr-sym)
                                               (let ((*error-on-not-handled?* t))
                                                 ,@(if has-declare? (rest body) body)))) ,args-arg)))))))))))))))
