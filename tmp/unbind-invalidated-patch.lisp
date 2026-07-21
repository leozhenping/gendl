;;;; Hot-patch: %unbind-dependent-slots% writing the 1-element list
;;;; invalidated marker.  [gornskew 2026-07-20]

(in-package :gdl)

(defun %unbind-dependent-slots% (object slot &key updating?)
  (let ((current (gethash (list object slot) *unbound-slots*)))
    (unless current
      (setf (gethash (list object slot) *unbound-slots*) t)
      (if (slot-exists-p object slot)
          (let ((slot-value (slot-value object slot)))
            (when (not (eq (first (ensure-list slot-value)) 'gdl-rule:%unbound%))
              (when (and *eager-setting-enabled?* (null (second slot-value)))
                (push (list object slot) *leaf-resets*))

              (let ((list-or-hash (second slot-value)))
                (if (listp list-or-hash)
                    (mapc #'(lambda(notify-cons)
                              (destructuring-bind (node . messages) notify-cons
                                (mapc #'(lambda(message) 
                                          (%unbind-dependent-slots% node message 
                                                                    :updating? updating?)) 
                                      messages))) list-or-hash)
                    (maphash #'(lambda(node messages)
                                 (mapc #'(lambda(message) 
                                           (%unbind-dependent-slots%  node message 
                                                                      :updating? updating?)) 
                                       messages)) list-or-hash)))
              
              (if (third slot-value)
                  (setf (second (slot-value object slot)) nil)
                  (setf (slot-value object slot) 
                        (if (and (not (the-object object remember-children?))
                                 (or updating? (not *remember-previous-slot-values?*)))
                            (list 'gdl-rule::%unbound%) ;; [gornskew 2026-07-20] 1-elt list = invalidated (vs bare symbol = virgin); transparent to all (first (ensure-list ...)) readers
                            (list 'gdl-rule::%unbound% nil nil (first (slot-value object slot))))))))
          (when (and (find-class 'gdl-remote nil) (typep object 'gdl-remote))
            (the-object object (unbind-remote-slot slot)))))))
