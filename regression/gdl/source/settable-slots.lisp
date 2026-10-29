;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; The settable-slot bookkeeping behind set-slot!'s "not settable"
;;; check and restore-all-defaults!: a leaf's %settable-slots% table is
;;; the union of the :settable declarations up its class precedence
;;; list (gdl-rule::%settable-slot-list%, cached per class in
;;; settable-cache), less the leaf's own non-settable messages, and it
;;; is a cached computed slot of each INSTANCE.  The scenes below pin
;;; how that table follows the class through the ways a running image
;;; changes: an amendment of an ancestor with live instances, an
;;; amendment that adds a settable to a mixin, a mixin added by
;;; amending the leaf, a stale amendment fasl (compiled before the
;;; mixin gained a settable: the 2026-10-26 define-object-amendment
;;; rewrite, which on earlier images dropped the newer settable from
;;; the class's lists), a define-object redefinition of the mixin, and
;;; the File->Open shape of a GWL application: every remembered slot
;;; restored with restore-slot-default!, then set again.
;;;
;;; Since 2026-10-29 the table is the CLASS's (settable-table in the
;;; metaclass, read through an uncached slot), so an instance made
;;; before a definition gains a settable sees it too (the
;;; :old-instance-* entries record that); and set-slot! on a message
;;; that is not settable is refused by default (non-settable-slot, a
;;; continuable error), counted in *non-settable-sets* and handed to
;;; *non-settable-set-hook*, or with *override-non-settables?* t warned
;;; about and done, as every build before that date did by default.
;;; Every input is settable since the same day (the MAP's rule; before,
;;; only required inputs and :settable slots were), so the table names
;;; the plain input mode too.  One behaviour is recorded as it is:
;;; restore-all-defaults! resets only what the table names, so an
;;; overridden set of a computed slot keeps its value.  Written
;;; 2026-10-29 while chasing "not settable" warnings in a 1599
;;; production log.

(defun ss-has-keys (object keys)
  "Plist: each of KEYS and whether OBJECT's %settable-slots% table names it."
  (let ((table (the-object object %settable-slots%)))
    (mapcan #'(lambda (key) (list key (and (gethash key table) t))) keys)))

(defun ss-set (object slot value)
  "Set SLOT of OBJECT to VALUE: :ok, :not-settable (the warning was signalled) or :error."
  (let ((status :ok))
    (handler-bind ((warning #'(lambda (c)
                                (when (search "not settable" (format nil "~a" c))
                                  (setq status :not-settable))
                                (muffle-warning c))))
      (handler-case (the-object object (set-slot! slot value :warn-on-non-toplevel? nil))
        (error () (setq status :error))))
    status))

(defun ss-set-with (override object slot value)
  "ss-set under *override-non-settables?* bound to OVERRIDE."
  (let ((*override-non-settables?* override))
    (ss-set object slot value)))

(defun ss-value (object message)
  (handler-case (the-object object (evaluate message))
    (error () :missing)))

(defun ss-define-mixin (&rest extra-computed-slots)
  (eval `(define-object ss-mixin (ss-base)
           :input-slots ((mode "add")           ; a plain input: settable since 2026-10-29
                         (shape "lines" :settable)
                         (template nil))
           :computed-slots ((history (list (the template)) :settable)
                            (points (lastcar (the history)))
                            ,@extra-computed-slots))))

(defun settable-slots-results ()
  (eval '(define-object ss-base () :computed-slots ((base-c 0 :settable))))
  (ss-define-mixin)
  (eval '(define-object ss-leaf (ss-mixin)
          :input-slots ((width 10 :settable))
          :computed-slots ((own-c 1 :settable))))
  ;; a leaf that declares an inherited settable as a plain computed slot
  (eval '(define-object ss-shadow (ss-mixin) :computed-slots ((history (list :fixed)))))
  (eval '(define-object ss-assembly () :objects ((sk :type 'ss-leaf :template :tpl))))
  (let* ((old (make-object 'ss-leaf :template :tpl))
         (hook-saw nil)
         (results
           (list :mixin-propagation
                 (ss-has-keys old '(:base-c :history :shape :width :own-c :mode))
                 :set-inherited-settable (ss-set old :history '(:tpl :a))
                 :set-plain-input (ss-set old :mode "move")
                 ;; the policy on a computed slot: refused by default, warned and
                 ;; done with override; counted and reported to the hook either way
                 :set-non-settable
                 (let ((*non-settable-set-hook*
                         (lambda (object slot value action)
                           (declare (ignore object value))
                           (push (list slot action) hook-saw))))
                   (list :refused (ss-set-with nil old :points '(:pinned))
                         :overridden (ss-set-with t old :points '(:pinned))
                         :value-after (ss-value old :points)
                         :hook-saw (reverse hook-saw)
                         :counted (let ((entry (assoc (cons 'ss-leaf :points) (non-settable-sets) :test #'equal)))
                                    (and entry (>= (cdr entry) 2)))))
                 :shadowing-leaf (ss-has-keys (make-object 'ss-shadow) '(:history :shape)))))
    ;; 1. the grandparent amended while instances live with filled tables
    (eval '(define-object-amendment ss-base () :functions ((ss-probe () :probed))))
    (let ((new (make-object 'ss-leaf :template :tpl)))
      (setq results
            (append results
                    (list :ancestor-amended
                          (list :old-instance-answers (ss-value old :ss-probe)
                                :new-instance-answers (ss-value new :ss-probe)
                                :old-instance-table (ss-has-keys old '(:base-c :history))
                                :new-instance-table (ss-has-keys new '(:base-c :history))
                                :old-instance-set (ss-set old :history '(:tpl :b))
                                :new-instance-set (ss-set new :history '(:tpl :c)))))))
    ;; 2. the mixin amended with a new settable
    (eval '(define-object-amendment ss-mixin () :computed-slots ((h2 (list :h2) :settable))))
    (let ((new (make-object 'ss-leaf :template :tpl)))
      (setq results
            (append results
                    (list :mixin-amended-with-settable
                          (list :new-instance-table (ss-has-keys new '(:h2 :history))
                                :new-instance-set (ss-set new :h2 '(:set))
                                :new-instance-value (ss-value new :h2)
                                ;; an instance made before the amendment reads the class's table too
                                :old-instance-table (ss-has-keys old '(:h2 :history))
                                :old-instance-set (ss-set old :h2 '(:old))
                                :old-instance-value (ss-value old :h2))))))
    ;; 3. a mixin added by amending the leaf
    (eval '(define-object ss-mixin2 () :input-slots ((s2 "s2" :settable))))
    (eval '(define-object-amendment ss-leaf (ss-mixin2)))
    (let ((new (make-object 'ss-leaf :template :tpl)))
      (setq results
            (append results
                    (list :leaf-amended-with-mixin
                          (list :table (ss-has-keys new '(:s2 :h2 :history :own-c))
                                :set (ss-set new :s2 "set")
                                :value (ss-value new :s2)
                                :probe-still-answers (ss-value new :ss-probe)
                                :direct-supers (glisp:direct-superclass-names (find-class 'ss-leaf)))))))
    ;; 4. a stale amendment: expanded (as a fasl holds it) while the mixin
    ;; had h2, loaded after the mixin's define-object gained h3
    (let ((stale (macroexpand '(define-object-amendment ss-mixin ()
                                :functions ((ss-stale-fn () :stale))))))
      (ss-define-mixin '(h2 (list :h2) :settable) '(h3 (list :h3) :settable))
      (eval stale))
    (let ((new (make-object 'ss-leaf :template :tpl)))
      (setq results
            (append results
                    (list :stale-amendment-fasl
                          (list :stale-fn-answers (ss-value new :ss-stale-fn)
                                :table (ss-has-keys new '(:h2 :h3 :history))
                                :set-h3 (ss-set new :h3 '(:set))
                                :h3-value (ss-value new :h3))))))
    ;; 5. the mixin redefined (a reload of its file) with instances live
    (let ((before (make-object 'ss-leaf :template :tpl)))
      (ss-has-keys before '(:history))
      (ss-define-mixin '(h2 (list :h2) :settable) '(h3 (list :h3) :settable) '(h4 (list :h4) :settable))
      (let ((new (make-object 'ss-leaf :template :tpl)))
        (setq results
              (append results
                      (list :mixin-redefined
                            (list :new-instance-table (ss-has-keys new '(:h4 :history))
                                  :new-instance-set (ss-set new :h4 '(:set))
                                  :old-instance-table (ss-has-keys before '(:h4 :history))
                                  :old-instance-set (ss-set before :h4 '(:old))
                                  :old-instance-set-history (ss-set before :history '(:tpl :d))))))))
    ;; 6. File->Open: remembered sets, every remembered slot restored
    ;; from the root's version tree, then set again
    (let* ((root (make-object 'ss-assembly))
           (sk (the-object root sk)))
      (the-object sk (set-slot! :history '(:tpl (1 1))))
      (the-object sk (set-slot! :history '(:tpl (1 1) (2 2))))
      (ss-set sk :mode "move")                 ; a plain input, set
      (the-object sk points)
      (let ((restore-statuses
              (let (statuses)
                (dolist (entry (gdl-acc::%version-tree% root))
                  (destructuring-bind (root-path &rest plist) entry
                    (let ((node (the-object root (follow-root-path root-path))))
                      (dolist (key (plist-keys plist))
                        (push (list key (handler-case
                                            (progn (the-object node (restore-slot-default! key)) :ok)
                                          (error () :error)))
                              statuses)))))
                (nreverse statuses))))
        (setq results
              (append results
                      (list :restore-path
                            (list :restored restore-statuses
                                  :history (the-object sk history)
                                  :history-status (the-object sk (slot-status :history))
                                  :points-status (the-object sk (slot-status :points))
                                  :mode (the-object sk mode)
                                  :set-again (ss-set sk :history '(:tpl (3 3)))
                                  :points (the-object sk points)))))))
    ;; 7. restore-all-defaults! resets only what the table names
    (let ((sk (the-object (make-object 'ss-assembly) sk)))
      (the-object sk (set-slot! :shape "spline"))
      (the-object sk (set-slot! :history '(:tpl (9 9))))
      (ss-set sk :mode "delete")
      (ss-set-with t sk :points '(:pinned))      ; an overridden set of a computed slot
      (the-object sk restore-all-defaults!)
      (setq results
            (append results
                    (list :restore-all-defaults
                          (list :shape (the-object sk shape)
                                :history (the-object sk history)
                                :mode (the-object sk mode)
                                :points-still-pinned (the-object sk points))))))
    results))

(define-object settable-slots ()
  :computed-slots
  ((regression-test-data (settable-slots-results))))

(register-test-definition 'settable-slots)
