;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Formats and lenses.  In the classic kernel (base/macros/source/
;;;; define-format.lisp) a format is a class of metaclass
;;;; gdl-format-class whose format functions are methods on generics in
;;;; the gdl-format package, and a lens is a set of output functions,
;;;; each a method on a gdl-output generic specialized on (format
;;;; object skin); write-the-object calls that generic with the current
;;;; *%format%* and *skin*, so an output function is dispatched on two
;;;; classes, the format's first.
;;;;
;;;; Here a format is an object type like any other (its slots are
;;;; inputs, its functions functions that write to *stream*), and a
;;;; lens is a set of :output specs keyed by (format-type object-type).
;;;; The chain for an output function is collected over the format's
;;;; precedence list crossed with the object's, in that order: the
;;;; multiple dispatch of Rideau's chapter 9 as a fold over two
;;;; linearizations, with call-next-message reaching the less specific
;;;; lens.  Skins are not carried.
;;;;
;;;; The surface is gdl's: define-format and define-lens expand to
;;;; ENSURE-FORMAT and ENSURE-LENS under this kernel (registered at the
;;;; end of this file); with-format, write-the, write-the-object,
;;;; write-env and format-slot are the classic macros unchanged.  They
;;;; reach a MOP format or object through the bridges of bridge.lisp:
;;;; with-format makes its format with make-object (kernel-make-object
;;;; dispatches on the metaclass) and reads its slots with slot-value
;;;; on gdl-acc names, which this kernel's slots answer; write-env's
;;;; calls land on gdl-format::NAME, write-the-object's on
;;;; gdl-output::NAME.  A lens may pair a MOP object with a CLASSIC
;;;; format, since the chain is collected over the format's precedence
;;;; list whatever its metaclass, and write-env then calls the classic
;;;; format's own functions; the reverse pairing (a MOP format, a
;;;; classic object) is not supported.

(in-package :gendl-mop)

(defun ensure-format (name mixins &key slots functions documentation (origin :runtime))
  "The classic kernel's define-format as a function.  SLOTS are (name default
doc) or bare names, FUNCTIONS as in :functions.  A format with no
mixins inherits this kernel's base-format."
  (dolist (function functions)
    (ensure-format-function-bridge (item-name function)))
  (ensure-object name
                 (or mixins (and (not (eq name 'base-format)) '(base-format)))
                 (list :input-slots (mapcar (lambda (slot)
                                              (if (consp slot)
                                                  (if (third slot)
                                                      (list (third slot) (first slot) (second slot))
                                                      (list (first slot) (second slot)))
                                                  slot))
                                            slots)
                       :functions functions
                       :documentation documentation)
                 :origin origin))

(defvar *lenses* nil
  "(format-type object-type) -> alist keyword -> output spec.  Read with
no lock by whatever thread writes an object out; stored into holding the
definitions' lock (cells.lisp, \"Tables and threads\").  A pair's alist is
replaced whole and never changed in place, so a reader has the old lens or
the new one.")

;; A new table at every load of this file, with what the old one held: an
;; image that loads the file over an older one has a table made plain.
(with-definitions-lock
  (setq *lenses* (shared-table-with *lenses* :test 'equal)))

(defun ensure-lens (format object &key output-functions amend? documentation (origin :runtime))
  "The classic kernel's define-lens as a function: the :output-functions for
OBJECT under FORMAT (two type names, the format's of either kernel),
replacing the previous lens on that pair, or added to it when AMEND?.  Made
holding the definitions' lock: an amendment is worked out from the lens as
it stands, and two of them made at once would each leave out the other's."
  (declare (ignore documentation))
  (with-definitions-lock
    (dolist (function output-functions)
      (ensure-output-function-bridge (item-name function)))
    (let* ((key (list format object))
           (specs (mapcar (lambda (item)
                            (let ((spec (make-spec (parse-function-item item (list key origin) :output))))
                              (cons (message-name spec) spec)))
                          output-functions))
           (kept (and amend?
                      (remove-if (lambda (old) (assoc (car old) specs)) (gethash key *lenses*)))))
      (setf (gethash key *lenses*) (append specs kept))
      key)))

(defun output-chain (format object name)
  "The specs for output function NAME on OBJECT under FORMAT, most
specific first: for each class of the format's precedence list, each
class of the object's."
  (let ((name (message-keyword name))
        (chain nil))
    (dolist (format-class (class-precedence-list (class-of format)))
      (dolist (object-class (class-precedence-list (class-of object)))
        (let ((spec (cdr (assoc name (reading-shared-table (*definitions-lock*)
                                       (gethash (list (class-name format-class) (class-name object-class))
                                                *lenses*))))))
          (when spec (push spec chain)))))
    (nreverse chain)))

(defun send-output (format object name &rest args)
  "Run output function NAME of OBJECT under FORMAT: write-the-object as a function."
  (let ((chain (output-chain format object name)))
    (when (null chain)
      (error 'no-such-message :object object
                              :message (list :output (message-keyword name)
                                             :format (class-name (class-of format)))))
    (run-chain object chain args)))

;;; The MOP kernel's expanders for gdl:define-format and gdl:define-lens.
;;; Registered at compile time as well, since this file's own
;;; define-format and define-lens forms below expand under them.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (register-kernel :mop
                   :define-format
                   #'(lambda (name mixins plist origin)
                       `(ensure-format ',name ',mixins
                                       :slots ',(getf plist :slots)
                                       :functions ',(getf plist :functions)
                                       :documentation ',(getf plist :documentation)
                                       :origin ',origin))
                   :define-lens
                   #'(lambda (format-and-object mixins plist origin)
                       (declare (ignore mixins))
                       `(ensure-lens ',(first format-and-object) ',(second format-and-object)
                                     :output-functions ',(getf plist :output-functions)
                                     :amend? ,(getf plist :amend?)
                                     :documentation ',(getf plist :documentation)
                                     :origin ',origin))))

;;; This kernel's base format, with the slots the classic with-format
;;; reads when it opens a file and the functions of the classic
;;; base-format (the end of base/rest/source/vanilla-mixin.lisp); and
;;; the lens every MOP object has under it, and under the CLASSIC
;;; base-format too, so a MOP tree writes under either.

(define-format base-format ()
  :kernel :mop
  :slots ((foreground-color nil) (background-color nil)
          (if-exists gdl::*with-format-if-exists*)
          (if-does-not-exist gdl::*with-format-if-does-not-exist*)
          (direction gdl::*with-format-direction)
          (external-format gdl:*with-format-external-format*)
          (element-type gdl:*with-format-element-type*))
  :functions
  ((initialize-output ())
   (finalize-output ())
   (:newline-out () (terpri *stream*))
   (:line-feed () (terpri *stream*))
   (:a (&rest strings) (dolist (string strings) (format *stream* "~a" string)))
   (:f (number &optional columns fraction-columns)
    (format *stream*
            (format nil "~~~{~a~^,~}f" (remove nil (list columns fraction-columns)))
            number))))

(define-lens (base-format gmop-object) ()
  :kernel :mop
  :output-functions
  ((cad-output-tree ()
    (if (the leaf?)
        (write-the cad-output)
        (dolist (child (the children)) (write-the-object child cad-output-tree))))
   (cad-output ())))

(define-lens (gdl:base-format gmop-object) ()
  :kernel :mop
  :output-functions
  ((cad-output-tree ()
    (if (the leaf?)
        (write-the cad-output)
        (dolist (child (the children)) (write-the-object child cad-output-tree))))
   (cad-output ())))
