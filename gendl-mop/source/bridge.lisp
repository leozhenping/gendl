;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;;; Bridges to the classic kernel's generic functions.
;;;;
;;;; A message reference compiled under the classic kernel is a call of
;;;; a generic function: (the foo) is (gdl-slots::foo self), a format
;;;; function in write-env is (gdl-format::a *%format%* ...), and the
;;;; last step of write-the-object is (gdl-output::cad-output format
;;;; object skin ...).  Rather than give the reference macros a second
;;;; spelling for MOP objects, the MOP kernel gives each of those
;;;; generics a method specialized on gmop-object (or, for an output
;;;; function, on a gmop-object under any format) that forwards to SEND
;;;; or SEND-OUTPUT.  One method per generic function, made the first
;;;; time a MOP definition names the message, so the sluice, the lenses
;;;; and the REPL reach MOP objects as they reach classic ones; and a
;;;; MOP message body, compiled with the same classic expansions,
;;;; reaches classic objects through the same generics.  The cost is one
;;;; generic dispatch and an APPLY per message, which is the price of
;;;; the sketch's dispatch anyway; chapter 10 of Rideau's book has the
;;;; plan for less (README, "What is not there yet").
;;;;
;;;; The method is made through the compiler (a compiled DEFMETHOD form)
;;;; so that it is a compiled method on every implementation, and only
;;;; once per generic function: the method itself does not depend on
;;;; which type defined the message.

(in-package :gendl-mop)

(defvar *bridged-generics* nil
  "Generic-function symbol -> t once its gmop-object method exists.  Read
with no lock by whatever thread names a message (a definition, and at run
time a child made with pseudo-inputs); stored into holding the definitions'
lock (cells.lisp, \"Tables and threads\").")

;; A new table at every load of this file, with what the old one held: an
;; image that loads the file over an older one has a table made plain.
(with-definitions-lock
  (setq *bridged-generics* (shared-table-with *bridged-generics* :test 'eq)))

(defun install-bridge (generic lambda-list specializers body)
  "Define, once, a method on GENERIC (a symbol in gdl-slots, gdl-format
or gdl-output) with the specialized lambda list SPECIALIZERS and the
body BODY; make the generic function with LAMBDA-LIST first when nothing
is defined under the name.  The look that finds the bridge there takes no
lock; the making is done holding the definitions' lock, after a second
look, so of two threads that name a new message one makes its bridge and
the other waits and finds it made."
  (unless (reading-shared-table (*definitions-lock*) (gethash generic *bridged-generics*))
    (with-definitions-lock
      (unless (gethash generic *bridged-generics*)
        (unless (fboundp generic)
          (ensure-generic-function generic :lambda-list lambda-list))
        (funcall (compile nil `(lambda () (defmethod ,generic ,specializers ,@body))))
        (setf (gethash generic *bridged-generics*) t))))
  generic)

(defun ensure-message-bridge (name)
  "(the NAME) compiled under the classic kernel calls gdl-slots::NAME:
give that generic function a method on gmop-object that sends NAME."
  (let ((key (message-keyword name)))
    (install-bridge (glisp:intern key :gdl-slots)
                    '(self &rest args)
                    `((self gmop-object) &rest args)
                    `((apply #'send self ,key args)))))

(defun ensure-message-bridges (names)
  (mapc #'ensure-message-bridge names)
  names)

(defun ensure-format-function-bridge (name)
  "write-env's (NAME ...) calls gdl-format::NAME on the format object:
give it a method on gmop-object that sends NAME."
  (let ((key (message-keyword name)))
    (install-bridge (glisp:intern key :gdl-format)
                    '(format &rest args)
                    `((format gmop-object) &rest args)
                    `((apply #'send format ,key args)))))

(defun ensure-output-function-bridge (name)
  "write-the-object's last step calls gdl-output::NAME on (format object
skin ...): give it a method for a gmop-object under any format, which
runs the lens chain SEND-OUTPUT collects over the format's and the
object's precedence lists."
  (let ((key (message-keyword name)))
    (install-bridge (glisp:intern key :gdl-output)
                    '(format self skin &rest args)
                    `((format t) (self gmop-object) (skin t) &rest args)
                    `((declare (ignore skin))
                      (apply #'send-output format self ,key args)))))
