;;;;  -*- Coding: utf-8-unix -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;
;; The sluice and geysr point a click in their tree at a node of the model
;; by the node's root path, sent as an argument of a gdlAjax call:
;; perform-action!'s :root-path, and the sluice inspector's
;; set-node-root-path!.  Until 2026-11-21 the apps followed that path with
;; follow-root-path, which sends every step as a message, so an argument
;; could have any message of the model run.  Since then it may only step to
;; children (gwl::follow-request-path), and gdlAjax answers a refused one
;; with 403.
;;
;; The test makes a sluice (as the public sees it) and a geysr on a small
;; model, and sends gdlAjax calls through the door: a :root-path whose step
;; is set-slot! or a function that marks a variable, and one naming a
;; member of a sequence.  It reports the status, whether the model was
;; changed or the function ran, and what the inspector then shows; and
;; that a refused path kept in the inspector (followed while the page is
;; drawn) falls back on the model and signals nothing.
;;

(defvar *argument-paths-hit* nil)

(define-object argument-paths-part (base-object)
  :functions ((probe-hit! () (setq *argument-paths-hit* t) self)))

(define-object argument-paths-model (base-object)
  :input-slots ((count 4 :settable))
  :objects ((part :type 'argument-paths-part)
            (parts :type 'argument-paths-part
                   :sequence (:size 3)))
  :functions ((probe-hit! () (setq *argument-paths-hit* t) self)))

(defparameter *argument-paths-door* "/regression-argument-paths/gdlAjax")

(defun argument-paths-ajax (iid function arguments)
  "Status of a gdlAjax call of FUNCTION with ARGUMENTS on the root sheet
IID, as a page's own call sends it, or :signaled."
  (let ((query (format nil "args=~a&fields=~a"
                       (gwl::base64-encode-safe
                        (format nil "~s" (gwl::encode-for-ajax
                                          (list :|iid| iid
                                                :|bashee| (first (gethash (gwl:instance-key iid)
                                                                          gwl:*instance-hash-table*))
                                                :|function| function
                                                :|arguments| arguments))))
                       (gwl::base64-encode-safe "nil"))))
    (handler-case
        (nth-value 1 (net.aserve.client:do-http-request
                         (format nil "http://127.0.0.1:~a~a?~a"
                                 (gwl::server-port :server *http-server*)
                                 *argument-paths-door* query)))
      (error () :signaled))))

(defun argument-paths-try (model iid function arguments)
  "Plist entry value: the status, whether MODEL's count changed and
whether the probe ran."
  (setq *argument-paths-hit* nil)
  (let ((before (the-object model count))
        (status (argument-paths-ajax iid function arguments)))
    (list status
          (if (eql before (the-object model count)) :unchanged :changed)
          (if *argument-paths-hit* :ran :not-run))))

(defun argument-paths-app (make-sheet iid inspected)
  "The cases for one app: MAKE-SHEET makes its root sheet on a model;
INSPECTED gives the node its inspector shows."
  (let* ((model (make-object 'argument-paths-model))
         (sheet (funcall make-sheet iid)))
    (the-object sheet (set-slot! :root-object model))
    (the-object sheet (set-slot! :click-mode :inspect))
    (gwl::register-instance! (gwl:instance-key iid) (list sheet nil))
    (unwind-protect
         (list :set-slot-step (argument-paths-try model iid :perform-action!
                                                  '(:root-path ((:set-slot! :count 7))))
               :function-step (argument-paths-try model iid :perform-action!
                                                  '(:root-path ((:probe-hit!))))
               :function-below-child (argument-paths-try model iid :perform-action!
                                                         '(:root-path ((:probe-hit!) (:parts 1))))
               :member (append (argument-paths-try model iid :perform-action!
                                                   '(:root-path ((:parts 1))))
                               (list (eq (funcall inspected sheet) (the-object model (parts 1)))))
               :child (append (argument-paths-try model iid :perform-action!
                                                  '(:root-path (:part)))
                              (list (eq (funcall inspected sheet) (the-object model part))))
               ;; a path the inspector keeps is followed while the page is
               ;; drawn, where nothing answers a refusal: one naming
               ;; anything but children falls back on the model, signalling
               ;; nothing
               :stored-path (progn
                              (the-object sheet inspector
                                          (set-slot! :node-root-path '((:set-slot! :count 7))))
                              (list (handler-case (eq (funcall inspected sheet) model)
                                      (serious-condition () :signaled))
                                    (the-object model count))))
      (ignore-errors (gwl::clear-instance iid)))))

(defun argument-paths-cases ()
  (let ((gdl::*notify-cons* nil)
        (*error-output* (make-broadcast-stream)))
    (net.aserve:publish :path *argument-paths-door* :server *http-server*
                        :function #'gwl::gdlAjax)
    (unwind-protect
         (list :sluice
               (argument-paths-app
                #'(lambda (iid) (make-object 'sluice:assembly :instance-id iid :audience :public))
                "ARGUMENTPATHSSLUICE"
                #'(lambda (sheet) (the-object sheet inspector node)))
               :sluice-inspector
               (let* ((iid "ARGUMENTPATHSINSPECTOR")
                      (model (make-object 'argument-paths-model))
                      (sheet (make-object 'sluice:assembly :instance-id iid :audience :public)))
                 (the-object sheet (set-slot! :root-object model))
                 (gwl::register-instance! (gwl:instance-key iid) (list sheet nil))
                 (unwind-protect
                      (let ((inspector (the-object sheet inspector)))
                        (list :set-slot-step
                              (progn (setq *argument-paths-hit* nil)
                                     (let ((status (handler-case
                                                       (progn (the-object inspector
                                                                          (set-node-root-path! '((:set-slot! :count 7))))
                                                              :kept)
                                                     (gwl::request-path-refused () :refused))))
                                       (list status (the-object model count))))
                              :member
                              (progn (the-object inspector (set-node-root-path! '((:parts 2))))
                                     (eq (the-object inspector node) (the-object model (parts 2))))))
                   (ignore-errors (gwl::clear-instance iid))))
               :geysr
               (argument-paths-app
                ;; geysr admits what its page has emitted; this one admits
                ;; perform-action! as it stands, so that the test does not
                ;; depend on a rendered tree
                #'(lambda (iid) (make-object 'geysr:assembly :instance-id iid
                                             :ajax-callable-functions '(:perform-action!)))
                "ARGUMENTPATHSGEYSR"
                #'(lambda (sheet) (the-object sheet inspector node))))
      (net.aserve:publish :path *argument-paths-door* :server *http-server* :remove t))))

(define-object argument-paths (base-object)
  :computed-slots
  ((regression-test-data (argument-paths-cases))))

(register-test-definition 'argument-paths)
