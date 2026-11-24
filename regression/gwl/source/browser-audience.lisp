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
;; The two object browsers, the sluice and geysr, each have an audience:
;; :developer, with every menu and call, or :public.  The default follows
;; gwl:*developing?*: :developer in an image that says it is a
;; developer's, :public in any other.  For the public the File menu's
;; New and Open, Set Self, Update and User Interface do nothing, whatever
;; a request names; for the developer they act.  A page's audience is an
;; input of the page and not a form's to set (form-settable.lisp), and
;; neither browser takes forms at all.
;;

(defvar *browser-audience-ran* nil)

(define-object browser-audience-public-sluice (sluice:assembly)
  :input-slots ((audience :public)))

(define-object browser-audience-public-geysr (geysr:assembly)
  :input-slots ((audience :public)))

(defparameter *browser-audience-address* "/regression-browser-audience")

(defparameter *browser-audience-geysr-address* "/regression-browser-audience-geysr")

(defun browser-audience-default (type developing?)
  "The audience a new browser of TYPE has with gwl:*developing?* DEVELOPING?."
  (let ((gwl:*developing?* developing?))
    (the-object (make-object type) audience)))

(defun browser-audience-open (type audience)
  "What File > Open's expression does on a browser of TYPE with AUDIENCE:
whether the expression was evaluated, and whether the browser took what
it made as its model."
  (setq *browser-audience-ran* nil)
  (let ((browser (make-object type :audience audience)))
    (handler-case
        (progn
          (the-object browser
                      (open-instance-from-expression!
                       "(progn (setq gwl-lift-tests::*browser-audience-ran* t) (gdl:make-object 'geom-base:box))"))
          (list (if *browser-audience-ran* :evaluated :not-evaluated)
                (if (typep (the-object browser root-object) 'geom-base:box)
                    :model-taken :no-model)))
      (error () (list (if *browser-audience-ran* :evaluated :not-evaluated) :signaled)))))

(defun browser-audience-new (audience)
  "What geysr's File > New does with a type's name, by AUDIENCE."
  (let ((browser (make-object 'geysr:assembly :audience audience)))
    (handler-case
        (progn (the-object browser (set-new-geysr-object! "geom-base:box"))
               (if (the-object browser root-object-type) :type-taken :no-type))
      (error () :signaled))))

(defun browser-audience-click-mode (audience mode)
  "The click mode a geysr with AUDIENCE has after its menu is asked for MODE."
  (let ((browser (make-object 'geysr:assembly :audience audience)))
    (handler-case
        (progn (the-object browser menu (set-click-mode! mode))
               (the-object browser click-mode))
      (error () :signaled))))

(defun browser-audience-form (address type)
  "A browser of TYPE minted at ADDRESS, then sent a form naming its
audience, its open-from-expression? where it has one, and the type of
its model: the status, and what it has afterwards.  Neither browser
takes forms (respond-to-forms? nil)."
  (gwl:publish-gwl-app address type)
  (let ((page (form-settable-mint address type)))
    (if (null page)
        (list :minted nil)
        (unwind-protect
             (let ((status (form-settable-post page '(:audience "developer"
                                                      :open-from-expression? "t"
                                                      :root-object-type "geom-base:box"))))
               (list :minted t
                     :status status
                     :audience (the-object page audience)
                     :root-object-type (the-object page root-object-type)))
          (ignore-errors (gwl::clear-instance (the-object page instance-id)))))))

;;
;; Two more of gwl's doors follow the same variable.  /make, which makes a
;; page of whatever type its address names, does so in a developer's image
;; and, elsewhere, only for the types on gwl:*make-door-types*.  And the
;; update page every sheet carries updates its sheet only in a developer's
;; image.  /make is asked over HTTP, so the variable is set, not bound,
;; for the request's worker to see, and put back.
;;

(defvar *browser-audience-stamps* 0)

(define-object browser-audience-stamped (base-html-page)
  :computed-slots ((stamp (incf *browser-audience-stamps*))
                   (body (with-cl-who-string () (:p "stamped")))))

(defmacro with-browser-audience-globals ((developing? make-door-types) &body body)
  `(let ((developing gwl:*developing?*)
         (types gwl:*make-door-types*))
     (unwind-protect
          (progn (setq gwl:*developing?* ,developing?
                       gwl:*make-door-types* ,make-door-types)
                 ,@body)
       (setq gwl:*developing?* developing
             gwl:*make-door-types* types))))

(defun browser-audience-make (developing? listed?)
  "The status /make answers when its address names browser-audience-stamped,
with gwl:*developing?* DEVELOPING? and the type on gwl:*make-door-types*
or not."
  (with-browser-audience-globals (developing? (when listed? (list 'browser-audience-stamped)))
    (let* ((before (form-settable-pages 'browser-audience-stamped))
           (status (handler-case
                       (nth-value 1 (net.aserve.client:do-http-request
                                        (form-settable-url
                                         (format nil "/make?object=~a::~a"
                                                 (package-name (symbol-package 'browser-audience-stamped))
                                                 (symbol-name 'browser-audience-stamped)))
                                      :redirect nil))
                     (error () :signaled))))
      (dolist (page (set-difference (form-settable-pages 'browser-audience-stamped) before))
        (ignore-errors (gwl::clear-instance (the-object page instance-id))))
      status)))

(defun browser-audience-update (developing?)
  "How many times a page's stamp was worked out again after its update
page was written, with gwl:*developing?* DEVELOPING?: 1 when the page was
updated, 0 when not.  The update page is written here directly: no path
a request sends reaches it, and its address exists only once a page has
drawn its development links."
  (let* ((gwl:*developing?* developing?)
         (page (make-object 'browser-audience-stamped))
         (before (the-object page stamp)))
    (ignore-errors
     (let ((*stream* (make-broadcast-stream)))
       (with-format (html-format *stream*)
         (write-the-object (the-object page $$update) main-sheet))))
    (- (the-object page stamp) before)))

(defun browser-audience-update-address (developing?)
  "A page minted at its address, its update page's own address asked for
over HTTP with gwl:*developing?* DEVELOPING?: the status, how many times
the page's stamp was worked out again (1 when updated), and the status of
a form whose requestor names the update page."
  (gwl:publish-gwl-app *browser-audience-stamped-address* 'browser-audience-stamped)
  (let ((page (form-settable-mint *browser-audience-stamped-address* 'browser-audience-stamped)))
    (if (null page)
        (list :not-minted)
        (unwind-protect
             (let ((address (the-object page $$update url))
                   (before (the-object page stamp)))
               (with-browser-audience-globals (developing? nil)
                 (let ((status (handler-case
                                   (nth-value 1 (net.aserve.client:do-http-request
                                                    (form-settable-url address) :redirect nil))
                                 (error () :signaled)))
                       (by-path (handler-case
                                    (nth-value 1 (net.aserve.client:do-http-request
                                                     (form-settable-url
                                                      (format nil "/answer?iid=~a&requestor=~a"
                                                              (the-object page instance-id)
                                                              (symbol-name :$$update)))
                                                   :redirect nil))
                                  (error () :signaled))))
                   (list status (- (the-object page stamp) before) by-path))))
          (ignore-errors (gwl::clear-instance (the-object page instance-id)))))))

(defparameter *browser-audience-stamped-address* "/regression-browser-audience-stamped")

(defun browser-audience-ajax ()
  "A public sluice minted at its address, then asked through gdlAjax to
set its own audience: the status, and the audience it has afterwards."
  (let ((page (form-settable-mint *browser-audience-address* 'browser-audience-public-sluice)))
    (if (null page)
        (list :not-minted)
        (unwind-protect
             (let* ((query (format nil "args=~a&fields=~a"
                                   (gwl::base64-encode-safe
                                    (format nil "~s" (gwl::encode-for-ajax
                                                      (list :|iid| (the-object page instance-id)
                                                            :|bashee| page
                                                            :|function| :set-slot!
                                                            :|arguments| (list :audience :developer)))))
                                   (gwl::base64-encode-safe "nil")))
                    (status (handler-case
                                (nth-value 1 (net.aserve.client:do-http-request
                                                 (form-settable-url (format nil "/gdlAjax?~a" query))))
                              (error () :signaled))))
               (list status (the-object page audience)))
          (ignore-errors (gwl::clear-instance (the-object page instance-id)))))))

;;
;; The addresses gendl itself publishes for developers -- the two
;; browsers, the documentation browser, the test and demonstration pages
;; -- are offered only in a developer's image, or where a deployment
;; lists them on gwl:*developer-portals*; anywhere else each answers as
;; an address that does not exist.
;;

;; The six that gwl's publishers make each time a server starts.  Two more
;; developer's addresses, /test-view and /demos/robot, are published when
;; their source files are loaded: present in a Lisp that loaded Gendl from
;; source, absent from a built image whose server was made later, and so
;; not asked for here.
(defparameter *browser-audience-portals*
  (list "/sluice" "/sluice-demo" "/geysr" "/yayao" "/color-map" "/color-palette"))

(defun browser-audience-session-keys ()
  (let (keys)
    (gwl:with-session-registries
      (maphash #'(lambda (key entry) (declare (ignore entry)) (push key keys))
               gwl:*instance-hash-table*))
    keys))

(defun browser-audience-portal-answers (developing? listed)
  "For each of *browser-audience-portals*, :open or :closed (answered 404),
with gwl:*developing?* DEVELOPING? and LISTED on gwl:*developer-portals*."
  (let ((portals gwl:*developer-portals*)
        (before (browser-audience-session-keys)))
    (unwind-protect
         (with-browser-audience-globals (developing? nil)
           (setq gwl:*developer-portals* listed)
           (mapcar #'(lambda (path)
                       (let ((status (handler-case
                                         (nth-value 1 (net.aserve.client:do-http-request
                                                          (form-settable-url path) :redirect nil))
                                       (error () :signaled))))
                         (case status
                           (404 :closed)
                           ((200 302) :open)
                           (t status))))
                   *browser-audience-portals*))
      (setq gwl:*developer-portals* portals)
      (dolist (key (set-difference (browser-audience-session-keys) before))
        (ignore-errors (gwl::clear-instance key))))))

(defun browser-audience-cases ()
  (let ((gdl::*notify-cons* nil)
        (*error-output* (make-broadcast-stream))
        (*standard-output* (make-broadcast-stream)))
    (list :sluice-default (list (browser-audience-default 'sluice:assembly nil)
                                (browser-audience-default 'sluice:assembly t))
          :geysr-default (list (browser-audience-default 'geysr:assembly nil)
                               (browser-audience-default 'geysr:assembly t))
          :geysr-open-public (browser-audience-open 'geysr:assembly :public)
          :geysr-open-developer (browser-audience-open 'geysr:assembly :developer)
          :sluice-open-public (browser-audience-open 'sluice:assembly :public)
          :sluice-open-developer (browser-audience-open 'sluice:assembly :developer)
          :geysr-new-public (browser-audience-new :public)
          :geysr-new-developer (browser-audience-new :developer)
          :geysr-set-self-public (browser-audience-click-mode :public :set-self)
          :geysr-set-self-developer (browser-audience-click-mode :developer :set-self)
          :geysr-inspect-public (browser-audience-click-mode :public :inspect)
          :geysr-menus-public (the-object (make-object 'geysr:assembly :audience :public)
                                          menu-included-children)
          :geysr-menus-developer (the-object (make-object 'geysr:assembly :audience :developer)
                                             menu-included-children)
          :form-on-public-sluice (browser-audience-form *browser-audience-address*
                                                        'browser-audience-public-sluice)
          :form-on-public-geysr (browser-audience-form *browser-audience-geysr-address*
                                                       'browser-audience-public-geysr)
          :ajax-on-public-sluice (browser-audience-ajax)
          ;; /make: not a developer's image; the type listed; a developer's image
          :make-door (list (browser-audience-make nil nil)
                           (browser-audience-make nil t)
                           (browser-audience-make t nil))
          ;; a sheet's update page: not a developer's image; a developer's
          :update-page (list (browser-audience-update nil)
                             (browser-audience-update t))
          ;; its own address, and a form naming it: not a developer's
          ;; image; a developer's
          :update-address (list (browser-audience-update-address nil)
                                (browser-audience-update-address t))
          ;; gendl's own developer's addresses, in *browser-audience-portals*'
          ;; order: by default; in a developer's image; two of them listed
          :portals-default (browser-audience-portal-answers nil nil)
          :portals-developer (browser-audience-portal-answers t nil)
          :portals-listed (browser-audience-portal-answers nil (list "/sluice-demo" "/yayao")))))

(define-object browser-audience (base-object)
  :computed-slots
  ((regression-test-data (browser-audience-cases))))

(register-test-definition 'browser-audience)
