;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(defclass gwl-gdl-ui ()())

(setq *ui-server* (make-instance 'gwl-gdl-ui))

(let ((enable-compression? (and (member :zlib-deflate *features*) t)))
  (setq *http-server* (make-instance 'wserver :enable-compression enable-compression?)
        *https-server* (make-instance 'wserver :enable-compression enable-compression?)))

(defparameter *start-http?* t)
(defparameter *start-https?* nil)

(defparameter *keys-to-preserve* (list :/yayao))

(defparameter *bypass-security-check?* nil
  "Boolean. Indicates whether security check for same IP address is bypassed. Defaults to nil.")

(defparameter *max-id-value* 999 "Integer. No longer used. It bounded the random part of the
instance ids made before 2026-11-19; an id is now 128 random bits (see
make-new-instance-id). Kept, and exported, so that code which sets it
still loads." )

(defparameter *ajax-callable-default* :emitted
  "Keyword :emitted or :any. What a root sheet's ajax-callable-functions is
when the page says nothing.  :emitted (the default) admits the calls the
page itself rendered with gdl-ajax-call, plus *viewport-ajax-functions*,
the viewport panes' own calls; :any admits every message, as before.  Set
it to :any image-wide for an application that builds its own gdlAjax
calls and has not been given an allowlist.")

(defparameter *ajax-max-body-bytes* (* 4 1024 1024)
  "Integer. The longest request body gdlAjax and gdlAction accept, in
bytes.  A longer one is refused with 413 before any of it is read, and a
body of undeclared length (chunked) with 411.  Default 4 MiB.")


(defparameter *server* nil)

(defparameter *mime-file-types* (let ((ht (make-hash-table :size (hash-table-size net.aserve::*mime-types*) :test #'equalp)))
                                  (maphash #'(lambda(file-type mime-type)
                                               (let ((value (gethash mime-type ht)))
                                                 (if value
                                                     (nconc (gethash mime-type ht) (list file-type))
                                                   (setf (gethash mime-type ht) (list file-type)))))
                                           net.aserve::*mime-types*) ht))


(defparameter *iid-random-state* (make-random-state t))

(defparameter *query-plist* nil)
(defparameter *field-plist* nil)

(defparameter *max-node-depth* 100)


(defparameter *js-incremental-search*
    ;;
    ;; FLAG -- rewrite as func with params.
    ;;
    (list :script
          "
function incrementalSearch(which_key, modifiers)
{searchString = document.main_form.selection.value;
 for(i=0;i<document.main_form.INGREDIENT.options.length;i++)
   {listIndex=i;
    if (searchString.toUpperCase() <= document.main_form.INGREDIENT.options[i].text.toUpperCase())
      {break;}}
 document.main_form.INGREDIENT.selectedIndex = listIndex;}"
          :on-key-up "this.blur();this.focus();incrementalSearch(event.which, event.modifiers);"))

(defparameter *req* nil 
  "AllegroServe Request object. Dynamically bound to the current request 
object within a write-html-sheet or main-sheet function.")

(defparameter *ent* nil "AllegroServe Entity object. Dynamically bound to the current entity 
object within a write-html-sheet or main-sheet function.")

(defparameter *query* nil "Association list. Dynamically bound to the current query 
list within any of the form response methods.")

(defvar *instance-hash-table* (make-hash-table #+(or sbcl egcl ecl dotcl) :synchronized #+(or sbcl egcl ecl dotcl) t)
  "Hash table. Keys are session ids and values are lists 
with GWL root objects and a dummy (for now) version.  Read it freely;
store into it, remove from it and walk it inside `with-session-registries`.")

(defvar *session-registries-lock* (glisp:make-recursive-lock "gwl session registries")
  "The lock every change to the session registries is made under:
*instance-hash-table*, *url-hash-table* and *descriptive-url-hash*.
Request threads make sessions, pages publish their addresses as they
render and the reaper clears expired sessions, all at once.  A store, a
removal, a change worked out from an entry's present value (pushnew on
an entry), and a walk over a table are made holding it
(`with-session-registries`); a plain gethash takes nothing.  The tables
are made synchronized on the Lisps whose tables do not otherwise allow
a read beside a store.")

(defmacro with-session-registries (&body body)
  "Runs BODY holding *session-registries-lock*, a recursive lock."
  `(glisp:with-recursive-lock-held (*session-registries-lock*) ,@body))

(defvar *break-on-set-self?* nil
  "Boolean. Set this to non-nil if you want a break and *background-interaction* in
emacs when the setSelf link is pressed. Defaults to nil.")


(defvar *jump-to-toplevel-on-set-self?* nil
  "Boolean. Set this to non-nil if you want to jump to the toplevel interaction buffer
in emacs when setSelf link is pressed and `*break-on-set-self?*` is nil. 
Defaults to t.")


(defparameter *remote-objects-hash* (glisp:make-weak-hash-table :weakness :value)
  "Hash table, weak on its values.  A dgdl server's root objects by the
remote id a client knows each by.  Used only through `remote-object-root`,
`store-remote-root!` and `drop-remote-root!`.")

(defparameter *remote-proxies-hash* (make-hash-table :test #'equalp)
  "Hash table.  The local stand-in for each remote object this image has
been sent, by (id root-path).  Used only inside `with-remote-registries`.")

(defvar *remote-registries-lock* (glisp:make-recursive-lock "gwl remote registries")
  "The lock every use of *remote-objects-hash* and *remote-proxies-hash*
is made under, lookups included: request threads register, look up and
drop remote objects at once, and the first of the two is a weak table.
Nothing else is done holding it: no message is sent to an object, no
slot is set and no request is made.")

(defmacro with-remote-registries (&body body)
  "Runs BODY holding *remote-registries-lock*, a recursive lock."
  `(glisp:with-recursive-lock-held (*remote-registries-lock*) ,@body))

(defun remote-object-root (id)
  "The root object registered under the remote id ID, or nil."
  (with-remote-registries (values (gethash id *remote-objects-hash*))))

(defun store-remote-root! (id root)
  "Registers ROOT under the remote id ID.  Returns ROOT."
  (with-remote-registries (setf (gethash id *remote-objects-hash*) root)))

(defun drop-remote-root! (id)
  "Removes the remote id ID.  Returns the root it stood for, or nil."
  (with-remote-registries
    (let ((root (gethash id *remote-objects-hash*)))
      (remhash id *remote-objects-hash*)
      root)))
(defparameter *ipaddr* nil)

(defparameter *compass-regions*
    '((:rect    ((30 30) (50 50)) :recenter)
      (:polygon ((28 27) (40 2) (54 27)) :north)
      (:polygon ((28 56) (42 81) (54 56)) :south)
      (:polygon ((2 41) (26 30) (26 54)) :west)
      (:polygon ((55 29) (81 42) (55 54)) :east)
      (:polygon ((18 30) (11 12) (29 18)) :northwest)
      (:polygon ((58 18) (71 12) (66 30)) :northeast)
      (:polygon ((12 71) (16 53) (30 66)) :southwest)
      (:polygon ((53 65) (65 52) (71 71)) :southeast)
      ))

(defvar *url-hash-table* (make-hash-table :test #'equalp #+(or sbcl egcl ecl dotcl) :synchronized #+(or sbcl egcl ecl dotcl) t))

(defvar *debug?* nil)
(defvar *warnings?* t)

(defvar *ssl-server* nil)


(defvar *graphics-mode* :raster)

(defparameter *clicked-x* nil)
(defparameter *clicked-y* nil)




(defparameter *descriptive-url-hash* (make-hash-table :test #'equalp #+(or sbcl egcl ecl dotcl) :synchronized #+(or sbcl egcl ecl dotcl) t))

(defparameter *failed-request-url* "/" "The redirection url that will be returned for a failed-request")

(defparameter *process-cookies?* nil)

(defparameter *recovery-url-default* "/" "The url that the session-control-mixin will use for the recovery url")

(defparameter *publishers* nil "List of functions which accept server argument to do any aserve publishings.")

(defparameter *x-ite-url* "https://cdn.jsdelivr.net/npm/x_ite@16.2.0/dist/x_ite.min.js"
  "String. URL of the X_ITE X3D browser script, loaded into the head of a
base-html-page whose use-x-ite? is true and local-assets? is nil.  With
local-assets? true (the default) the page loads the vendored copy at
/static/3rdpty/x_ite/x_ite.min.js instead -- the whole dist/ tree sits beside
it there, since X_ITE loads its components (WebXR among them), fonts and
shaders on demand relative to the script's own URL.")

(defparameter *default-ports* (list :http 80 :https 443))

(defparameter *publish-directory-headers* (list (cons :cache-control "public, max-age=3600")))

#+allegro (defparameter *ansify-plists?* t)

(defvar *incoming-remote-to-case*  nil)

(defparameter *http-server-external-format*
  #+(and windows allegro) :utf8-base
  #-(and windows allegro) uiop:*utf-8-external-format*)

