;;
;; Copyright 2002-2026 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;;
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;;

(in-package :gwl)

;;;; /_gwl/url-space -- report this server's published URL space, per
;;;; vhost, so a reverse proxy in front can forward only the paths that
;;;; actually resolve and drop the rest (an allowlist instead of a
;;;; blocklist).  A site map is a recon aid, so the door is DARK by
;;;; default: it answers 404 until a secret is set, and only a caller
;;;; carrying that secret is answered.  The proxy (Cyclops) is given the
;;;; same secret and polls the door.

(defparameter *url-space-path* "/_gwl/url-space"
  "The path the URL-space door is published on.")

(defparameter *url-space-secret* nil
  "The shared secret the URL-space door requires, as the header
X-Gwl-Url-Space-Secret.  NIL (the default) leaves the door DARK: it
answers 404, so a default image maps nothing to anyone.  Set it -- in
the image, a stack's services-init, or the env GENDL_URL_SPACE_SECRET
read at publish time -- and give the same value to the proxy that polls
it.")

(defparameter *url-space-version* 1
  "Bumped when the reported structure changes, so a proxy can tell.")

(defun %url-space-vhost-key (vhost-or-wild)
  "The vhost object, or :wild for the catch-all host entry."
  vhost-or-wild)

(defun %url-space-names (vhost)
  "The Host names a vhost object answers to, as a list of strings."
  (let ((names (net.aserve::vhost-names vhost)))
    (cond ((null names) nil)
          ((listp names) names)
          (t (list names)))))

(defun %url-space-for-server (server)
  "A plist describing SERVER's published URL space:

  (:version N :generated-at UT
   :wild (:exact (PATH ...) :prefixes (PATH ...))
   :vhosts ((:names (NAME ...) :exact (PATH ...) :prefixes (PATH ...)) ...))

Each vhost entry holds only ITS OWN published paths; :wild holds the
paths every vhost shares (aserve matches a request's own vhost first,
then :wild).  A proxy's allowlist for a Host is that Host's lists UNION
the :wild lists.  Reads the server's locators; publishes nothing and
changes nothing."
  (let* ((locs (net.aserve::wserver-locators server))
         (exact (find-if (lambda (l) (typep l 'net.aserve::locator-exact)) locs))
         (prefix (find-if (lambda (l) (typep l 'net.aserve::locator-prefix)) locs))
         (tab (make-hash-table :test 'eq)))   ; vhost-object or :wild -> (exact-paths . prefix-paths)
    (flet ((row (k) (or (gethash k tab) (setf (gethash k tab) (cons nil nil)))))
      (when exact
        (maphash (lambda (path ents)
                   (dolist (e ents)
                     (push path (car (row (%url-space-vhost-key (car e)))))))
                 (net.aserve::locator-info exact)))
      (when prefix
        (dolist (ph (net.aserve::locator-info prefix))
          (let ((p (net.aserve::prefix-handler-path ph)))
            (dolist (hh (net.aserve::prefix-handler-host-handlers ph))
              (push p (cdr (row (%url-space-vhost-key (car hh))))))))))
    (flet ((clean (paths) (sort (delete-duplicates paths :test 'equal) 'string<)))
      (let (wild vhosts)
        (maphash (lambda (k r)
                   (let ((entry (list :exact (clean (car r)) :prefixes (clean (cdr r)))))
                     (if (eq k :wild)
                         (setq wild entry)
                         (push (list* :names (%url-space-names k) entry) vhosts))))
                 tab)
        (list :version *url-space-version*
              :generated-at (get-universal-time)
              :wild (or wild (list :exact nil :prefixes nil))
              :vhosts (sort vhosts 'string<
                            :key (lambda (v) (format nil "~a" (first (getf v :names))))))))))

(defun %url-space-request-header (req name)
  "The value of request header NAME (a string), case-insensitively, from
REQ's non-standard-header alist, or NIL.  Avoids the header-slot-value
macro's memoizing lookup, and works in either reader-case mode."
  (dolist (cell (net.aserve::request-headers req))
    (when (string-equal (string (car cell)) name)
      (return (cdr cell)))))

(defun %url-space-authorized-p (req)
  "T only when a secret is configured and REQ carries it."
  (let ((secret *url-space-secret*))
    (and (stringp secret) (plusp (length secret))
         (let ((given (%url-space-request-header req "x-gwl-url-space-secret")))
           (and (stringp given) (string= given secret))))))

(defun url-space-handler (req ent)
  "Answer the URL-space door: 404 when no secret is configured (dark),
403 when a secret is configured but the caller's is missing or wrong,
else the server's URL space as a readable Lisp plist (read it back with
*read-eval* bound NIL)."
  (cond
    ((not (and (stringp *url-space-secret*) (plusp (length *url-space-secret*))))
     (with-http-response (req ent :response *response-not-found* :content-type "text/plain")
       (with-http-body (req ent) (write-string "Not found." *html-stream*))))
    ((not (%url-space-authorized-p req))
     (with-http-response (req ent :response *response-forbidden* :content-type "text/plain")
       (with-http-body (req ent) (write-string "Forbidden." *html-stream*))))
    (t
     (with-http-response (req ent :content-type "text/plain; charset=utf-8")
       (with-http-body (req ent)
         (let ((*package* (find-package :keyword))
               (*print-readably* nil) (*print-pretty* nil)
               (*print-length* nil) (*print-level* nil))
           (prin1 (%url-space-for-server (net.aserve:request-wserver req))
                  *html-stream*)))))))

(defun publish-url-space (server)
  "Publish the URL-space door on SERVER, reading the secret from the env
GENDL_URL_SPACE_SECRET when *url-space-secret* is not already set."
  (let ((env (ignore-errors (uiop:getenv "GENDL_URL_SPACE_SECRET"))))
    (when (and (null *url-space-secret*) env (plusp (length env)))
      (setf *url-space-secret* env)))
  (publish :path *url-space-path* :server server
           :content-type "text/plain; charset=utf-8"
           :function 'url-space-handler))

(pushnew 'publish-url-space *publishers*)
