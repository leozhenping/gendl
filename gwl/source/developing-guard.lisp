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

;;;; The development-mode guard.  While *developing?* is true, the image
;;;; offers doors that run code a request names (the object browsers'
;;;; open-from-expression, /make of any type, the developer's portals,
;;;; gdlAjax and gdlAction on a developer's page).  An engine listening
;;;; on 127.0.0.1 is still reached by any web page open in the same
;;;; browser: a form that page posts runs code blind, and a page whose
;;;; name the attacker re-resolves to 127.0.0.1 (DNS rebinding) reads
;;;; the answers too.  So while *developing?* is true, a request is
;;;; refused with 403 unless
;;;;
;;;;   - its Host (without the port) is an IP literal, localhost or a name
;;;;     under it (*.localhost), a name of one label (a Docker service or
;;;;     container name), or on *developing-allowed-hosts*: a rebinding
;;;;     page always arrives with its own dotted name as Host, and no one
;;;;     can give it a name under localhost;
;;;;
;;;;   - its Origin, when it has one, is the request's own origin, or on
;;;;     *developing-allowed-origins*, or comes with Sec-Fetch-Site
;;;;     same-origin, the browser's word for it when a proxy in front has
;;;;     changed the Host or scheme (the literal null never passes); and
;;;;
;;;;   - its Sec-Fetch-Site, when it has one and the Origin is not on the
;;;;     list, is neither cross-site nor same-site (same-site takes in
;;;;     another server on another port of localhost).
;;;;
;;;; A request with neither header (curl, the lisply MCP wrapper, a
;;;; server-side client) is held to the Host check alone, and one with
;;;; no Host at all (no browser sends one without) to the others.  With
;;;; *developing?* false nothing here does anything.
;;;;
;;;; Every request that reaches a published entity is answered by
;;;; AllegroServe's process-entity: authorize-and-process calls it once
;;;; a locator has found the entity, and the built-in 404 and 403
;;;; answers go through it too.  So the guard is an :around method
;;;; there, ahead of every application and development door, whichever
;;;; server, vhost or locator published it.

(defparameter *developing-allowed-hosts* nil
  "List of strings. Dotted host names, without a port, that a
developer's image (gwl:*developing?* true) answers to besides IP
literals, localhost and names under it (*.localhost), and names of one
label.  An entry *.NAME takes every name under NAME (not NAME itself).
While *developing?* is true a request whose Host is any other name is
refused with 403, which is what stops DNS rebinding.  Add a name here to
reach a developing engine by it (a name on the local network, or a
reverse proxy's); a name under a domain someone else controls is a name
a rebinding page can arrive under.
When NIL at start, it is read from the environment variable
GENDL_DEVELOPING_ALLOWED_HOSTS, names separated by commas or spaces.
Not looked at while *developing?* is false.")

(defparameter *developing-allowed-origins* nil
  "List of strings. Origins (scheme://host[:port], as a browser sends
them in the Origin header) besides the request's own whose requests a
developer's image (gwl:*developing?* true) answers.  While
*developing?* is true a request with any other Origin, or the Origin
null, is refused with 403, unless it carries Sec-Fetch-Site
same-origin: a proxy in front may have dropped the port from the Host
it forwards, or ended TLS, and the browser's own word is taken then.  A request from an origin on this list is
not held to its Sec-Fetch-Site either.  When NIL at start, it is read
from the environment variable GENDL_DEVELOPING_ALLOWED_ORIGINS, origins
separated by commas or spaces.  Not looked at while *developing?* is
false.")

(defun developing-split-list (text)
  "The items of TEXT separated by commas or whitespace, each without a
trailing slash; empty items dropped."
  (let ((items nil) (start nil) (end (length text)))
    (dotimes (i (1+ end))
      (if (or (= i end) (member (char text i) '(#\, #\Space #\Tab #\Newline #\Return)))
          (when start
            (let ((item (string-right-trim "/" (subseq text start i))))
              (when (plusp (length item)) (push item items)))
            (setq start nil))
          (unless start (setq start i))))
    (nreverse items)))

(defun developing-guard-read-environment (server)
  "For *publishers*: set *developing-allowed-hosts* and
*developing-allowed-origins* from GENDL_DEVELOPING_ALLOWED_HOSTS and
GENDL_DEVELOPING_ALLOWED_ORIGINS, each only while it is still NIL.
Publishes nothing."
  (declare (ignore server))
  (let ((hosts (ignore-errors (uiop:getenv "GENDL_DEVELOPING_ALLOWED_HOSTS")))
        (origins (ignore-errors (uiop:getenv "GENDL_DEVELOPING_ALLOWED_ORIGINS"))))
    (when (and (null *developing-allowed-hosts*) hosts (plusp (length hosts)))
      (setq *developing-allowed-hosts* (developing-split-list hosts)))
    (when (and (null *developing-allowed-origins*) origins (plusp (length origins)))
      (setq *developing-allowed-origins* (developing-split-list origins)))))

(pushnew 'developing-guard-read-environment *publishers*)

(defun developing-host-name (host)
  "HOST, the value of a Host header, without its port; for a bracketed
IPv6 literal, the address inside the brackets."
  (if (and (plusp (length host)) (char= (char host 0) #\[))
      (let ((close (position #\] host)))
        (if close (subseq host 1 close) host))
      (let ((colon (position #\: host)))
        (cond ((null colon) host)
              ;; more than one colon: an IPv6 literal sent bare
              ((find #\: host :start (1+ colon)) host)
              (t (subseq host 0 colon))))))

(defun developing-host-entry-p (name entry)
  "True when the host NAME is the one ENTRY of *developing-allowed-hosts*
names: ENTRY itself, or, for an ENTRY *.SUFFIX, any name under SUFFIX."
  (if (and (> (length entry) 2) (string= "*." entry :end2 2))
      (let ((start (- (length name) (1- (length entry)))))
        (and (plusp start) (string-equal entry name :start1 1 :start2 start)))
      (string-equal name entry)))

(defun developing-host-allowed-p (name)
  "True when the host NAME (no port) is one a developer's image answers
to: an IPv4 or IPv6 literal, localhost or a name under it (*.localhost),
a name of one label, or a name on *developing-allowed-hosts*."
  (and (plusp (length name))
       (or
        ;; IPv4: digits and dots.  A browser takes a dotted name whose
        ;; last label is numeric for an address, so no name it resolves
        ;; arrives looking like one.
        (every #'(lambda (c) (or (digit-char-p c) (char= c #\.))) name)
        ;; IPv6
        (and (find #\: name)
             (every #'(lambda (c) (or (digit-char-p c 16) (char= c #\:) (char= c #\.))) name))
        (string-equal name "localhost")
        ;; a name under localhost (RFC 6761): browsers take it for
        ;; loopback without asking DNS, and no one can register one, so
        ;; a rebinding page cannot arrive under it.  Its Origin is still
        ;; held to the request's own, so a page on one such name does not
        ;; reach the doors of another.
        (let ((start (- (length name) (length ".localhost"))))
          (and (plusp start) (string-equal ".localhost" name :start2 start)))
        ;; one label: a Docker service or container name
        (not (find-if #'(lambda (c) (member c '(#\. #\: #\[ #\]))) name))
        (member name *developing-allowed-hosts* :test #'developing-host-entry-p))
       t))

(defun developing-request-header (req name keyword)
  "The value of the request header NAME (a lower-case string; KEYWORD is
its keyword) that REQ carries, or NIL.  AllegroServe keeps a header it
has no slot for in an alist, under a keyword of the name as it was
sent, so it is looked for by name, passing over the NIL that a lookup by
another spelling leaves there; a header it does have a slot for is read
from the request's header block."
  (dolist (cell (net.aserve::request-headers req)
                (and (get keyword 'net.aserve::kwdi)
                     (net.aserve::header-buffer-req-header-value req keyword)))
    (when (and (cdr cell) (string-equal (symbol-name (car cell)) name))
      (return (cdr cell)))))

(defun developing-own-origin-p (req origin host)
  "True when ORIGIN is the origin REQ was sent to: its scheme, and HOST
(the request's Host header, port included) as the authority."
  (let* ((prefix (if (eq (net.uri:uri-scheme (request-uri req)) :https) "https://" "http://"))
         (length (length prefix)))
    (and host
         (= (length origin) (+ length (length host)))
         (string-equal prefix origin :end2 length)
         (string-equal host origin :start2 length))))

(defun developing-refusal (req)
  "NIL when the development-mode guard lets REQ through, else a keyword
naming why not: :host, :origin or :fetch-site."
  (let ((host (header-slot-value req :host)))
    (when (and host (plusp (length host))
               (not (developing-host-allowed-p (developing-host-name host))))
      (return-from developing-refusal :host))
    (let ((origin (developing-request-header req "origin" :origin))
          (site (developing-request-header req "sec-fetch-site" :sec-fetch-site)))
      (when origin
        (cond ((member origin *developing-allowed-origins*
                       :test #'(lambda (given listed)
                                 (string-equal given (string-right-trim "/" listed))))
               (return-from developing-refusal nil))
              ((string-equal origin "null")
               (return-from developing-refusal :origin))
              ;; The browser's own word that the page is of the origin it
              ;; asked (a page cannot set Sec-Fetch-Site), the Host having
              ;; passed above: a reverse proxy in front may have changed
              ;; the Host it forwards (Cyclops drops the port) or the
              ;; scheme (TLS ended there), so the Origin need not match
              ;; them here.  A page on another name, port or scheme gets
              ;; same-site or cross-site, and is refused below.
              ((and site (string-equal site "same-origin")))
              ((not (developing-own-origin-p req origin host))
               (return-from developing-refusal :origin))))
      (when (and site (or (string-equal site "cross-site") (string-equal site "same-site")))
        :fetch-site))))

(defun developing-refusal-text (why)
  "The body of the guard's 403 for the reason WHY."
  (format nil "Forbidden: development mode (gwl:*developing?*) refused a ~a.~%~a~%"
          (ecase why
            (:host "request whose Host is a name other than an IP address, localhost or *.localhost, or a one-label name")
            (:origin "cross-site request: its Origin is not this server's")
            (:fetch-site "request a page on another site sent (Sec-Fetch-Site)"))
          (ecase why
            (:host "To reach this engine by that name, add it to gwl:*developing-allowed-hosts* (environment: GENDL_DEVELOPING_ALLOWED_HOSTS).")
            ((:origin :fetch-site) "To let a page at another origin call this engine, add that origin to gwl:*developing-allowed-origins* (environment: GENDL_DEVELOPING_ALLOWED_ORIGINS).  A link followed from another site is refused too: open the address directly."))))

(defun developing-refuse (req why)
  "Answer REQ with the guard's 403 for WHY, reading none of its body:
the connection is closed after the answer rather than kept alive."
  (format *error-output* "~&Development mode refused a request (~(~a~)) for ~s, Host ~s.~%"
          why (net.uri:uri-path (request-uri req)) (header-slot-value req :host))
  (let ((ent (make-instance 'net.aserve:computed-entity)))
    (with-http-response (req ent :response *response-forbidden*
                                 :content-type "text/plain; charset=utf-8")
      (setf (net.aserve::request-reply-strategy req)
            (remove :keep-alive (net.aserve::request-reply-strategy req)))
      (with-http-body (req ent)
        (write-string (developing-refusal-text why) *html-stream*)))))

(defmethod net.aserve::process-entity :around ((req net.aserve:http-request) ent)
  ;; on (http-request t), so it neither replaces nor is replaced by an
  ;; :around method AllegroServe may have on (http-request entity)
  (declare (ignore ent))
  (let (why)
    (if (and *developing?* (setq why (developing-refusal req)))
        (progn (developing-refuse req why) t)
        (call-next-method))))
