;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;
;; invite-gate: a private beta's door for an application published
;; under one path prefix.  An invite is a token minted for one person;
;; their link is <public-base><prefix>/invite/<token>, which sets a
;; cookie and sends the browser to <prefix>/.  Every door under the
;; prefix then admits a request carrying a live token, in the cookie or
;; as ?invite= (which sets the cookie too, so the page's own calls
;; follow), and refuses the rest with a short page.  A gate with no
;; invites file is OPEN: development rooms and test suites run as they
;; always did.
;;
;; The invites live in the gate's file, one (token name issued) per
;; line, read again whenever the file changes, so a line removed by
;; hand revokes as surely as revoke-invite! does.  Uses are counted in
;; memory per token (invites-report).
;;
;; One gate per application, made once:
;;
;;   (defvar *gate* (invite-gate:make-gate :name "Stratum" :prefix "/stratum"
;;                                         :cookie "stratum_invite"))
;;
;; and in the publish wrapper of every door under the prefix:
;;
;;   (if (invite-gate:invite-allowed? *gate* req)
;;       (progn (invite-gate:ensure-invite-cookie! *gate* req) ...answer...)
;;       (invite-gate:refuse *gate* req ent))
;;
;; plus, once, (invite-gate:publish-invite-door *gate* :server server).
;; Turning the gate on is setting its invites file: (setf
;; (invite-gate:gate-invites-file *gate*) "/path/to/invites.sexp").
;; Mint with (invite-gate:mint-invite! *gate* "Name"), which answers
;; the link to hand out, and refuses a name an application could not
;; name a visitor's records by, or one too like a name already invited
;; (name-problem).  The file lives on the server and the token
;; never leaves it except in that link.
;;
;; Uses only AllegroServe, net.uri and bordeaux-threads (the lock on the
;; use counts, since 2026-11-19), so it loads cold anywhere gwl does, and
;; as a single file into an older image.  A gate made before that date
;; has no lock: an image carrying one is restarted, not hot-loaded.
;;

(gwl:define-package :invite-gate
    (:export #:gate #:make-gate #:gate-name #:gate-prefix #:gate-cookie
             #:gate-invites-file #:gate-public-base #:gate-days
             #:gate-on? #:read-invites #:find-invite #:random-token
             #:invite-url #:name-problem #:mint-invite! #:revoke-invite! #:invites-report
             #:request-token #:invite-allowed? #:ensure-invite-cookie!
             #:secure-request? #:refusal-page #:close-after-reply! #:refuse
             #:invite-door #:publish-invite-door))

(in-package :invite-gate)

(defstruct (gate (:constructor make-gate (&key (name "This application") (prefix "/") (cookie "invite")
                                               invites-file (public-base "") (days 180))))
  "One application's door.  NAME is what the refusal page calls it;
PREFIX the path every door sits under, with no trailing slash; COOKIE
the cookie's name; INVITES-FILE the roster (nil: the gate is open);
PUBLIC-BASE what invite links start with; DAYS how long a cookie
lasts."
  name prefix cookie invites-file public-base days
  (cache nil)
  (seen (make-hash-table :test 'equal))
  ;; SEEN is stored into by every request thread that comes through the
  ;; gate, and read by the roster: both under this lock (2026-11-19).
  (lock (bt:make-lock "invite gate")))

(defun gate-on? (gate)
  "True when GATE requires an invite."
  (and (gate-invites-file gate) t))

(defun read-invites (gate)
  "The invites in GATE's file, re-read when the file changed; nil when
there is no file."
  (let ((file (gate-invites-file gate)))
    (when (and file (probe-file file))
      (let ((key (cons file (file-write-date file)))
            (cache (gate-cache gate)))
        (if (and cache (equal (car cache) key))
            (cdr cache)
            (let ((invites (with-open-file (in file)
                             (let ((*read-eval* nil))
                               (loop for form = (read in nil :eof)
                                     until (eq form :eof)
                                     when (and (consp form) (stringp (first form)))
                                       collect form)))))
              (setf (gate-cache gate) (cons key invites))
              invites))))))

(defun find-invite (gate token)
  "The invite (token name issued) of TOKEN at GATE, or nil."
  (and (stringp token) (plusp (length token))
       (find token (read-invites gate) :key #'first :test #'string=)))

(defun random-token (&optional (length 20))
  "LENGTH letters and digits that are hard to misread, from a fresh
random state."
  (let ((alphabet "abcdefghijkmnpqrstuvwxyz23456789")
        (state (make-random-state t)))
    (coerce (loop repeat length collect (char alphabet (random (length alphabet) state)))
            'string)))

(defun iso-date ()
  (multiple-value-bind (s m h day month year) (decode-universal-time (get-universal-time) 0)
    (declare (ignore s m h))
    (format nil "~4,'0d-~2,'0d-~2,'0d" year month day)))

(defun invite-url (gate token)
  "The link that admits TOKEN's person."
  (format nil "~a~a/invite/~a" (string-right-trim "/" (gate-public-base gate)) (gate-prefix gate) token))

(defun name-letters (name)
  "NAME's letters and digits alone, in order, in lower case."
  (string-downcase (remove-if-not #'alphanumericp name)))

(defun name-problem (gate name)
  "Why NAME cannot go on a new invite at GATE, as words, or nil when it
can.  A name is a string of at most 100 characters with a letter or digit
in it, and no / or \\ or control character: what an application names a
visitor's records by (visitor-log's usable-name-p is the same rule, less
the letter).  And a name new to the roster must not have the same letters
and digits as one on it, or as open-gate: an application that names a
file by the name would give the two people one record.  The same name
again, a second link for one person, is fine."
  (cond ((not (stringp name)) "A name is a string.")
        ((> (length name) 100) "A name has at most 100 characters.")
        ((find-if (lambda (c) (or (member c '(#\/ #\\)) (< (char-code c) 32) (= (char-code c) 127))) name)
         "A name has no / or \\ and no control character in it.")
        ((string= (name-letters name) "") "A name has a letter or digit in it.")
        ((string= (name-letters name) "opengate") "open-gate is the name of everyone an open gate admits.")
        (t (let ((like (find-if (lambda (other)
                                  (and (stringp other) (string/= other name)
                                       (string= (name-letters other) (name-letters name))))
                                (mapcar #'second (read-invites gate)))))
             (and like (format nil "~s is too like ~s, already invited: give the same name, or one ~
with other letters." name like))))))

(defun mint-invite! (gate name)
  "A new invite for NAME, appended to GATE's file: (values token url).
An error, and nothing written, when NAME cannot be one (name-problem)."
  (unless (gate-invites-file gate)
    (error "The gate ~a has no invites file; set it first." (gate-name gate)))
  (let ((problem (name-problem gate name)))
    (when problem (error "No invite for ~s: ~a" name problem)))
  (let ((token (random-token)))
    (with-open-file (out (gate-invites-file gate) :direction :output
                                                  :if-exists :append :if-does-not-exist :create)
      (let ((*print-readably* nil) (*print-pretty* nil))
        (format out "~s~%" (list token name (iso-date)))))
    (setf (gate-cache gate) nil)
    (values token (invite-url gate token))))

(defun revoke-invite! (gate token)
  "TOKEN taken out of GATE's file; true when it was there."
  (let* ((invites (read-invites gate))
         (kept (remove token invites :key #'first :test #'string=)))
    (when (< (length kept) (length invites))
      (with-open-file (out (gate-invites-file gate) :direction :output :if-exists :supersede)
        (let ((*print-readably* nil) (*print-pretty* nil))
          (dolist (invite kept) (format out "~s~%" invite))))
      (setf (gate-cache gate) nil)
      t)))

(defun invites-report (gate)
  "Every invite at GATE as (:name :issued :token :uses :last), last a
universal time or nil."
  (loop for (token name issued) in (read-invites gate)
        for (uses . last) = (bt:with-lock-held ((gate-lock gate))
                              (let ((seen (gethash token (gate-seen gate))))
                                (if seen (cons (car seen) (cdr seen)) (cons 0 nil))))
        collect (list :name name :issued issued :token token
                      :uses uses :last last)))

;;; Requests.

(defun query-token (req)
  "?invite= from the URL alone.  With :post on, the default, asking
reads the whole body of a form-encoded POST, before the gate has said
anything, as a string of four bytes a character on SBCL."
  (net.aserve:request-query-value "invite" req :post nil))

(defun request-token (gate req)
  "The token REQ carries: GATE's cookie, else ?invite=."
  (or (cdr (assoc (gate-cookie gate) (net.aserve:get-cookie-values req) :test #'string=))
      (query-token req)))

(defun invite-allowed? (gate req)
  "True when GATE is open, or REQ carries a live invite (counted)."
  (or (not (gate-on? gate))
      (let ((invite (find-invite gate (request-token gate req))))
        (when invite
          (note-invite-use! gate (first invite))
          t))))

(defun note-invite-use! (gate token)
  "Counts one more use of TOKEN at GATE and notes the time, under the
gate's lock.  Until 2026-11-19 the count was found, raised and stored
with nothing between two request threads doing it at once: uses were
lost, and the table itself was stored into by several threads."
  (bt:with-lock-held ((gate-lock gate))
    (let ((cell (or (gethash token (gate-seen gate))
                    (setf (gethash token (gate-seen gate)) (cons 0 0)))))
      (incf (car cell))
      (setf (cdr cell) (get-universal-time))))
  nil)

(defun secure-request? (req)
  "True when the browser reached us over https (the proxy says so)."
  (let ((proto (net.aserve:header-slot-value req :x-forwarded-proto)))
    (and (stringp proto) (string-equal proto "https"))))

(defun set-invite-cookie! (gate req token)
  (net.aserve:set-cookie-header req :name (gate-cookie gate) :value token :path (gate-prefix gate)
                                    :expires (+ (get-universal-time) (* (gate-days gate) 86400))
                                    :secure (secure-request? req) :http-only t))

(defun ensure-invite-cookie! (gate req)
  "When REQ was admitted by ?invite= alone, set GATE's cookie too, so
the page's own calls are admitted after it."
  (when (and (gate-on? gate)
             (null (assoc (gate-cookie gate) (net.aserve:get-cookie-values req) :test #'string=)))
    (let ((token (query-token req)))
      (when (find-invite gate token)
        (set-invite-cookie! gate req token)))))

(defun refusal-page (gate)
  (format nil "<!doctype html>
<html lang=\"en\"><head><meta charset=\"utf-8\"><title>~a</title>
<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">
<style>body{font-family:system-ui,sans-serif;background:#1e1e1e;color:#ddd;margin:0;display:flex;min-height:100vh;align-items:center;justify-content:center}
main{max-width:28em;padding:2em;line-height:1.5}h1{font-weight:500;margin:0 0 .5em}</style></head>
<body><main><h1>~a</h1>
<p>~a is in a private beta. This link is not a valid invitation; ask the person who invited you for a fresh one.</p>
</main></body></html>
" (gate-name gate) (gate-name gate) (gate-name gate)))

(defun close-after-reply! (req)
  "Called inside with-http-response: the connection closes after this
reply.  A kept-alive reply first reads the whole request body, as one
string of four bytes a character on SBCL, so a door that refuses a
visitor must not keep alive: a large POST with no invite would exhaust
the heap outside any handler and hold its worker in the debugger."
  (setf (net.aserve::request-reply-strategy req)
        (remove :keep-alive (net.aserve::request-reply-strategy req))))

(defun refuse (gate req ent)
  "A 403 carrying GATE's private-beta page; the request's body unread."
  (net.aserve:with-http-response (req ent :content-type "text/html"
                                          :response net.aserve:*response-forbidden*)
    (close-after-reply! req)
    (net.aserve:with-http-body (req ent)
      (write-string (refusal-page gate) (net.aserve:request-reply-stream req)))))

(defun invite-door (gate req ent token)
  "The invite link: a live TOKEN sets GATE's cookie and sends the
browser to the prefix; anything else is refused."
  (if (find-invite gate token)
      (let ((home (concatenate 'string (gate-prefix gate) "/")))
        (set-invite-cookie! gate req token)
        (net.aserve:with-http-response (req ent :content-type "text/html"
                                                :response net.aserve:*response-found*)
          (close-after-reply! req)
          (setf (net.aserve:reply-header-slot-value req :location) home)
          (net.aserve:with-http-body (req ent)
            (format (net.aserve:request-reply-stream req) "<a href=\"~a\">~a</a>" home (gate-name gate)))))
      (refuse gate req ent)))

(defun publish-invite-door (gate &key server host)
  "Publish GATE's invite link, <prefix>/invite/<token>, on SERVER."
  (let ((prefix (concatenate 'string (gate-prefix gate) "/invite/")))
    (net.aserve:publish-prefix :prefix prefix :server server :host host
                               :function (lambda (req ent)
                                           (invite-door gate req ent
                                                        (subseq (net.uri:uri-path (net.aserve:request-uri req))
                                                                (length prefix)))))))
