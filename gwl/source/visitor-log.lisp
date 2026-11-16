;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;
;; visitor-log: what each visitor to an application behind an invite
;; gate did, by the name on their invite, and who of them may see it.
;; One file a visitor, <directory>/<name>.log, one line a request worth
;; keeping, each a plist printed readably: :time, :who, :method, :door
;; (the path), :query (with any invite token taken out), :body (as much
;; of it as the log keeps), and for an upload :upload (the kept file,
;; under <directory>/<name>/) and :bytes.  No invite token is written
;; anywhere: an invite= pair leaves the query however its key is
;; spelled, and the token the request carries is put as [invite]
;; wherever else it appears.  A name that is blank, dots alone, longer
;; than *longest-name* or has a / or \ or a control character in it
;; (usable-name-p) has no record: nothing is written, read or deleted
;; under it, and the functions that write or delete say so.
;;
;; A log is off until it has a directory: keeping what visitors do, and
;; what they upload, is the operator's decision, and something the
;; visitors should be told.
;;
;;   (defvar *log* (visitor-log:make-visitor-log
;;                  :reads '("/app" "/app/" "/app/export")))
;;   (visitor-log:open-log! *log* "/projects/.state/app-activity/")
;;
;; and in a door, after it has read the body and answered:
;;
;;   (visitor-log:note! *log* *gate* req)
;;
;; A request is worth a line when WORTH, a function of the request, says
;; so; by default anything but a GET, and a GET of a path on READS (a
;; visit to the page, a download), since the other GETs are the page
;; fetching what it shows.
;;
;; The admin check: (visitor-log:admin? *gate* req admins), where ADMINS
;; is a list of invite names, t for anyone the gate admits (a room with
;; no gate), or nil for no one.
;;
;; The operator's page itself, the same from one application to the
;; next in its look and in what its script is made of: (visitor-log:
;; admin-page "App admin" '("/app/admin-kit.js" "/app/admin.js")) is the
;; HTML, *admin-css* in it, and *admin-script* is what the first of
;; those addresses serves, window.visitorAdmin for the application's own
;; script to build with.
;;
;; Uses only AllegroServe, net.uri, bordeaux-threads and invite-gate, so
;; it loads as a single file into an image that has invite-gate.
;;

(gwl:define-package :visitor-log
    (:export #:visitor-log #:make-visitor-log #:visitor-log-directory #:visitor-log-reads
             #:visitor-log-worth #:visitor-log-body-characters #:visitor-log-lock
             #:open-log! #:log-on? #:invitee #:admin? #:usable-name-p #:visitor-file-name #:utc-stamp
             #:query-without-invite #:query-part #:upload-type #:note! #:lines
             #:line-mark #:delete-line! #:delete-visitor! #:visitor-keys #:kept-file
             #:*admin-css* #:*admin-script* #:admin-page))

(in-package :visitor-log)

(defstruct (visitor-log (:constructor make-visitor-log (&key directory reads worth (body-characters 4000)
                                                             (upload-types '())))
                        (:conc-name visitor-log-))
  "One application's log.  DIRECTORY is where it goes (nil: off); READS
the GET paths worth a line; WORTH, when given, a function of a request
that decides instead; BODY-CHARACTERS how much of a body a line keeps;
UPLOAD-TYPES a list of (extension byte ...), first bytes that name an
upload's own kind, looked at before the common ones."
  directory reads worth body-characters upload-types
  (lock (bt:make-lock "visitor log")))

(defun open-log! (log directory)
  "Keep LOG under DIRECTORY, made if need be and closed to everyone but
its owner, or nowhere with nil.  The directory."
  (let ((path (and directory (uiop:ensure-directory-pathname directory))))
    (when path
      (ensure-directories-exist path)
      #+unix (uiop:run-program (list "chmod" "700" (uiop:native-namestring path))
                               :ignore-error-status t))
    (setf (visitor-log-directory log) path)))

(defun log-on? (log)
  (and log (visitor-log-directory log) t))

;;; Who.

(defun invitee (gate req)
  "The name on REQ's invite at GATE; nil with the gate open or no gate."
  (and gate (invite-gate:gate-on? gate)
       (second (invite-gate:find-invite gate (invite-gate:request-token gate req)))))

(defun admin? (gate req admins)
  "Whether REQ's person is one of ADMINS: a list of invite names, t for
anyone (a room with no gate), nil for no one."
  (or (eq admins t)
      (and (consp admins)
           (member (invitee gate req) admins :test #'equal)
           t)))

(defparameter *longest-name* 100
  "The most characters an invite's name may have.")

(defun usable-name-p (name)
  "Whether NAME, an invite's name, can name a visitor's file: a string of
at most *longest-name* characters, not blank, not dots alone, with no /
or \\ and no control character in it.  invite-gate's mint-invite! holds
a new name to the same rule."
  (and (stringp name)
       (<= 1 (length name) *longest-name*)
       (string/= (string-trim " " name) "")
       (notevery (lambda (c) (char= c #\.)) name)
       (notany (lambda (c) (or (member c '(#\/ #\\)) (< (char-code c) 32) (= (char-code c) 127))) name)))

(defun visitor-file-name (who)
  "WHO, an invite's name or nil, as a file name: letters, digits, - and _
as they are, anything else _, and \"open-gate\" for nil.  Nil for a name
that is not usable-name-p: nothing is kept or deleted under it."
  (cond ((null who) "open-gate")
        ((usable-name-p who)
         (map 'string (lambda (c) (if (or (alphanumericp c) (member c '(#\- #\_))) c #\_)) who))))

(defun file-name-of (who)
  "WHO's file name, or an error when there can be none."
  (or (visitor-file-name who)
      (error "~s cannot name a visitor's record: a name is not blank or dots alone, ~
and has no / or \\, no control character and at most ~d characters." who *longest-name*)))

(defun utc-stamp (&optional (time (get-universal-time)))
  (multiple-value-bind (second minute hour day month year) (decode-universal-time time 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ" year month day hour minute second)))

;;; Lines.

(defun invite-pair-p (pair)
  "Whether PAIR, one key=value of a query, is invite=, its key read as
the gate reads it (%69nvite= is invite= too)."
  (let ((key (subseq pair 0 (or (position #\= pair) (length pair)))))
    (string-equal "invite"
                  (or (ignore-errors (car (first (net.aserve:form-urlencoded-to-query
                                                  (concatenate 'string key "=")
                                                  :external-format :utf-8))))
                      key))))

(defun without-token (text token)
  "TEXT with every occurrence of TOKEN, an invite token, put as [invite]."
  (if (and (stringp text) (stringp token) (plusp (length token)) (search token text))
      (with-output-to-string (out)
        (loop with start = 0
              for at = (search token text :start2 start)
              do (write-string text out :start start :end at)
              while at
              do (write-string "[invite]" out)
                 (setf start (+ at (length token)))))
      text))

(defun query-without-invite (req)
  "REQ's query string with any invite token taken out."
  (let ((query (net.uri:uri-query (net.aserve:request-uri req))))
    (and query
         (let ((kept (remove-if #'invite-pair-p (uiop:split-string query :separator "&"))))
           (and kept (format nil "~{~a~^&~}" kept))))))

(defun query-part (query name)
  "The value of NAME in QUERY, a query string or form body as a line
keeps it (+ a space, %xx UTF-8), or nil."
  (when query
    (cdr (assoc name (ignore-errors (net.aserve:form-urlencoded-to-query query :external-format :utf-8))
                :test #'string=))))

(defun read-body-text (log req)
  "The body a door already read, as text, or nil: never a read of its own,
which could wait on a body nobody meant to read."
  (let ((raw (net.aserve::request-request-body req)))
    (when (and (stringp raw) (plusp (length raw)))
      (let ((text (gwl:request-body-text req))
            (most (visitor-log-body-characters log)))
        (if (> (length text) most)
            (format nil "~a ... (~d characters in all)" (subseq text 0 most) (length text))
            text)))))

(defun upload-type (log octets)
  "The file extension for an upload's OCTETS, by its first bytes."
  (flet ((starts (bytes)
           (and (>= (length octets) (length bytes))
                (every #'= bytes (subseq octets 0 (length bytes))))))
    (or (first (find-if #'starts (visitor-log-upload-types log) :key #'rest))
        (cond ((starts '(#xff #xd8)) "jpg")
              ((starts '(137 80 78 71)) "png")
              ((starts '(80 75 3 4)) "zip")
              (t "bin")))))

(defun worth? (log req)
  (if (visitor-log-worth log)
      (funcall (visitor-log-worth log) req)
      (or (not (eq (net.aserve:request-method req) :get))
          (member (net.uri:uri-path (net.aserve:request-uri req)) (visitor-log-reads log)
                  :test #'equal))))

(defun print-line (line out)
  "LINE, a plist, written to OUT as the log keeps one."
  (with-standard-io-syntax
    (let ((*print-readably* nil) (*package* (find-package :keyword)) (*print-case* :downcase))
      (prin1 line out)
      (terpri out))))

(defun log-file (log who)
  (merge-pathnames (format nil "~a.log" (file-name-of who)) (visitor-log-directory log)))

(defun uploads-directory (log who)
  "Where WHO's uploads are kept: a directory one level under LOG's, never
LOG's own or any other; an error for a name there can be no file of."
  (let* ((top (visitor-log-directory log))
         (name (file-name-of who))
         (dir (merge-pathnames (make-pathname :directory (list :relative name)) top)))
    (unless (equal (pathname-directory dir) (append (pathname-directory top) (list name)))
      (error "~s does not name a place under the log." who))
    dir))

(defun note! (log gate req &key upload more)
  "A line for REQ in its visitor's file, with UPLOAD, the octets of a
file they sent, kept beside it, and MORE, a plist of what the door knows
of how the request went, after the rest of the line.  Nothing when LOG
is off or REQ is not worth a line.  A log that cannot be written must
not cost anyone their request: the trouble goes to *error-output*."
  (when (and (log-on? log) (or upload (worth? log req)))
    (handler-case
        (let* ((who (invitee gate req))
               (name (file-name-of who))
               (token (and gate (invite-gate:gate-on? gate) (invite-gate:request-token gate req)))
               (time (get-universal-time))
               (door (net.uri:uri-path (net.aserve:request-uri req)))
               (kept (and upload
                          (format nil "~a/~a-~a-~36r.~a" name (remove #\: (utc-stamp time))
                                  (subseq door (1+ (or (position #\/ door :from-end t) -1)))
                                  (random (expt 36 4) (make-random-state t))
                                  (upload-type log upload))))
               (line (append (list :time (utc-stamp time) :who who
                                   :method (net.aserve:request-method req) :door door
                                   :query (without-token (query-without-invite req) token)
                                   :body (and (not upload) (without-token (read-body-text log req) token))
                                   :upload kept :bytes (and upload (length upload)))
                             more)))
          (bt:with-lock-held ((visitor-log-lock log))
            (when kept
              (let ((path (merge-pathnames kept (visitor-log-directory log))))
                (ensure-directories-exist path)
                (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                                          :if-exists :supersede)
                  (write-sequence upload out))))
            (with-open-file (out (log-file log who) :direction :output :if-exists :append
                                                    :if-does-not-exist :create :external-format :utf-8)
              (print-line (loop for (key value) on line by #'cddr when value append (list key value))
                          out))))
      (serious-condition (e)
        (let ((*print-readably* nil))
          (format *error-output* "~&[visitor-log] ~a~%" e))))))

(defun lines (log who)
  "The lines of the visitor's file, WHO their name or their file name,
oldest first, read with nothing evaluated."
  (let ((file (and (log-on? log) (visitor-file-name who) (probe-file (log-file log who)))))
    (when file
      (with-open-file (in file :external-format :utf-8)
        (with-standard-io-syntax
          (let ((*read-eval* nil) (*package* (find-package :keyword)))
            (loop for line = (read in nil in)
                  until (eq line in)
                  collect line)))))))

(defun visitor-keys (log)
  "The file names of the visitors with a file in LOG."
  (when (log-on? log)
    (mapcar #'pathname-name (directory (merge-pathnames "*.log" (visitor-log-directory log))))))

(defun line-mark (line)
  "A short word for LINE's content, the same while the line is: whoever
names a line by where it stands in its file says this too, and so cannot
take another for it once the file has changed."
  (format nil "~36r" (sxhash (with-output-to-string (out) (print-line line out)))))

(defun kept-file (log key file)
  "The path of FILE, an upload kept of the visitor whose file name is
KEY, as their lines name it; an error for anything else."
  (unless (and (stringp key) (stringp file)
               (find file (lines log key) :key (lambda (line) (getf line :upload)) :test #'equal))
    (error "There is no such file."))
  (merge-pathnames file (visitor-log-directory log)))

(defun delete-line! (log who index mark)
  "Line INDEX of the visitor's file, counted from 0, taken out, and the
upload kept with it deleted; an error unless the line there has MARK
(line-mark), as it will not once the file has been rewritten.  The file
is written anew beside itself and put in its place whole; the last line
gone, the file goes.  The line."
  (file-name-of who)
  (bt:with-lock-held ((visitor-log-lock log))
    (let* ((lines (lines log who))
           (line (and (integerp index) (<= 0 index) (nth index lines))))
      (unless (and line (equal mark (line-mark line)))
        (error "That line is not where it was: the record has changed.  Refresh and try again."))
      (let ((file (log-file log who))
            (kept (append (subseq lines 0 index) (nthcdr (1+ index) lines)))
            (upload (getf line :upload)))
        (if kept
            (let ((anew (merge-pathnames (format nil "~a.rewrite" (file-name-of who))
                                         (visitor-log-directory log))))
              (with-open-file (out anew :direction :output :if-exists :supersede :external-format :utf-8)
                (dolist (line kept) (print-line line out)))
              (uiop:rename-file-overwriting-target anew file))
            (delete-file file))
        (when (and upload (notany (lambda (line) (equal upload (getf line :upload))) kept))
          (let ((path (probe-file (merge-pathnames upload (visitor-log-directory log)))))
            (when path (delete-file path))))
        line))))

(defun delete-visitor! (log who)
  "Everything LOG keeps of the visitor: their file and their uploads.
Their invite stays.  What went, as (:lines n :uploads n).  An error, and
nothing deleted, for a name there can be no record of (usable-name-p)."
  (let ((lines 0) (uploads 0))
    (when (log-on? log)
      (bt:with-lock-held ((visitor-log-lock log))
        (let ((file (probe-file (log-file log who)))
              (kept (probe-file (uploads-directory log who))))
          (when file
            (setf lines (length (lines log who)))
            (delete-file file))
          (when kept
            (setf uploads (length (uiop:directory-files kept)))
            (uiop:delete-directory-tree (uiop:ensure-directory-pathname kept) :validate t)))))
    (list :lines lines :uploads uploads)))

;;; The operator's page.  What an application says on it is its own;
;;; how the page looks and the small things its script is made of are
;;; the same from one application to the next, and are here: a
;;; stylesheet, a script of helpers, and the page that holds them.

(defparameter *admin-css* "
html, body { margin: 0; background: #1b1d21; color: #d8dbe0;
  font: 14px/1.45 system-ui, -apple-system, Segoe UI, sans-serif; }
#admin { max-width: 1100px; margin: 0 auto; padding: 12px 16px 60px; }
h1 { font-size: 18px; margin: 4px 0; }
h2 { font-size: 14px; margin: 22px 0 8px; color: #c9cdd3; text-transform: uppercase; letter-spacing: .06em; }
a { color: #8fb8f0; }
button { background: #2c2f35; color: inherit; border: 1px solid #3a3e45; border-radius: 4px;
  padding: 5px 12px; font: inherit; cursor: pointer; }
button:hover { background: #3b5f93; }
button:disabled { opacity: .5; cursor: default; }
button.ad-danger { border-color: #7a3a3a; color: #e0a0a0; }
button.ad-del { grid-column: 4; grid-row: 1; align-self: start; padding: 0 8px; font-size: 12px;
  background: none; border-color: transparent; color: #8a9099; }
button.ad-danger:hover, button.ad-del:hover { background: #7a2e2e; border-color: #7a2e2e; color: #fff; }
.ad-head { display: flex; align-items: center; gap: 12px; flex-wrap: wrap; }
.ad-head h1 { flex: 1; }
.ad-dim { color: #8a9099; }
.ad-mono { font: 12px/1.45 ui-monospace, Menlo, monospace; }
.ad-facts { display: flex; flex-wrap: wrap; gap: 4px 16px; color: #9aa0a8; font-size: 13px; }
.ad-facts b { color: #d8dbe0; font-weight: 600; }
.ad-warn { color: #e0b070; }
.ad-bad { color: #e07a7a; }
.ad-card { background: #222429; border: 1px solid #33363c; border-radius: 6px; margin: 8px 0; }
.ad-card > summary { padding: 9px 12px; cursor: pointer; list-style: none; display: flex;
  flex-wrap: wrap; align-items: baseline; gap: 4px 14px; }
.ad-card > summary::-webkit-details-marker { display: none; }
.ad-card > summary::before { content: '\\25b8'; color: #8a9099; }
.ad-card[open] > summary::before { content: '\\25be'; }
.ad-card[open] > summary { border-bottom: 1px solid #33363c; }
.ad-name { font-weight: 600; font-size: 15px; }
.ad-body { padding: 8px 12px 12px; }
.ad-session { border-left: 3px solid #3b5f93; padding: 2px 0 2px 10px; margin: 12px 0 4px; }
.ad-pill { display: inline-block; border-radius: 9px; padding: 0 8px; font-size: 11px; line-height: 18px;
  background: #2c2f35; color: #c9cdd3; border: 1px solid #3a3e45; white-space: nowrap; }
.ad-pill.ad-live { background: #1f3a2a; border-color: #2f6b45; color: #9fd8b0; }
.ad-pill.ad-hand { background: #3a2f1f; border-color: #6b5530; color: #e0c088; }
.ad-pill.ad-model { background: #1f2b3a; border-color: #3b5f93; color: #a8c8f0; }
.ad-event { display: grid; grid-template-columns: 140px 78px 1fr auto; gap: 2px 10px; padding: 5px 0;
  border-top: 1px solid #2c2f35; align-items: baseline; }
.ad-event > .ad-time { color: #8a9099; font-size: 12px; white-space: nowrap; }
.ad-what { min-width: 0; overflow-wrap: anywhere; }
.ad-words { border-left: 3px solid #4a8fe0; background: #1f2b3a; color: #e8eaed; padding: 3px 8px;
  margin: 3px 0; white-space: pre-wrap; }
.ad-reply { border-left: 3px solid #8a9099; padding: 3px 8px; margin: 3px 0; white-space: pre-wrap; }
.ad-forms { border-left: 3px solid #5aa469; background: #17181b; padding: 3px 8px; margin: 3px 0; }
.ad-form { padding-left: 1.4em; text-indent: -1.4em; white-space: pre-wrap; }
.ad-form::before { content: '\\2713\\a0'; color: #5aa469; }
.ad-form.ad-failed::before { content: '\\2717\\a0'; color: #e07a7a; }
.ad-form .ad-value { color: #8a9099; }
.ad-form.ad-failed .ad-value { color: #e07a7a; }
details.ad-more > summary { cursor: pointer; color: #8a9099; font-size: 12px; }
details.ad-more > pre { margin: 4px 0; white-space: pre-wrap; overflow-wrap: anywhere; color: #c9cdd3;
  background: #17181b; padding: 6px 8px; border-radius: 3px; max-height: 50vh; overflow: auto; }
table.ad-table { border-collapse: collapse; margin: 4px 0 10px; font-size: 13px; }
table.ad-table td, table.ad-table th { padding: 2px 12px 2px 0; text-align: left; white-space: nowrap; }
table.ad-table th { color: #8a9099; font-weight: 400; font-size: 11px; }
.ad-hidden { color: #6b7079; }
.ad-scroll { overflow-x: auto; }
@media (max-width: 640px) {
  #admin { padding: 10px 12px 60px; }
  .ad-event { grid-template-columns: 1fr auto auto; }
  .ad-event > .ad-what { grid-column: 1 / -1; grid-row: 2; }
  button.ad-del { grid-column: 3; }
}
"
  "How an operator's page looks: one column of cards, at a desk or on a
phone.  Classes: ad-head, ad-facts, ad-card (a details), ad-name,
ad-body, ad-session, ad-pill (ad-live, ad-hand, ad-model), ad-event
(ad-time, ad-what, and a button.ad-del), ad-words, ad-reply, ad-forms
of ad-form (ad-failed, ad-value), ad-more, ad-table, ad-dim, ad-mono,
ad-warn, ad-bad.")

(defparameter *admin-script* "
(function () {
  'use strict';

  // An element: ATTRS its attributes, 'text' its text; KIDS nodes or
  // strings, which go in as text, never as markup.
  function el(tag, attrs, kids) {
    var e = document.createElement(tag);
    Object.keys(attrs || {}).forEach(function (k) {
      if (k === 'text') e.textContent = attrs[k]; else e.setAttribute(k, attrs[k]);
    });
    (kids || []).forEach(function (k) {
      if (k) e.appendChild(typeof k === 'string' ? document.createTextNode(k) : k);
    });
    return e;
  }

  function fill(e, kids) {
    e.textContent = '';
    kids.forEach(function (k) {
      if (k) e.appendChild(typeof k === 'string' ? document.createTextNode(k) : k);
    });
  }

  function answer(r) {
    if (!r.ok) return r.text().then(function (t) { throw new Error(r.status + ' ' + t.slice(0, 300)); });
    return r.json();
  }

  function get(path) {
    return fetch(path, { credentials: 'same-origin', cache: 'no-store' }).then(answer);
  }

  // JSON, which a form on someone else's page cannot send.
  function post(path, body) {
    return fetch(path, { method: 'POST', credentials: 'same-origin', cache: 'no-store',
                         headers: { 'Content-Type': 'application/json' },
                         body: JSON.stringify(body) }).then(answer);
  }

  function when(iso) {
    var d = iso ? new Date(iso) : null;
    if (!d) return '';
    if (isNaN(d.getTime())) return String(iso);
    return d.toLocaleString(undefined, { month: 'short', day: 'numeric', hour: '2-digit', minute: '2-digit', second: '2-digit' });
  }

  function ago(iso) {
    var d = iso ? new Date(iso) : null;
    if (!d || isNaN(d.getTime())) return '';
    var s = Math.max(0, Math.round((Date.now() - d.getTime()) / 1000));
    if (s < 90) return s + ' s ago';
    if (s < 5400) return Math.round(s / 60) + ' min ago';
    if (s < 129600) return Math.round(s / 3600) + ' h ago';
    return Math.round(s / 86400) + ' days ago';
  }

  function count(n, one, many) {
    return n + ' ' + (n === 1 ? one : (many || one + 's'));
  }

  function pill(text, kind) {
    return el('span', { 'class': 'ad-pill' + (kind ? ' ad-' + kind : ''), text: text });
  }

  function fact(label, value, kind) {
    return el('span', kind ? { 'class': 'ad-' + kind } : {}, [label + ' ', el('b', { text: String(value) })]);
  }

  function more(label, text) {
    return el('details', { 'class': 'ad-more' }, [el('summary', { text: label }), el('pre', { 'class': 'ad-mono', text: text })]);
  }

  function shortId(id) {
    return id && id.length > 14 ? id.slice(0, 12) + '...' : id;
  }

  // One thing a visitor did: when, a pill saying what kind, and WHAT,
  // nodes or strings.
  function eventRow(time, label, kind, what) {
    return el('div', { 'class': 'ad-event' }, [
      el('span', { 'class': 'ad-time', title: time || '', text: when(time) }),
      el('span', {}, [pill(label, kind)]),
      el('div', { 'class': 'ad-what' }, what)]);
  }

  // A card that opens: HEAD its summary's nodes, BODY what it holds.
  // OPENED, an object, remembers under KEY whether it stands open, so a
  // page drawn again leaves it as it was; SHOW runs when it opens.
  function card(head, body, opened, key, show) {
    var summary = el('summary', {}, head);
    var c = el('details', { 'class': 'ad-card' }, [summary, body]);
    c.addEventListener('toggle', function () {
      opened[key] = c.open;
      if (c.open && show) show();
    });
    if (opened[key]) c.open = true;
    return c;
  }

  // A button that deletes what BODY names at PATH once QUESTION is
  // answered yes, since nothing brings a record back; THEN runs when it
  // is gone.
  function remover(path, label, kind, question, body, then) {
    var b = el('button', { 'class': 'ad-' + kind, type: 'button', text: label });
    b.addEventListener('click', function (ev) {
      ev.preventDefault();
      ev.stopPropagation();
      if (!window.confirm(question)) return;
      b.disabled = true;
      post(path, body).then(then).catch(function (e) {
        b.disabled = false;
        window.alert('Could not delete: ' + e.message);
      });
    });
    return b;
  }

  window.visitorAdmin = { el: el, fill: fill, get: get, post: post, when: when, ago: ago, count: count,
                          pill: pill, fact: fact, more: more, shortId: shortId, eventRow: eventRow,
                          card: card, remover: remover };
})();
"
  "What an operator's page is made of, as window.visitorAdmin: el, fill,
get, post, when, ago, count, pill, fact, more, shortId, eventRow, card,
remover.  An application serves this text as a script ahead of its own.
Everything it puts on the page goes in as text, never as markup.")

(defun admin-page (title scripts &key (css ""))
  "An operator's page as HTML: TITLE, the common look with the
application's own CSS after it, a #admin for the scripts to fill, and
SCRIPTS, their addresses in order, the one serving *admin-script* first."
  (format nil "<!doctype html>
<html lang=\"en\"><head><meta charset=\"utf-8\"><title>~a</title>
<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">
<style>~a~a</style></head>
<body><div id=\"admin\">Loading...</div>
~{<script src=\"~a\"></script>~%~}</body></html>
" title *admin-css* css scripts))
