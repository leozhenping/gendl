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
;; anywhere.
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
;; Uses only AllegroServe, net.uri, bordeaux-threads and invite-gate, so
;; it loads as a single file into an image that has invite-gate.
;;

(gwl:define-package :visitor-log
    (:export #:visitor-log #:make-visitor-log #:visitor-log-directory #:visitor-log-reads
             #:visitor-log-worth #:visitor-log-body-characters #:visitor-log-lock
             #:open-log! #:log-on? #:invitee #:admin? #:visitor-file-name #:utc-stamp
             #:query-without-invite #:query-part #:upload-type #:note! #:lines
             #:line-mark #:delete-line! #:delete-visitor! #:visitor-keys #:kept-file))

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

(defun visitor-file-name (who)
  "WHO, an invite's name or nil, as a file name: letters, digits, - and _
as they are, anything else _, and \"open-gate\" for nil."
  (if who
      (map 'string (lambda (c) (if (or (alphanumericp c) (member c '(#\- #\_))) c #\_)) who)
      "open-gate"))

(defun utc-stamp (&optional (time (get-universal-time)))
  (multiple-value-bind (second minute hour day month year) (decode-universal-time time 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ" year month day hour minute second)))

;;; Lines.

(defun query-without-invite (req)
  "REQ's query string with any invite token taken out."
  (let ((query (net.uri:uri-query (net.aserve:request-uri req))))
    (and query
         (let ((kept (remove-if (lambda (pair) (string-equal "invite=" pair :end2 (min 7 (length pair))))
                                (uiop:split-string query :separator "&"))))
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
  (merge-pathnames (format nil "~a.log" (visitor-file-name who)) (visitor-log-directory log)))

(defun note! (log gate req &key upload)
  "A line for REQ in its visitor's file, with UPLOAD, the octets of a
file they sent, kept beside it.  Nothing when LOG is off or REQ is not
worth a line.  A log that cannot be written must not cost anyone their
request: the trouble goes to *error-output*."
  (when (and (log-on? log) (or upload (worth? log req)))
    (handler-case
        (let* ((who (invitee gate req))
               (name (visitor-file-name who))
               (time (get-universal-time))
               (door (net.uri:uri-path (net.aserve:request-uri req)))
               (kept (and upload
                          (format nil "~a/~a-~a-~36r.~a" name (remove #\: (utc-stamp time))
                                  (subseq door (1+ (or (position #\/ door :from-end t) -1)))
                                  (random (expt 36 4) (make-random-state t))
                                  (upload-type log upload))))
               (line (list :time (utc-stamp time) :who who
                           :method (net.aserve:request-method req) :door door
                           :query (query-without-invite req)
                           :body (and (not upload) (read-body-text log req))
                           :upload kept :bytes (and upload (length upload)))))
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
  (let ((file (and (log-on? log) (probe-file (log-file log who)))))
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
  (bt:with-lock-held ((visitor-log-lock log))
    (let* ((lines (lines log who))
           (line (and (integerp index) (<= 0 index) (nth index lines))))
      (unless (and line (equal mark (line-mark line)))
        (error "That line is not where it was: the record has changed.  Refresh and try again."))
      (let ((file (log-file log who))
            (kept (append (subseq lines 0 index) (nthcdr (1+ index) lines)))
            (upload (getf line :upload)))
        (if kept
            (let ((anew (merge-pathnames (format nil "~a.rewrite" (visitor-file-name who))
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
Their invite stays.  What went, as (:lines n :uploads n)."
  (let ((lines 0) (uploads 0))
    (when (log-on? log)
      (bt:with-lock-held ((visitor-log-lock log))
        (let ((file (probe-file (log-file log who)))
              (kept (probe-file (merge-pathnames (format nil "~a/" (visitor-file-name who))
                                                 (visitor-log-directory log)))))
          (when file
            (setf lines (length (lines log who)))
            (delete-file file))
          (when kept
            (setf uploads (length (uiop:directory-files kept)))
            (uiop:delete-directory-tree (uiop:ensure-directory-pathname kept) :validate t)))))
    (list :lines lines :uploads uploads)))
