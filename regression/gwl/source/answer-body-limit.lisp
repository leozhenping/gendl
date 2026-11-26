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
;; /answer, published on every GWL server, reads a multipart body when a
;; request carries no query: a data part into memory, a file part onto
;; disk under the client's own file name, before it looks at any session.
;; AllegroServe holds a body to net.aserve::*max-request-body-bytes*, but
;; its multipart reader does not ask, so until gwl's
;; multipart-body-admissible? the limit did not reach /answer at all.
;;
;; This test sets the limit to *answer-body-limit-test-bytes* for its own
;; requests, puts back what was there, and checks that a data part and a
;; file part over it are answered 413 with nothing written, that the same
;; body on a GET is refused too, and that a file under it is read.  Since
;; 2026-11-20 a file sent with a form that no session answers is removed
;; again once the form is answered, and these posts carry no session, so
;; the file under the limit is not found afterwards either.  A
;; client that declares a body over it and waits for 100 Continue gets the
;; 413 straight away, never an invitation to send the body (Ruling 246,
;; 2026-11-16).  And a declared body followed by a CR whose LF has not come
;; yet is still answered (Ruling 284, 2026-11-17).  A request that signals
;; is reported as such rather than raising.
;;

(defparameter *answer-body-limit-test-bytes* 4096)

(defparameter *answer-body-limit-boundary* "regressionanswerboundary")

(defun answer-body-limit-body (name filename size)
  "A multipart body of one part: field NAME, a file part when FILENAME is
given, SIZE bytes of content."
  (let ((crlf (format nil "~c~c" #\return #\linefeed)))
    (concatenate 'string
                 "--" *answer-body-limit-boundary* crlf
                 (format nil "Content-Disposition: form-data; name=\"~a\"~@[; filename=\"~a\"~]"
                         name filename)
                 crlf
                 (if filename (concatenate 'string "Content-Type: application/octet-stream" crlf) "")
                 crlf
                 (make-string size :initial-element #\a)
                 crlf "--" *answer-body-limit-boundary* "--" crlf)))

(defun answer-body-limit-post (body &key (method :post))
  "The status /answer gives BODY, or :signaled."
  (handler-case
      (nth-value 1 (net.aserve.client:do-http-request
                       (format nil "http://127.0.0.1:~a/answer"
                               (gwl::server-port :server *http-server*))
                     :method method
                     :content body
                     :content-type (format nil "multipart/form-data; boundary=~a"
                                           *answer-body-limit-boundary*)))
    (error () :signaled)))

(defun answer-body-limit-await-line (stream seconds)
  "The first line STREAM has within SECONDS, or :no-answer.  By polling
LISTEN: usocket's wait-for-input came back empty at once on CCL.  On
Allegro CL by a read under a deadline instead: on its non-SMP build the
polling saw nothing for the ten seconds, a plain GET's answer included,
where the read has the line at once (2026-11-23)."
  #+allegro
  (handler-case (glisp:with-deadline (seconds)
                  (string-right-trim '(#\return) (read-line stream nil "")))
    (bt2:timeout () :no-answer))
  #-allegro
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop
      (when (listen stream)
        (return (string-right-trim '(#\return) (read-line stream nil ""))))
      (when (> (get-internal-real-time) deadline) (return :no-answer))
      (sleep 0.05))))

(defun answer-body-limit-first-line (length)
  "The first status line /answer sends a client that declares a multipart
body of LENGTH bytes, asks for 100 Continue and sends nothing yet; else
:no-answer within ten seconds, or :signaled.  Allegro's own sockets there,
since its images carry no usocket."
  (handler-case
      (let* ((port (gwl::server-port :server *http-server*))
             #-allegro (socket (usocket:socket-connect "127.0.0.1" port))
             (stream #+allegro (socket:make-socket :remote-host "127.0.0.1" :remote-port port)
                     #-allegro (usocket:socket-stream socket))
             (crlf (format nil "~c~c" #\return #\linefeed)))
        (unwind-protect
             (progn
               (format stream "POST /answer HTTP/1.1~aHost: 127.0.0.1~aContent-Type: multipart/form-data; boundary=~a~aContent-Length: ~d~aExpect: 100-continue~a~a"
                       crlf crlf *answer-body-limit-boundary* crlf length crlf crlf crlf)
               (force-output stream)
               (answer-body-limit-await-line stream 10))
          #+allegro (ignore-errors (close stream :abort t))
          #-allegro (ignore-errors (usocket:socket-close socket))))
    (error () :signaled)))

(defun answer-body-limit-split-crlf ()
  "The first status line a client gets that declares a 70000-byte body,
sends it and then a CR but not yet the LF, from a door that reads the
body; else :no-answer within ten seconds, or :signaled.  Over 64K, so on
Allegro it is the shim's reader that answers."
  (let ((path "/regression-split-crlf")
        (server *http-server*))
    (net.aserve:publish :path path :server server :content-type "text/plain"
                        :function (lambda (req ent)
                                    (let ((n (length (net.aserve:get-request-body req))))
                                      (net.aserve:with-http-response (req ent)
                                        (net.aserve:with-http-body (req ent)
                                          (format net.html.generator:*html-stream* "~d" n))))))
    (unwind-protect
         (handler-case
             (let* ((port (gwl::server-port :server server))
                    #-allegro (socket (usocket:socket-connect "127.0.0.1" port))
                    (stream #+allegro (socket:make-socket :remote-host "127.0.0.1" :remote-port port)
                            #-allegro (usocket:socket-stream socket))
                    (crlf (format nil "~c~c" #\return #\linefeed)))
               (unwind-protect
                    (progn
                      (format stream "POST ~a HTTP/1.1~aHost: 127.0.0.1~aContent-Length: 70000~a~a~a~c"
                              path crlf crlf crlf crlf (make-string 70000 :initial-element #\a) #\return)
                      ;; finish, not force: SBCL's force-output may leave
                      ;; a long write queued and unsent
                      (finish-output stream)
                      (answer-body-limit-await-line stream 10))
                 #+allegro (ignore-errors (close stream :abort t))
                 #-allegro (ignore-errors (usocket:socket-close socket))))
           (error () :signaled))
      (net.aserve:publish :path path :server server :remove t))))

(defun answer-body-limit-await-all (stream seconds)
  "All STREAM sends until it ends or SECONDS pass, as a string."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second)))
        (out (make-string-output-stream)))
    (loop
      (let ((c (read-char-no-hang stream nil :eof)))
        (cond ((eq c :eof) (return))
              (c (write-char c out))
              ((> (get-internal-real-time) deadline) (return))
              (t (sleep 0.05)))))
    (get-output-stream-string out)))

(defun answer-body-limit-pipelined ()
  "How many of two requests sent back to back on one connection, the
second straight after the first's 5-byte body, a door that reads the
body answers 200 within ten seconds; or :signaled."
  (let ((path "/regression-pipelined")
        (server *http-server*))
    (net.aserve:publish :path path :server server :content-type "text/plain"
                        :function (lambda (req ent)
                                    (let ((n (length (net.aserve:get-request-body req))))
                                      (net.aserve:with-http-response (req ent)
                                        (net.aserve:with-http-body (req ent)
                                          (format net.html.generator:*html-stream* "~d" n))))))
    (unwind-protect
         (handler-case
             (let* ((port (gwl::server-port :server server))
                    #-allegro (socket (usocket:socket-connect "127.0.0.1" port))
                    (stream #+allegro (socket:make-socket :remote-host "127.0.0.1" :remote-port port)
                            #-allegro (usocket:socket-stream socket))
                    (crlf (format nil "~c~c" #\return #\linefeed)))
               (unwind-protect
                    (progn
                      (format stream "POST ~a HTTP/1.1~aHost: 127.0.0.1~aContent-Length: 5~a~aabcde"
                              path crlf crlf crlf crlf)
                      (format stream "POST ~a HTTP/1.1~aHost: 127.0.0.1~aContent-Length: 3~aConnection: close~a~axyz"
                              path crlf crlf crlf crlf crlf)
                      (finish-output stream)
                      (let ((text (answer-body-limit-await-all stream 10)))
                        (loop with start = 0
                              for pos = (search "HTTP/1.1 200" text :start2 start)
                              while pos count t do (setq start (1+ pos)))))
                 #+allegro (ignore-errors (close stream :abort t))
                 #-allegro (ignore-errors (usocket:socket-close socket))))
           (error () :signaled))
      (net.aserve:publish :path path :server server :remove t))))

(defun answer-body-limit-file (filename)
  "Where gwl saved an upload named FILENAME: in a directory of its own
under the temporary folder (since 2026-11-19); when it was not saved, a
path that does not exist."
  (or (first (directory (merge-pathnames
                         (make-pathname :directory '(:relative :wild)
                                        :defaults (pathname filename))
                         (glisp:temporary-folder))))
      (merge-pathnames filename (glisp:temporary-folder))))

(defun answer-body-limit-probes ()
  "Run the four requests under the test's limit; answer a plist of what
each got and whether the over-limit file reached the disk."
  (let ((over (* 2 *answer-body-limit-test-bytes*))
        (under (floor *answer-body-limit-test-bytes* 4))
        (over-file (format nil "answer-body-limit-over-~36r.bin" (random (expt 36 8) (make-random-state t))))
        (under-file (format nil "answer-body-limit-under-~36r.bin" (random (expt 36 8) (make-random-state t))))
        (bound? (boundp 'net.aserve::*max-request-body-bytes*))
        (old nil))
    (when bound? (setq old (symbol-value 'net.aserve::*max-request-body-bytes*)))
    (unwind-protect
         (progn
           (setf (symbol-value 'net.aserve::*max-request-body-bytes*) *answer-body-limit-test-bytes*)
           (list :data-over (answer-body-limit-post (answer-body-limit-body "a" nil over))
                 :file-over (answer-body-limit-post (answer-body-limit-body "a" over-file over))
                 :over-written? (and (probe-file (answer-body-limit-file over-file)) t)
                 :get-over (answer-body-limit-post (answer-body-limit-body "a" nil over) :method :get)
                 :file-under (answer-body-limit-post (answer-body-limit-body "a" under-file under))
                 :under-written? (and (probe-file (answer-body-limit-file under-file)) t)
                 :continue-over (answer-body-limit-first-line over)))
      (if bound?
          (setf (symbol-value 'net.aserve::*max-request-body-bytes*) old)
          (makunbound 'net.aserve::*max-request-body-bytes*))
      (dolist (file (list over-file under-file))
        (let ((path (answer-body-limit-file file)))
          (when (probe-file path)
            (ignore-errors (delete-file path))
            ;; the upload's own directory, now empty
            (ignore-errors
             (uiop:delete-empty-directory (uiop:pathname-directory-pathname path)))))))))

(define-object answer-body-limit (base-object)

  :computed-slots
  ((probes (answer-body-limit-probes))

   ;; under the image's own limit, so outside the probes' 4096
   (split-crlf (answer-body-limit-split-crlf))

   ;;
   ;; Keywords rather than T/NIL, so a failure names the aspect that broke.
   ;;
   (regression-test-data
    (let ((p (the probes)))
      (list (if (eql (getf p :data-over) 413) :data-over-refused  :data-over-read)
            (if (eql (getf p :file-over) 413) :file-over-refused  :file-over-read)
            (if (getf p :over-written?)       :over-file-written  :nothing-written)
            (if (eql (getf p :get-over) 413)  :get-over-refused   :get-over-read)
            (if (getf p :under-written?)      :under-file-written :under-file-missing)
            ;; Ruling 246: a client waiting for 100 Continue on a body over
            ;; the limit is answered 413 at once, never invited to send it
            (let ((line (getf p :continue-over)))
              (cond ((not (stringp line))           line)
                    ((search " 413" line)           :continue-over-refused)
                    ((search " 100" line)           :continue-over-invited)
                    (t                              :continue-over-other)))
            ;; Ruling 284: a CR after a declared body with its LF not yet
            ;; come must not fail the request (unread-char of nil)
            (let ((line (the split-crlf)))
              (cond ((not (stringp line))           line)
                    ((search " 200" line)           :split-crlf-answered)
                    ((string= line "")              :split-crlf-unanswered)
                    (t                              :split-crlf-other))))))))

(register-test-definition 'answer-body-limit)

;;
;; Two requests sent back to back on one kept-alive connection, the second
;; straight after the first's small body, are both answered (2026-11-26).
;; Not registered on Allegro CL's non-SMP Lisp: there a POST whose small
;; body the built-in aserve reads is not answered at all when its client
;; runs in the same image (one from outside is, at once), so the probe
;; would measure the test rig.  The SMP Lisp runs it.
;;
(define-object pipelined-requests (base-object)

  :computed-slots
  ((answered (answer-body-limit-pipelined))

   (regression-test-data
    (list (case (the answered)
            (2 :pipelined-answered)
            (1 :pipelined-first-only)
            (0 :pipelined-unanswered)
            (t (the answered)))))))

#-(and allegro (not smp)) (register-test-definition 'pipelined-requests)
