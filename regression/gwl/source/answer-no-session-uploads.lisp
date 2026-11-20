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
;; /answer saves each file of a multipart form in a directory of its own
;; before it looks for the session the form belongs to.  Until 2026-11-20
;; a form that no session answered, because it named none or named one
;; that no longer exists, was refused but its files stayed on disk.  They
;; are now removed when no session answers.  A form that a session does
;; answer keeps its files, as before: the application that asked for them
;; removes them.
;;
;; The test posts a file with no session id, with an id no session has,
;; and with the id of a session it has registered, and reports whether
;; each file is still on disk afterwards.
;;

(define-object answer-uploads-page (base-html-page))

(defun answer-uploads-body (iid filename)
  "A multipart body with an iid field when IID is given and one file part
named FILENAME."
  (let ((crlf (format nil "~c~c" #\return #\linefeed))
        (boundary *answer-body-limit-boundary*))
    (concatenate 'string
                 (if iid
                     (concatenate 'string
                                  "--" boundary crlf
                                  "Content-Disposition: form-data; name=\"iid\"" crlf crlf
                                  iid crlf)
                     "")
                 "--" boundary crlf
                 (format nil "Content-Disposition: form-data; name=\"upload\"; filename=\"~a\"" filename)
                 crlf
                 "Content-Type: application/octet-stream" crlf crlf
                 "answer-uploads test content" crlf
                 "--" boundary "--" crlf)))

(defun answer-uploads-case (iid)
  "Plist: the status of the post, and whether its file is on disk after."
  (let ((filename (format nil "answer-uploads-~36r.bin" (random (expt 36 8) (make-random-state t)))))
    (let ((status (answer-body-limit-post (answer-uploads-body iid filename))))
      ;; the worker may still be at it when the client is told
      (sleep 0.5)
      (let* ((path (answer-body-limit-file filename))
             (kept? (and (probe-file path) t)))
        (when kept?
          (ignore-errors (delete-file path))
          (ignore-errors (uiop:delete-empty-directory (uiop:pathname-directory-pathname path))))
        (list status kept?)))))

(defun answer-uploads-probes ()
  "Plist: for a form with no session id, with an unknown one and with a
registered one, the status and whether the file was kept."
  (let* ((id "ANSWERUPLOADSTEST")
         (page (make-object 'answer-uploads-page :instance-id id)))
    (gwl::register-instance! (gwl:instance-key id) (list page nil))
    (unwind-protect
         (destructuring-bind (none-status none-kept?) (answer-uploads-case nil)
           (destructuring-bind (unknown-status unknown-kept?) (answer-uploads-case "NOSUCHSESSION")
             (destructuring-bind (live-status live-kept?) (answer-uploads-case id)
               (declare (ignore live-status))
               (list :no-id-status none-status
                     :no-id-file-kept none-kept?
                     :unknown-id-status unknown-status
                     :unknown-id-file-kept unknown-kept?
                     :live-session-file-kept live-kept?))))
      (ignore-errors (gwl::clear-instance id)))))

(define-object answer-no-session-uploads (base-object)
  :computed-slots
  ((regression-test-data (answer-uploads-probes))))

(register-test-definition 'answer-no-session-uploads)
