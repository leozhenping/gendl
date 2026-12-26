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
;; /answer saves each file of a multipart form in a directory of its own,
;; under a name made from the one its sender gave.  Until 2026-12-26 that
;; name was cut at its last slash or backslash and then parsed as a
;; namestring, so a name that a Lisp reads specially chose where the file
;; went: one beginning with a logical host the Lisp defines was opened in
;; that host's directory, not in the upload's own, and one with a wildcard
;; failed the request.  gwl::upload-file-name now keeps only ASCII letters,
;; digits, dot, hyphen and underscore.
;;
;; The test asks upload-file-name for the name it makes of several, then
;; posts files under such names to a session it has registered and reports
;; where each one is afterwards.
;;

(defparameter *answer-upload-names-given*
  (list "report.pdf"
        "C:\\Users\\ann\\report final.pdf"
        "../../etc/passwd"
        "ccl:init.lisp"
        "home:.config;x"
        "SYS:CODE;A.FASL"
        "*.txt"
        "a.txt;1"
        ".."
        "..."
        ".hidden"
        ""
        nil
        ;; a letter outside ASCII, made here so the file's own encoding
        ;; does not decide the test
        (format nil "r~csum~c.pdf" (code-char 233) (code-char 233))))

(defun answer-upload-names-made ()
  "What gwl::upload-file-name makes of each given name, and of a long one."
  (if (fboundp 'gwl::upload-file-name)
      (let ((long (funcall 'gwl::upload-file-name
                           (concatenate 'string (make-string 200 :initial-element #\a) ".bin"))))
        (list :names (mapcar #'(lambda (name) (funcall 'gwl::upload-file-name name))
                             *answer-upload-names-given*)
              :long-length (length long)
              :long-end (subseq long (max 0 (- (length long) 4)))))
      (list :names :no-such-function)))

(defun answer-upload-names-in-temporary-folder (token)
  "The files one directory below the temporary folder whose name holds TOKEN."
  (remove-if-not
   #'(lambda (path) (search token (file-namestring path)))
   (directory (merge-pathnames
               (make-pathname :directory '(:relative :wild) :name :wild :type :wild)
               (glisp:temporary-folder)))))

(defun answer-upload-names-placed (iid control)
  "Posts a file to the session IID under the name CONTROL makes of a fresh
token: :in-its-directory when it was saved one directory below the
temporary folder and nowhere else, :outside-its-directory when the name
as given, read as a logical pathname, names a file that now exists, and
:not-saved otherwise.  What it finds it removes."
  (let* ((token (string-downcase
                 (format nil "aun~36r" (random (expt 36 10) (make-random-state t)))))
         (name (format nil control token)))
    (answer-body-limit-post (answer-uploads-body iid name))
    ;; the worker may still be at it when the client is told
    (sleep 0.5)
    (let ((inside (answer-upload-names-in-temporary-folder token))
          (outside (and (find #\: name)
                        (ignore-errors (probe-file (translate-logical-pathname name))))))
      (dolist (path inside)
        (ignore-errors (delete-file path))
        (ignore-errors (uiop:delete-empty-directory (uiop:pathname-directory-pathname path))))
      (when outside (ignore-errors (delete-file outside)))
      (cond (outside :outside-its-directory)
            ((= (length inside) 1) :in-its-directory)
            (t :not-saved)))))

(defun answer-upload-names-probes ()
  (let* ((id "ANSWERUPLOADNAMESTEST")
         (page (make-object 'answer-uploads-page :instance-id id)))
    (gwl::register-instance! (gwl:instance-key id) (list page nil))
    (unwind-protect
         (list :plain (answer-upload-names-placed id "~a.bin")
               :host-ccl (answer-upload-names-placed id "ccl:~a.bin")
               :host-home (answer-upload-names-placed id "home:~a.bin")
               :host-sys (answer-upload-names-placed id "sys:~a.bin")
               :host-sys-upper (answer-upload-names-placed id "SYS:~a.bin")
               :wildcard (answer-upload-names-placed id "*~a.bin")
               :version (answer-upload-names-placed id "~a.bin;1"))
      (ignore-errors (gwl::clear-instance id)))))

(define-object answer-upload-names (base-object)
  :computed-slots
  ((regression-test-data
    (list (answer-upload-names-made)
          (answer-upload-names-probes)))))

(register-test-definition 'answer-upload-names)
