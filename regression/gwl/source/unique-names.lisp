;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;; Names that must not repeat (2026-11-19).  glisp:temporary-file used
;;; to name its file by a gensym alone, and gwl saved an uploaded file in
;;; the temporary folder under whatever its sender called it, superseding:
;;; two requests could be handed one file.  glisp:unique-name now makes
;;; the names of temporary files, and each multipart submission's files
;;; go into a directory of their own.
;;;
;;; The test makes names and temporary files from several threads at once
;;; and wants every one distinct, and sends /answer two uploads of one
;;; file name and wants both kept, each with its own content.  The two
;;; uploads are sent for a session the test registers: since 2026-11-20
;;; the files of a form no session answers are removed.  It uses the post
;;; of answer-body-limit.lisp.

(define-object unique-names-page (base-html-page))

(defun unique-names-body (iid filename size)
  "A multipart body of an iid field and one file part named FILENAME,
SIZE bytes long."
  (let ((crlf (format nil "~c~c" #\return #\linefeed))
        (boundary *answer-body-limit-boundary*))
    (concatenate 'string
                 "--" boundary crlf
                 "Content-Disposition: form-data; name=\"iid\"" crlf crlf
                 iid crlf
                 "--" boundary crlf
                 (format nil "Content-Disposition: form-data; name=\"a\"; filename=\"~a\"" filename)
                 crlf
                 "Content-Type: application/octet-stream" crlf crlf
                 (make-string size :initial-element #\a) crlf
                 "--" boundary "--" crlf)))

(defun unique-names-from-threads (threads count function)
  "List of what FUNCTION answered, called COUNT times in each of THREADS
threads at once."
  (let* ((made (make-array threads :initial-element nil))
         (workers (mapcar #'(lambda (n)
                              (bt2:make-thread
                               #'(lambda ()
                                   (dotimes (i count)
                                     (push (funcall function) (aref made n))))
                               :name "unique-names-test"))
                          (list-of-numbers 0 (1- threads)))))
    (mapc #'bt2:join-thread workers)
    (apply #'append (coerce made 'list))))

(defun unique-names-distinct (strings)
  "How many different strings STRINGS holds."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (string strings) (setf (gethash string table) t))
    (hash-table-count table)))

(defun unique-names-cases (&key (threads 8) (names 5000) (files 200))
  "Plist: names made and how many are distinct; whether each holds only
lower-case letters, digits and hyphens; temporary files made, how many
names are distinct and how many of the files exist; and, of two uploads
sent under one file name, how many were kept and their sizes."
  (let* ((all-names (unique-names-from-threads threads names #'glisp:unique-name))
         (plain? (every #'(lambda (name)
                            (every #'(lambda (char)
                                       (or (char<= #\a char #\z)
                                           (digit-char-p char)
                                           (char= char #\-)))
                                   name))
                        all-names))
         (all-files (unique-names-from-threads
                     threads files
                     #'(lambda () (glisp:temporary-file :extension "tmp" :create? t))))
         (existing (count-if #'probe-file all-files))
         (filename (format nil "~a.bin" (glisp:unique-name "same-name"))))
    (dolist (file all-files) (ignore-errors (delete-file file)))
    (let* ((iid "UNIQUENAMESTEST")
           (page (make-object 'unique-names-page :instance-id iid)))
      (gwl::register-instance! (gwl:instance-key iid) (list page nil))
      (unwind-protect
           (progn
             (answer-body-limit-post (unique-names-body iid filename 10))
             (answer-body-limit-post (unique-names-body iid filename 20)))
        (ignore-errors (gwl::clear-instance iid))))
    (let* ((saved (directory (merge-pathnames
                              (make-pathname :directory '(:relative :wild)
                                             :defaults (pathname filename))
                              (glisp:temporary-folder))))
           (sizes (sort (mapcar #'(lambda (path)
                                    (with-open-file (in path :element-type '(unsigned-byte 8))
                                      (file-length in)))
                                saved)
                        #'<)))
      (dolist (path saved)
        (ignore-errors (delete-file path))
        (ignore-errors
         (uiop:delete-empty-directory (uiop:pathname-directory-pathname path))))
      (list :names-made (length all-names)
            :names-distinct (unique-names-distinct all-names)
            :names-plain (if plain? :plain :not-plain)
            :files-made (length all-files)
            :files-distinct (unique-names-distinct all-files)
            :files-existing existing
            :same-name-uploads-kept (length saved)
            :their-sizes sizes))))


(define-object unique-names ()
  :computed-slots
  ((regression-test-data (unique-names-cases))))

(register-test-definition 'unique-names)
