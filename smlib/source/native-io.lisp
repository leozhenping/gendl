;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :smlib)

;;
;;FLAG -- add support for Boolean Trees
;;
(defmethod write-native-file ((geometry-kernel geometry-kernel) file-name &key curves surfaces breps 
									       (file-type :ascii) 
									       quiet?)
  ;;
  ;; The four arrays are made here for the one call and go back here
  ;; however this is left; they only carry the curves, surfaces and breps,
  ;; which stay their objects'.  So does the C string of the file name.
  ;; Until 2026-12-06 a bad status was signaled with the four arrays left
  ;; allocated (a file in a directory that is not there: 675 bytes for each
  ;; write of two curves, two surfaces and three boxes, measured on SBCL),
  ;; and so was a file type there is not, which was looked at only after
  ;; the arrays were made.
  ;;
  ;; FILE-TYPE is :ascii for the kernel's text file or :binary for its
  ;; binary one (45.7 kB where the text is 104.2 kB, for the two curves,
  ;; two surfaces and three boxes above).  Until 2026-12-06 it was ignored
  ;; on the way to the kernel, and :binary wrote the text file.
  ;;
  ;; A file of that name is replaced.  Until 2026-12-06 the write was added
  ;; to the end of a file that was there (the wrapper took the kernel's
  ;; default), and read-native-file gave back what the first write held.
  ;;
  ;; A write the system does not take (a device with no room, a disk that
  ;; fills) is an error.  Until 2026-12-06 the kernel entry answered
  ;; success for it, having never looked at its stream; a kernel library
  ;; built before then still does.  What such a write leaves of the file
  ;; is left there.
  ;;
  (let ((format (ecase file-type
		  (:ascii iw-file-type#iw-ascii)
		  (:binary iw-file-type#iw-binary))))
    (dolist (object (append curves surfaces breps))
      (set-color geometry-kernel object)
      (set-level geometry-kernel object))
    (with-native-array (curve-array (make-tarraycurvep
                                     (mapcar #'(lambda (curve) (kernel-native-curve-iw geometry-kernel curve))
                                             curves))
                                    delete-tarraycurvep)
      (with-native-array (surface-array (make-tarraysurfacep
                                         (mapcar #'(lambda (surface)
                                                     (kernel-native-surface-iw geometry-kernel surface))
                                                 surfaces))
                                        delete-tarraysurfacep)
        ;; the kernel takes an array of longs here, as the read does
        (with-native-array (trees (make-tarraylong) delete-tarraylong)
          (with-native-array (brep-array (make-tarraybrepp
                                          (mapcar #'(lambda (brep) (the-object brep %native-brep%)) breps))
                                         delete-tarraybrepp)
            (let ((status (with-file-name-cstring (name file-name)
                            (iwbrepdata-write-part-to-file name curve-array surface-array trees
                                                           brep-array format))))
              (when (/= status iw-ok)
                (error "write-native-file: IwStatus not OK (~a) for ~a" status file-name))
              (unless quiet? (format t "Native SMLib file written to ~a.~%" file-name)))))))))
  
(defun native-file-binary-p (file-name)
  "True when the file FILE-NAME begins as a binary file of the kernel's own
format does, with a zero byte among its first eight; nil for any other file
and where there is none that can be opened.  A binary file begins with a
count written as eight bytes, which is the number of its curves and 42
million more (usd-brep, SmBrepData::WritePartToDB in src/SmBrepData.cpp and
SmDatabaseIO::WriteLong in src/SmDatabaseIO.cpp), so four of the eight are
zero; a text file begins with a line of text."
  (ignore-errors
    (with-open-file (in file-name :element-type '(unsigned-byte 8) :if-does-not-exist nil)
      (when in
        (let* ((bytes (make-array 8 :element-type '(unsigned-byte 8)))
               (count (read-sequence bytes in)))
          (and (find 0 bytes :end count) t))))))

(defparameter *native-file-text-header* "//[Output Summary]"
  "The line the kernel's text part file begins with (usd-brep,
SmBrepData::WritePartToDB in src/SmBrepData.cpp).")

(defun native-file-text-p (file-name)
  "True when the file FILE-NAME begins as a text part file of the kernel's own
format does, with the line *native-file-text-header*; nil for any other
file, an empty one, and where there is none that can be opened (a
directory).  A text part file with nothing in it begins so too: the line,
four counts of nothing and the count of no attributes."
  (ignore-errors
    (with-open-file (in file-name :element-type '(unsigned-byte 8) :if-does-not-exist nil)
      (when in
        (let* ((header *native-file-text-header*)
               (bytes (make-array (length header) :element-type '(unsigned-byte 8)))
               (count (read-sequence bytes in)))
          (and (= count (length header))
               (every #'(lambda (byte char) (= byte (char-code char))) bytes header)))))))

(defun check-native-file-type (caller file-name file-type &key (header? t))
  "Signal an error from CALLER unless the file FILE-NAME, when it is there, is a
file with something in it that begins as a file of FILE-TYPE (:ascii or
:binary) of the kernel's does.  With HEADER? a text file must begin with the
line of a text part file (native-file-text-p); without it, a file that is not
binary is taken for text.  A directory and an empty file are refused here,
whatever HEADER? is, before the kernel is asked.  The kernel's brep reader
(IwBrep_ReadFromFile) of usd-brep v1.0.1 did not answer no brep for them, as
read-brep-from-file once assumed: for a directory it answered a brep of
nothing, and on an empty or a one-line file it read past the end, a memory
fault that SBCL and Allegro CL turn into an error with the kernel left where
the fault found it.  The reader of v1.0.2 answers no brep for all of these;
the refusal stands for the libraries built from v1.0.1 that are about, and
says what is wrong."
  (when (probe-file file-name)
    (when (uiop:directory-exists-p file-name)
      (error "~a: ~a is a directory, not a file of the kernel's" caller file-name))
    (when (zerop (with-open-file (in file-name :element-type '(unsigned-byte 8))
                   (file-length in)))
      (error "~a: ~a is empty; no file of the kernel's is" caller file-name))
    (let ((binary? (native-file-binary-p file-name)))
      (unless (eq binary? (eq file-type :binary))
        (error "~a: ~a is ~:[not a binary file~;a binary file~]; ~
                it cannot be read with :file-type ~s"
               caller file-name binary? file-type))
      (when (and header? (eq file-type :ascii) (not (native-file-text-p file-name)))
        (error "~a: ~a is not a part file of the kernel's: it does not begin with ~s"
               caller file-name *native-file-text-header*)))))

;;
;;FLAG -- add support for Boolean Trees
;;
(defmethod read-native-file ((geometry-kernel geometry-kernel) file-name 
			     &key quiet? (file-type :ascii) (sew-and-shrink-breps? nil))
  ;;
  ;; The four arrays are made here for the one call and go back here
  ;; however this is left.  What the kernel puts in them is the caller's,
  ;; whatever status it answers.
  ;;
  ;; A read that fails has filled the arrays as far as it got (usd-brep,
  ;; SmBrepData::ReadPartFromDB in src/SmBrepData.cpp): each array is sized
  ;; at once, its places null; a curve or a surface is put in its place
  ;; when the whole of it has been read; a brep is made and put in its
  ;; place before it is read; and the first error returns, with nothing
  ;; there to delete what was read before it.  So after a bad status every
  ;; curve, surface and brep that is in the arrays is deleted here, the
  ;; places still null passed over.  Until 2026-12-05 the error was
  ;; signaled with the four arrays and all that was in them left allocated:
  ;; 213 bytes for each read of a file that is not there, and for each read
  ;; of a file cut short all of the file that came before the cut (61 kB
  ;; for half, and 117 kB for nine tenths, of a file of 104 kB with two
  ;; curves, two surfaces and three boxes; measured on SBCL).
  ;;
  ;; After a good status each curve, surface and brep is given its
  ;; finalizer before anything else is done that can signal an error.
  ;; Until then a brep that could not be sewn left the arrays, that brep
  ;; and the breps after it.
  ;;
  ;; The kernel reads the file as the type it is told and does not find
  ;; out which a file is.  Told that a binary file is text it answers
  ;; success and nothing read, and what it does with text it is told is
  ;; binary depends on the text; so a file that does not begin as its
  ;; FILE-TYPE does is an error here, before the kernel is called.  Until
  ;; 2026-12-06 :file-type was ignored on the way to the kernel, which read
  ;; and wrote text whatever was asked for.
  ;;
  ;; Read as text, a file is a part file only when it begins with the
  ;; line the kernel's text part file begins with; any other is an error
  ;; here.  The kernel reads the counts of what the file holds from the
  ;; first lines and does not look at whether it found them, so until
  ;; 2026-12-06 an empty file, a directory or a text file of anything else
  ;; read as no curves, no surfaces and no breps, with success.  A part
  ;; file written with nothing in it still begins with the line, and reads
  ;; as those three empty lists.
  ;;
  (let ((format (ecase file-type
		  (:ascii iw-file-type#iw-ascii)
		  (:binary iw-file-type#iw-binary))))
    (check-native-file-type "read-native-file" file-name file-type)
    (with-native-array (curves (make-tarraycurvep) delete-tarraycurvep)
      (with-native-array (surfaces (make-tarraysurfacep) delete-tarraysurfacep)
        (with-native-array (trees (make-tarraylong) delete-tarraylong)
          (with-native-array (breps (make-tarraybrepp) delete-tarraybrepp)
            (let ((status (with-file-name-cstring (name file-name)
                            (iwbrepdata-read-part-from-file (iw-context geometry-kernel) name
                                                            curves surfaces trees breps format))))
              (when (/= status iw-ok)
                (mapc #'delete-iwcurve (remove-if #'null-pointer-p (extract-tarraycurvep curves)))
                (mapc #'delete-iwsurface (remove-if #'null-pointer-p (extract-tarraysurfacep surfaces)))
                (mapc #'delete-iwbrep (remove-if #'null-pointer-p (extract-tarraybrepp breps)))
                (error "read-native-file: IwStatus not OK (~a) for ~a" status file-name))
              (flet ((owned (pointers type delete)
                       (mapcar #'(lambda (pointer)
                                   (let ((pointer (tag-pointer pointer type)))
                                     (finalize pointer delete)
                                     pointer))
                               pointers)))
                (let ((result (list :curves (owned (extract-tarraycurvep curves) 'iw-curve
                                                   #'(lambda (obj) (delete-iwcurve obj)))
                                    :trees (extract-tarraylong trees)
                                    :surfaces (owned (extract-tarraysurfacep surfaces) 'iw-surface
                                                     #'(lambda (obj) (delete-iwsurface obj)))
                                    :breps (owned (extract-tarraybrepp breps) 'iw-brep
                                                  #'(lambda (obj) (delete-iwbrep obj))))))
                  (when sew-and-shrink-breps?
                    (dolist (brep (getf result :breps))
                      (let ((status (iwbrep-sew-and-orient brep)))
                        (when (/= status iw-ok) (error "Could not sew and orient imported brep.~%")))))
                  (unless quiet? (format t "Native data read from ~a.~%" file-name))
                  result)))))))))
      

(defmethod read-brep-from-file ((geometry-kernel geometry-kernel) file-name &key finalize-on
                                                                                (file-type :ascii))
  ;;
  ;; FILE-TYPE is :ascii for a text file or :binary for a binary one, as
  ;; for read-native-file, and a file that does not begin as its
  ;; FILE-TYPE does is an error here, before the kernel is called.  The
  ;; file is a brep file of the kernel's (SmBrep::WriteToFile), not a part
  ;; file: it begins with the format's version, as a line of text or as a
  ;; character and a count, and a part file is not read as one.  A text
  ;; file of anything else is an error, the kernel answering no brep for
  ;; it; an empty file and a directory are refused before the kernel is
  ;; asked (check-native-file-type says why).  Until 2026-12-06 every file
  ;; was read as text.
  ;;
  ;; The kernel entry answers a null pointer when the kernel read no brep:
  ;; there is no such file, it is not a brep file, or it is cut short (seen
  ;; with usd-brep v1.0.2 for a file cut in the middle, a one-line file and
  ;; a one-byte file; the reader of v1.0.1 faulted on the last two).
  ;; That is an error here.  Until 2026-12-06 the entry answered the brep
  ;; as the failed read left it and a brep of no faces came of it, with
  ;; nothing said.  A kernel library built before then still answers so,
  ;; and with one a failed read is not seen here.
  ;;
  ;; The brep is deleted once FINALIZE-ON is garbage.  Until then that was
  ;; arranged on Allegro CL and LispWorks only, and elsewhere the brep was
  ;; never given back (55.5 kB for each read of a box, measured on SBCL).
  ;; Without FINALIZE-ON the brep is the caller's to delete.
  ;;
  (let* ((format (ecase file-type
                   (:ascii iw-file-type#iw-ascii)
                   (:binary iw-file-type#iw-binary)))
         (brep (progn
                 (check-native-file-type "read-brep-from-file" file-name file-type :header? nil)
                 (with-file-name-cstring (name file-name)
                   (iwbrep-readfromfile (iw-context geometry-kernel) name format)))))
    (when (null-pointer-p brep)
      (error "read-brep-from-file: the kernel read no brep from ~a" file-name))
    (when finalize-on
      (finalize* finalize-on #'(lambda (object)
                                 (declare (ignore object))
                                 (delete-iwbrep brep))))
    (tag-pointer brep 'iw-brep)))



