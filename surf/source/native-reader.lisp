;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)

(define-object native-reader (geometry-kernel-mixin base-object)

  :documentation (:description "This object will reflect the contents of an iwp file containing
curves, surfaces, breps, and brep trees as sequences of GDL objects.
")

  :input-slots (("String or pathname. The location of the IWP file to be read."
                 file-name (when (the smlib-string)
                             (let ((temp-file (glisp:temporary-file)))
                               ;; one character a byte, as the native
                               ;; format writes a file to a string
                               (with-open-file (out temp-file
                                                :direction :output
                                                :if-exists :supersede
                                                :if-does-not-exist :create
                                                :external-format *native-file-external-format*)
                                 (write-string (the smlib-string) out)) temp-file)))
                ("String. Contains output from a call to (with-format (native ...) (write-the cad-output))
for an SMLib object (e.g. curve, surface, brep). Defaults to nil. If you specify this as well as a
file-name, the file-name will take precedence."
                 smlib-string nil)

                ("Keyword. :ascii to read the file as the geometry kernel's text format,
:binary to read it as its binary format, as the native format's :file-type
wrote it.  A file that does not begin as a part file of that type does is an
error.  Defaults to :ascii."
                 file-type :ascii)

		(sew-and-shrink-breps? nil))


  :computed-slots
  ((data (read-native-file (the geometry-kernel)
			   (format nil "~a"
				   (translate-logical-pathname (the file-name)))
			   :file-type (the file-type)
			   :sew-and-shrink-breps? (the sew-and-shrink-breps?)))


   (breps-list (list-elements (the breps)))

   (surfaces-list (list-elements (the surfaces)))
   )


  :objects
  (

   ("Sequence of GDL curve objects. The curves found in the IWP file."
    curves
    :type 'curve
    :sequence (:size (length (getf (the data) :curves)))
    :native-curve-iw (nth (the-child index) (getf (the data) :curves))
           )

   ("Sequence of GDL surface objects. The untrimmed ``standalone'' surfaces found in the IWP file."
    surfaces
    :type 'surface
    :sequence (:size (length (getf (the data) :surfaces)))
    :native-surface-iw (nth (the-child index) (getf (the data) :surfaces)))

   ("Sequence of GDL brep objects. The breps found in the IGES file."
    breps :type 'brep
    :from-iges? t
    :sequence (:size (length (getf (the data) :breps)))
    :%native-brep% (nth (the-child index) (getf (the data) :breps)))))


