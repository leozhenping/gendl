;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :cl-lite)

(defun cl-lite (pathname &rest args)
  "
   Traverses pathname in an alphabetical depth-first order, compiling
   and loading any lisp files found in source/ subdirectories. A lisp
   source file will only be compiled if it is newer than the
   corresponding compiled fasl binary file, or if the corresponding
   compiled fasl binary file does not exist. A bin/source/ will be
   created, as a sibling to each source/ subdirectory, to contain the
   compiled fasl files.

   If the :create-fasl? keyword argument is specified as non-nil, a
   concatenated fasl file, named after the last directory component of
   pathname, will be created in the (glisp:temporary-directory). 

   [Note: this new documentation still needs proper formatting]

   If the :create-asd-file? keyword argument is specified as non-nil,
   a .asd file suitable for use with ASDF will be emitted into the
   directory indicated by the pathname argument. Note that
   ASDF (Another System Definition Utility), possibly with help of
   Quicklisp, is (as of 2013-03-12) the recommended way for handling
   Common Lisp system modules. As of version 2.31.9, ASDF is also
   capable of generating fasl \"bundle\" files as with
   the :create-fasl? argument to cl-lite.

   For the :author, :version, and :license arguments in the generated
   .asd file, the files author.sexp, version.sexp, and license.sexp,
   respectively, are consulted, if they exist (a legacy .isc file of
   the same name is read when no .sexp exists; see `metadata-file').
   They are searched for first in the codebase toplevel directory
   (the pathname argument to this function), then in the
   (user-homedir-pathname). Optional system-name.sexp (overriding the
   .asd system name) and source-dirs.sexp (replacing the default
   (\"source\" \"icons\") list) are read from the codebase toplevel
   directory only (never from (user-homedir-pathname)). The version
   defaults to the current ISO-8601 date without dashes, e.g. \"20130312\".

   Optional additional-asd-code.sexp verbatim forms are checked for
   balanced forms only with `*read-suppress*' true (token-level reader
   errors such as unknown packages or trailing dots fail at system load
   time).

   Generated .asd files are staged to a unique sibling temporary file
   (type \"asd-tmp\") and atomically renamed into place via
   `uiop:rename-file-overwriting-target'. Because a new file is renamed
   over the target in a writable directory, a symlinked .asd is replaced
   by a regular file, file permissions follow the process umask, a
   read-only .asd in a writable directory is replaced, and a read-only
   directory refuses generation while leaving any existing .asd intact.

   Symlinked source files are preserved when enumerating files, while
   symlinked directories are classified by the link's own name (both for
   .asd generation and direct cl-lite loading): for example, a link named
   lib pointing at ext/source is skipped as non-source, whereas a source
   directory whose truename resolves outside the codebase truename is
   rejected during .asd generation uniformly across SBCL, CCL, and
   Allegro CL (because component paths must stay relative to the root),
   and loaded directly with fasls placed beside the link's target.
   Component paths inside a codebase resolve through the directory's
   truename uniformly across SBCL, CCL, and Allegro CL (so a linked
   subdirectory carries its target's relative path, and two source
   directories whose truenames match emit duplicate component entries that
   ASDF rejects at load time).

   Please see the Genworks Documentation for an overview of Quicklisp
   and ASDF, and see the Quicklisp and ASDF project documentation for
   detailed information. The source code for Quicklisp and ASDF should
   also be included with your Gendl distribution, and these are
   typically loaded by default into the development environment.

   For additional inputs to the cl-lite function, please see
codebase-directory-node object for additional inputs (which can be
given as keyword args to this function)."
  (glisp:begin-redefinitions-ok)
  (let ((result
         (let ((package-file-ht (glisp:make-sans-value-equalp-hash-table)))
           (remf args :show-redefinition-warnings? )
           (with-compilation-unit ()
             (let ((object (apply #'make-object 'codebase-directory-node :pathname pathname args)))
               (unless nil ;;(the-object object dry-run?)
                 (the-object object (compile-and-load :package-file-ht package-file-ht
                                                      :source-map (make-hash-table :test #'equal))))
               (when (the-object object create-asd-file?)
                 (the-object object (write-asd-file))))))))
    (glisp:end-redefinitions-ok)
    result))


(defun cl-patch (pathname &rest args)
  " 
   Traverses pathname in a manner identical to cl-lite, but only those
   files for which the source is newer than the corresponding fasl
   binary file (or for which the corresponding fasl binary file does
   not exist) will be loaded. Use this for incremental updates where
   the unmodified source files do not depend on the modified source
   files."
  (apply #'cl-lite pathname :load-always? nil args))


(defun cl-config (pathname-host config-name &key create-fasl?)
  (let* ((base-dir (pathname-directory
                    (translate-logical-pathname pathname-host)))
         (base-device (pathname-device 
                       (translate-logical-pathname pathname-host)))
         
         (config-spec (glisp:sexpr-from-file (make-pathname :directory (append base-dir (list "configs"))
						      :device base-device
						      :name config-name
						      :type "config")))
         (bin-files
          (apply #'append
                 (mapcar #'cl-lite 
                         (mapcar #'(lambda(component)
                                     (make-pathname :directory (append base-dir component)
                                                    :device base-device))
                                 config-spec)))))
      
    (when create-fasl?
      (glisp:concatenate-fasls bin-files (make-pathname :directory (append base-dir (list "configs"))
                                                        :device base-device
                                                        :name config-name
                                                        :type glisp:*fasl-extension*)))))


(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-object directory-node nil

    :input-slots
    (pathname
     (pathname-root (the pathname))
     (strings-for-display (format nil "~a" (the :local-name)))
     (subdir-type 'directory-node)
     (additional-parameters nil)
     (dry-run? nil))

    :computed-slots
    ((device (pathname-device (the ppathname)))

     (ppathname (probe-file (translate-logical-pathname (pathname (the pathname)))))
     

     (contents (sort (%cl-lite-directory-list (the ppathname))
                     #'(lambda (x y)
                         (string< (file-namestring x) (file-namestring y)))))
     (local-name (lastcar (pathname-directory (or (the ppathname) (the pathname)))))
     (subdir-pathnames (mapcar #'pathname-directory
                               (remove-if-not #'glisp:file-directory-p (the contents))))




     )

    :trickle-down-slots
    (device)

    :objects
    ((subdirs :type (the :subdir-type)
              :sequence (:size (length (the :subdir-pathnames)))
	      :pathname-root (the pathname-root)
              :pathname (make-pathname
                         :device (the :device)
                         :directory (nth (the-child :index) (the :subdir-pathnames)))
	      :pass-down (dry-run?)
              :parameters (the :additional-parameters)))))


(defun asd-generator (pathname)
  (the-object (make-object 'asd-generator :pathname pathname) generate-all!))
    
(define-object asd-generator (directory-node)

  :computed-slots
  ((local-asd-files
    (remove-if-not #'(lambda(item) (string-equal (pathname-type item) "asd"))
		   (the contents)))
     
   (all-asd-files (apply #'append (the local-asd-files)
			 (mapsend (the subdirs) :all-asd-files)))


   (directories-in-need (mapcar #'(lambda(asd-file)
				    (make-pathname :defaults asd-file
						   :name nil :type nil))
				(the all-asd-files)))

   (subdir-type 'asd-generator))


  :functions
  ((generate-all!
    ()
    (dolist (directory (the directories-in-need))
      (cl-lite directory :create-asd-file? t)))))




(defun metadata-file (pathname)
  "Pathname or nil. PATHNAME names a codebase metadata file by its
legacy extension, e.g. #p\"depends-on.isc\"; answers the same name
with the extension sexp when that file exists, else the .isc file when
it exists, else nil.  Since 2026-10-07 the metadata files of a cl-lite
codebase (author, version, license, description, depends-on,
defsystem-depends-on, additional-asd-code, around-compile,
system-name, source-dirs, file-ordering, ignore-list, system-ordering)
are .sexp files; a .isc
file is still read for compatibility, and a .sexp beside it wins."
  (let ((sexp (make-pathname :type "sexp" :defaults pathname)))
    (cond ((probe-file sexp) sexp)
          ((probe-file pathname) pathname))))

(defun metadata-sexpr-from-file (pathname)
  "The first s-expression in the metadata file `metadata-file' finds
for PATHNAME, or nil when there is none."
  (let ((file (metadata-file pathname)))
    (when file (glisp:sexpr-from-file file))))

(defun %read-validated-metadata-sexpr (dir name validator error-msg)
  (let ((file (metadata-file (merge-pathnames (make-pathname :name name :type "isc") dir))))
    (when file
      (let* ((*read-eval* nil)
             (val (with-open-file (in file :external-format :utf-8)
                    (read in nil :%cl-lite-eof%))))
        (when (eq val :%cl-lite-eof%)
          (error "Empty ~a metadata file ~a." name file))
        (unless (funcall validator val)
          (error "~a (in ~a, got ~s)." error-msg file val))
        val))))

(defun %read-system-name-file (dir)
  (%read-validated-metadata-sexpr
   dir "system-name"
   #'(lambda (v)
       (and (stringp v)
            (plusp (length v))
            (not (some #'(lambda (ch)
                           (or (<= (char-code ch) 32)
                               (find ch "/\\:;\"()")))
                       v))))
   "Invalid system-name.sexp: expected a non-empty string without whitespace or delimiter characters"))

(defun %read-source-dirs-file (dir)
  (%read-validated-metadata-sexpr
   dir "source-dirs"
   #'(lambda (v)
       (and (consp v)
            (null (cdr (last v)))
            (every #'(lambda (item) (and (stringp item) (plusp (length item)))) v)))
   "Invalid source-dirs.sexp: expected a non-empty proper list of non-empty directory name strings"))

(defun %validate-feature-expression (expr &optional context)
  "Validate EXPR as a strict `uiop:featurep' feature expression (keyword or
proper `(:not x)', `(:and ...)', `(:or ...)' forms)."
  (cond
    ((keywordp expr) t)
    ((consp expr)
     (unless (null (cdr (last expr)))
       (error "Invalid :if-feature dotted expression ~s~@[ in ~s~]." expr context))
     (case (first expr)
       (:not
        (unless (and (consp (cdr expr)) (null (cddr expr)))
          (error "Malformed :not :if-feature expression ~s~@[ in ~s~]; expected (:not expr)."
                 expr context))
        (%validate-feature-expression (second expr) context))
       ((:and :or)
        (dolist (sub (rest expr) t)
          (%validate-feature-expression sub context)))
       (t
        (error "Invalid :if-feature expression ~s~@[ in ~s~]; expected a keyword or (:not ...), (:and ...), (:or ...) form."
               expr context))))
    (t
     (error "Invalid :if-feature expression ~s~@[ in ~s~]; expected a keyword or (:not ...), (:and ...), (:or ...) form."
            expr context))))

(defun %parse-ordering-entry (entry)
  "Parse a validated file-ordering ENTRY into (values stem expr has-if-feature-p)."
  (cond
    ((stringp entry)
     (values entry nil nil))
    ((consp entry)
     (unless (null (cdr (last entry)))
       (error "Malformed dotted file-ordering entry ~s." entry))
     (multiple-value-bind (name opts)
         (cond
           ((and (eq (first entry) :file) (stringp (second entry)))
            (values (second entry) (cddr entry)))
           ((stringp (first entry))
            (values (first entry) (cdr entry)))
           (t
            (error "Unsupported file-ordering entry ~s." entry)))
       (let ((feat-expr nil)
             (seen-if? nil))
         (do ((tail opts (cddr tail)))
             ((null tail))
           (unless (consp (cdr tail))
             (error "Malformed option plist in file-ordering entry ~s." entry))
           (let ((key (first tail))
                 (val (second tail)))
             (unless (eq key :if-feature)
               (error "Unsupported option ~s in file-ordering entry ~s; only :if-feature is supported."
                      key entry))
             (when seen-if?
               (error "Duplicate :if-feature option in file-ordering entry ~s." entry))
             (%validate-feature-expression val entry)
             (setq seen-if? t
                   feat-expr val)))
         (values name feat-expr seen-if?))))
    (t (error "Unsupported file-ordering entry ~s." entry))))

(defun %ordering-entry-name (entry)
  "Return the source file stem string from a validated file-ordering ENTRY."
  (nth-value 0 (%parse-ordering-entry entry)))

(defun %ordering-entry-if-feature (entry)
  "Return (values expr present-p) for any validated :if-feature option in ENTRY."
  (multiple-value-bind (name expr present-p) (%parse-ordering-entry entry)
    (declare (ignore name))
    (values expr present-p)))

(defun %feature-expression-p (expr)
  "Evaluate a strict `uiop:featurep'-compatible feature expression EXPR against *FEATURES*."
  (%validate-feature-expression expr)
  (cond
    ((keywordp expr)
     (not (null (member expr *features*))))
    ((consp expr)
     (ecase (first expr)
       (:not (not (%feature-expression-p (second expr))))
       (:and (every #'%feature-expression-p (rest expr)))
       (:or (some #'%feature-expression-p (rest expr)))))))

(define-condition unmatched-component-error (error)
  ((binary :initarg :binary :reader unmatched-component-binary)
   (base-dir :initarg :base-dir :reader unmatched-component-base-dir))
  (:documentation "Signaled when a compiled component pathname cannot be matched back to a discovered source file in base-dir during .asd generation.")
  (:report (lambda (c stream)
             (format stream "Could not match compiled component ~s to a source file in ~a; refusing to drop component options."
                     (unmatched-component-binary c)
                     (unmatched-component-base-dir c)))))

(define-condition duplicate-component-error (error)
  ((binary :initarg :binary :reader duplicate-component-binary)
   (existing-source :initarg :existing-source :reader duplicate-component-existing-source)
   (new-source :initarg :new-source :reader duplicate-component-new-source))
  (:documentation "Signaled when two source files map to the same compiled component pathname during .asd generation or direct cl-lite loading.")
  (:report (lambda (c stream)
             (format stream "Two source files (~a and ~a) map to compiled component ~s; refusing to overwrite component entry."
                     (duplicate-component-existing-source c)
                     (duplicate-component-new-source c)
                     (duplicate-component-binary c)))))

(defun %record-component-source (source-map output-file file)
  "Record FILE for OUTPUT-FILE in SOURCE-MAP, signaling duplicate-component-error on distinct collisions."
  (when source-map
    (let ((prev (gethash output-file source-map)))
      (when (and prev (not (equal prev file)))
        (error 'duplicate-component-error
               :binary output-file
               :existing-source prev
               :new-source file))
      (setf (gethash output-file source-map) file))))

(defun %cl-lite-entry-exists-p (path)
  "True unless PATH names nothing, or is a symlink whose target does not exist.
That is probe-file's own rule, except on dotcl (0.1.35 to 0.1.37-rc), whose
probe-file, truename and file-write-date all answer for a dangling symlink;
opening one fails there as it should.  The lock files Emacs leaves beside a
file being edited (.#name.lisp) are such links."
  #-dotcl (probe-file path)
  #+dotcl (and (probe-file path)
               (or (uiop:directory-exists-p path)
                   (ignore-errors
                    (with-open-file (in path :element-type '(unsigned-byte 8))
                      (declare (ignorable in))
                      t)))))

(defun %cl-lite-directory-list (pathspec)
  "List directory entries under PATHSPEC without resolving symlinked source files.
Dangling symlinks are dropped on every implementation. Directories
are classified by each symlink's own name for both direct loads and .asd generation:
non-source directory links are skipped, while source directory links write fasls beside
their target on direct load and links resolving outside the codebase root are rejected
when generating .asd files."
  (remove-if-not #'%cl-lite-entry-exists-p
                 #+ccl
                 (mapcar #'(lambda (p)
                             (if (glisp:file-directory-p p)
                                 (uiop:ensure-directory-pathname p)
                                 p))
                         (directory (merge-pathnames glisp::*wild-entry* pathspec)
                                    :directories t
                                    :follow-links nil))
                 #-ccl
                 (glisp:directory-list pathspec)))

(defun %component-spec-from-binary (binary sources if-features base-dir &optional source-map)
  "Resolve BINARY pathname back to its relative ASDF component spec against SOURCES."
  (let* ((bdir (pathname-directory binary))
         (n (length bdir))
         ;; Only remove the cl-lite 'bin' parent directory added immediately above leaf dir.
         (stripped-dir (if (and (>= n 2)
                                (string-equal (nth (- n 2) bdir) "bin"))
                           (append (subseq bdir 0 (- n 2)) (last bdir))
                           bdir))
         (bin-no-bin (make-pathname :directory stripped-dir :defaults binary))
         (source (or (and source-map (gethash binary source-map))
                     (find-if #'(lambda (s)
                                  (and (equal (pathname-directory s)
                                              (pathname-directory bin-no-bin))
                                       (string= (pathname-name s)
                                                (pathname-name bin-no-bin))))
                              sources))))
    (unless source
      (error 'unmatched-component-error :binary binary :base-dir base-dir))
    (let* ((true-base (uiop:ensure-directory-pathname (truename base-dir)))
           (true-src-dir (uiop:ensure-directory-pathname
                          (truename (uiop:pathname-directory-pathname source))))
           (dir-rel-pathname (pathname (enough-namestring true-src-dir true-base)))
           (rel-pathname (make-pathname :name (pathname-name source)
                                        :type nil
                                        :directory (pathname-directory dir-rel-pathname)
                                        :defaults dir-rel-pathname))
           (raw-namestring (replace-substring (namestring rel-pathname) "\\" "/"))
           (namestring (if (eq (car (pathname-directory dir-rel-pathname)) :absolute)
                           (error "cl-lite: component path ~s is not relative to ~a (symlinked source directories are not supported in generated .asd files)."
                                  raw-namestring base-dir)
                           raw-namestring))
           (feature-entry (assoc source if-features :test #'equal))
           (comp-type (if (string-equal (pathname-type source) "lisp")
                          :file
                          (make-keyword (pathname-type source)))))
      (if feature-entry
          (list comp-type namestring :if-feature (cdr feature-entry))
          (list comp-type namestring)))))

(defun %cl-lite-urandom-u32 ()
  "Return a 32-bit unsigned integer from /dev/urandom when readable, or NIL."
  (ignore-errors
    (with-open-file (in #P"/dev/urandom"
                        :direction :input
                        :element-type '(unsigned-byte 8))
      (let ((b0 (read-byte in))
            (b1 (read-byte in))
            (b2 (read-byte in))
            (b3 (read-byte in)))
        (logior (ash b0 24) (ash b1 16) (ash b2 8) b3)))))

(define-condition cl-lite-file-error (simple-error file-error)
  ()
  (:report (lambda (c s)
             (apply #'format s
                    (simple-condition-format-control c)
                    (simple-condition-format-arguments c)))))

(defun %cl-lite-temp-suffix (rng attempt &optional (urandom (%cl-lite-urandom-u32)) (pid (glisp:get-pid)))
  "Return a 32-bit unsigned suffix mixing urandom, process id, RNG, and attempt."
  (logand #xffffffff
          (logxor (or urandom 0)
                  (logand #xffffffff (or pid 0))
                  (random #x100000000 rng)
                  (ash attempt 24))))

(define-object codebase-directory-node (directory-node)

  :documentation (:description "Models a filesystem directory for use by the cl-lite program.")

  :functions ((read-metadata-file 
	       (name)
	       (let ((files-to-check 
		      (mapcar #'(lambda(path)
				  (merge-pathnames (make-pathname :type "isc") 
						   (merge-pathnames name path)))
			      (list (the pathname) (user-homedir-pathname)))))
		 (dolist (file files-to-check)
		   (when (metadata-file file)
		     (return (metadata-sexpr-from-file file)))))))

  :input-slots
  (
   (description (concatenate 'string
			     "The Gendl™ "
			     (or (the (read-metadata-file "description"))
				 (format nil "~a Subsystem" (the local-name)))))
   (author (or (the (read-metadata-file "author")) "Genworks International"))
   (version (or (the (read-metadata-file "version"))
                (replace-substring (iso-8601-date (get-universal-time)) "-" "")))
   (license (or (the (read-metadata-file "license"))
		"Affero Gnu Public License (http://www.gnu.org/licenses/)"))

   ("Plist of keywords and lists of strings. Maps directory names to their default type classifications. A codebase-local `source-dirs.sexp' (list of strings) replaces the default `(\"source\" \"icons\")' source directory list."
    type-mapping (let ((dirs (and (the ppathname)
                                  (%read-source-dirs-file (the ppathname)))))
                   (list :tables '(("tables") ("table"))
                         :source (list (or dirs '("source" "icons"))
                                       '("lisp" "cl" "gdl" "gendl"))
                         :qa '(("qa") ("lisp"))
                         :exercises '(("exercises")))))
   ("List of strings. Identifies the names of directories considered to hold binaries.
Default is (list \"bin\" \"patch\")"
    bin-subdir-names (list "bin" "patch"))
   
   ("List of strings. Identifies the names of directories which are part of a vc-system control files
and therefore should be treated as special subdirectories. 
Default is (list \"CVS\")"
    special-subdir-names (list "CVS"))
   
   
   (fasl-type glisp:*fasl-extension*)

   ("String or pathname object. Designates the pathname for the filesystem directory in which
the built concatenated fasls are written. Defaults to <tt>(glisp:temporary-folder)</tt>" 
    fasl-output-path (glisp:temporary-folder))
   
   (fasl-output-device (pathname-device (the fasl-output-path)))
   
   (fasl-output-directory (pathname-directory (the fasl-output-path)))
   
   ("String. Names the built concatenated fasl when <tt>(the create-fasl?)</tt> is non-nil,
AND the generated .asd file -- and therefore the ASDF system name -- when
<tt>(the create-asd-file?)</tt> is non-nil. Defaults to <tt>system-name.sexp</tt>
in the codebase directory, falling back to <tt>(the local-name)</tt> (the directory
basename). Override it via <tt>system-name.sexp</tt> or as a keyword argument to the
cl-lite function when a codebase needs a system name different from its
directory name -- e.g. two same-named fork directories whose systems must coexist
in one image and one Quicklisp local-projects registry.
"
    fasl-output-name (or (and (the ppathname)
                              (%read-system-name-file (the ppathname)))
                          (the local-name)))
   
   ("String. Names the fasl extension used by the compiler. Defaults to the local fasl output type."
    fasl-output-type glisp:*fasl-extension*)
   
   (parent-dir (the :parent))
   
   ("List of strings. Lists directory names which should be ignored as having 
compilable source code for the build."
    source-files-to-ignore (list "system"))
   
   ("Boolean. Determines whether to write a concatenated fasl for the build. Defaults to nil.

NOTE: this is not currently supported in cl-lite.
"
    create-fasl? nil)

   (create-asd-file? nil)
   
   (dry-run? (the create-asd-file?))
   
   ("Boolean. Determines whether to load the individual compiled fasls even if the source has not changed.
Defaults to nil (i.e. we assume we are loading into a clean system and need all the initial definitions.)."
    load-always? t)

   (encoding-line ";;;; -*- coding: utf-8 -*-")

   )

  :computed-slots
  ((local-name (lastcar (pathname-directory
                         (if (the parent-dir)
                             (pathname (the pathname))
                             (or (the ppathname) (the pathname))))))
   (strings-for-display (let ((string (enough-namestring (the pathname) (the pathname-root))))
			  (if (string-equal string "")
			      (string-append (lastcar (pathname-directory (the pathname))) "/")
			      string)))

   (additional-parameters (list :type-mapping (the :type-mapping)
                                :bin-subdir-names (the :bin-subdir-names)
                                :special-subdir-names (the :special-subdir-names)
                                :fasl-type (the :fasl-type) :load-always?
                                (the :load-always?)))
   (subdir-type 'codebase-directory-node)
   (subdir-pathnames (the :subdir-computation :subdir-pathnames))
   (type-matches (the :subdir-computation :type-matches))
   (relevant-files (the :file-computation :relevant-files))
   (binary-directory (let ((base-dir (pathname-directory (the :ppathname))))
                       (let ((binary-directory
                              (make-pathname
                               :device (the :device)
                               :directory (append
                                           (butlast base-dir)
                                           (list "bin" (lastcar base-dir))))))
                         (unless (the dry-run?)
			   (format t "~&*** Creating ~s~%" binary-directory)
			   (ensure-directories-exist binary-directory))
                         (pathname-directory binary-directory))))
   (local-package-files (remove-if-not
                         #'(lambda (file)
                             (and (string-equal (pathname-name file) "package")
                                  (or (string-equal (pathname-type file) "lisp")
                                      (string-equal (pathname-type file)
                                                    "cl"))))
                         (the :contents)))
   (package-files (sort
                   (flatten (append (the :local-package-files)
                                    (mapcar #'(lambda
                                                  (subdir)
                                                (the-object
                                                 subdir
                                                 :package-files))
                                            (list-elements (the :subdirs)))))
                   #'string<
                   :key #'pathname-name))
   
   (asd-file (let ((asd-file-name 
		    (make-pathname :name (the fasl-output-name)
				   :type "asd")))
	       (or (and (the ppathname)
			(merge-pathnames asd-file-name (the ppathname)))
		   (error "Could not create ~a in ~a.~%Directory does not exist.~%"
			  asd-file-name (the pathname)))))
   
   ;;
   ;; This has to be able to be a string in case it has e.g. #-allegro
   ;; conditionals in it.
   ;;
   (asdf-depends-on (let ((sexpr (metadata-sexpr-from-file 
				  (merge-pathnames (make-pathname :name "depends-on"
								  :type "isc")
						   (the ppathname)))))
		      (if (stringp sexpr)
			  (format nil "%%remove%%~a%%remove%%" sexpr) sexpr)))


   (asdf-defsystem-depends-on
    (let ((sexpr (metadata-sexpr-from-file (merge-pathnames (make-pathname :name "defsystem-depends-on"
									:type "isc")
							 (the ppathname)))))
      (if (stringp sexpr) (format nil "%%remove%%~a%%remove%%" sexpr) sexpr)))

   ;;
   ;; The :around-compile of the generated system.  Every Gendl
   ;; codebase compiles under the double-float reader convention
   ;; through gendl-asdf:around-compile, so the image's global
   ;; *read-default-float-format* need not be changed for its sake.
   ;; An around-compile.sexp in the codebase directory overrides the
   ;; default; one holding nil omits the option, as gendl-asdf's own
   ;; must (its package does not exist until it is loaded).
   ;;
   (asdf-homepage
    (metadata-sexpr-from-file (merge-pathnames (make-pathname :name "homepage" :type "isc")
                                               (the ppathname))))

   (asdf-long-description
    (metadata-sexpr-from-file (merge-pathnames (make-pathname :name "long-description" :type "isc")
                                               (the ppathname))))

   (asdf-source-control
    (metadata-sexpr-from-file (merge-pathnames (make-pathname :name "source-control" :type "isc")
                                               (the ppathname))))

   (asdf-bug-tracker
    (metadata-sexpr-from-file (merge-pathnames (make-pathname :name "bug-tracker" :type "isc")
                                               (the ppathname))))

   (asdf-around-compile
    (let ((file (merge-pathnames (make-pathname :name "around-compile" :type "isc")
				 (the ppathname))))
      (if (metadata-file file)
	  (metadata-sexpr-from-file file)
	  "gendl-asdf:around-compile")))



   ;; Read verbatim as UTF-8 text so multi-form snippets, float precision, and
   ;; package prefixes (such as ASDF-USER or CL-USER symbols) survive unchanged.
   (additional-asd-code (let* ((asd-code-file
                                (merge-pathnames (make-pathname :name "additional-asd-code"
                                                                :type "isc")
                                                 (the ppathname)))
                               (resolved (metadata-file asd-code-file)))
                          (when resolved
                            (with-open-file (in resolved :external-format :utf-8)
                              (let* ((buf (make-string (file-length in)))
                                     (n (read-sequence buf in))
                                     (raw (subseq buf 0 n))
                                     (no-bom (if (and (plusp (length raw))
                                                      (char= (char raw 0) (code-char #xFEFF)))
                                                 (subseq raw 1)
                                                 raw))
                                     (trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) no-bom)))
                                (when (plusp (length trimmed))
                                  (handler-case
                                      (with-input-from-string (s trimmed)
                                        ;; Catch unbalanced forms only without forbidding #. under *read-suppress* (CCL errors on #. when *read-eval* is nil).
                                        (let ((*read-suppress* t)
                                              (eof (gensym "EOF")))
                                          (loop for form = (read s nil eof)
                                                until (eq form eof))))
                                    (error (e)
                                      (error "Malformed additional-asd-code file ~a: ~a" resolved e)))
                                  trimmed))))))
   
   ;;
   ;; sanitize any strings for the depends-on
   ;;
   (asdf-system-lines  (let ((temp-file (glisp:temporary-file)))
			 (with-open-file (out temp-file :direction :output
					      :if-exists :supersede
					      :if-does-not-exist :create
					      :external-format :utf-8)
			   (with-standard-io-syntax
			     (let ((*package* (find-package :cl-user))
			           (*print-readably* nil)
			           (*print-pretty* t)
			           (*print-right-margin* 70)
			           (*print-case* :downcase)
			           (*print-length* nil)
			           (*print-level* nil)
			           (*print-lines* nil))
			       (pprint (the %asdf-system-list) out))))
			 (with-open-file (in temp-file :external-format :utf-8)
			   (let (result)
			     (do ((line (read-line in nil) (read-line in nil)))
				 ((null line) (nreverse result))

			       (push (glisp:replace-regexp 
				      (glisp:replace-regexp line "%%remove%%\"" "")
				      "\"%%remove%%" "") result))))))

   (%asdf-system-list 
    (let* ((source-map (make-hash-table :test #'equal))
           (binaries (the (:compile-and-load :source-map source-map))))
      (append `("%%remove%%asdf:defsystem%%remove%%" 
		,(read-from-string (format nil "#:~a" (pathname-name (the asd-file))))
		:description ,(the description)
		:author ,(the author)
		,@(when (the asdf-homepage)
                    `(:homepage ,(the asdf-homepage)))
		,@(when (the asdf-long-description)
                    `(:long-description ,(the asdf-long-description)))
		,@(when (the asdf-source-control)
                    `(:source-control ,(the asdf-source-control)))
		,@(when (the asdf-bug-tracker)
                    `(:bug-tracker ,(the asdf-bug-tracker)))
		:license ,(the license)
		:serial t
		:version ,(the version)

		:depends-on ,(the asdf-depends-on)
		,@(when (the asdf-defsystem-depends-on)
                    `(:defsystem-depends-on ,(the asdf-defsystem-depends-on)))
		,@(when (the asdf-around-compile)
                    `(:around-compile ,(the asdf-around-compile)))
		;;
		;; FLAG -- maybe can get rid of binaries and need to call (the compile-and-load)
		;;
		:components ,(let ((sources (the source-file-list))
				   (if-features (the :component-if-features))
				   (base-dir (the ppathname)))
			       (mapcar #'(lambda (binary)
					   (%component-spec-from-binary binary sources if-features base-dir source-map))
				       binaries)))))
    :uncached)
   

   (component-if-features
    (apply #'append
           (the :file-computation :component-if-features)
           (mapcar #'(lambda (subdir)
                       (the-object subdir :component-if-features))
                   (list-elements (the subdirs)))))

   (source-file-list (apply #'append (list-elements (the source-files) (the-element pathname))
			    (mapcar #'(lambda(subdir)
					(the-object subdir source-file-list))
				    (list-elements (the subdirs)))))

   )

  :objects
  ((source-files :type 'file
		 :files (append (getf (the file-computation relevant-files) :source)
				(getf (the file-computation relevant-files) :tables))
		 :pseudo-inputs (files)
		 :sequence (:size (length (the-child files)))
		 :pathname (nth (the-child index) (the-child files))))

  :hidden-objects
  ((subdir-computation :type 'subdir-computation
                       :exclude-names (append (the :bin-subdir-names)
                                              (first (getf (the :type-mapping) :exercises)))
                       :subdirs-unordered-in (the :subdirs-unordered)
                       :subdirs-in (the :subdirs)
                       :pathname (the :ppathname)
                       :pass-down (:local-name :contents :type-mapping :parent-dir))
   (file-computation :type 'file-computation
                     :pass-down (:pathname :type-mapping :type-matches :contents :subdir-pathnames
                                           :source-files-to-ignore))
   (subdirs-unordered :type (the :subdir-type)
                      :sequence (:size (length (the :subdir-computation :subdir-pathnames-unordered)))
                      :pathname (make-pathname
                                 :device (the :device)
                                 :directory (nth (the-child :index)
                                                 (the :subdir-computation
                                                   :subdir-pathnames-unordered)))
                      :parameters (the :additional-parameters)))

  :functions
  ((write-asd-file 
    ()
    (with-standard-io-syntax
      (let ((*package* (find-package :cl-user))
            (*print-readably* nil)
            (*print-pretty* t)
            (*print-right-margin* 70)
            (*print-case* :downcase)
            (*print-length* nil)
            (*print-level* nil)
            (*print-lines* nil))
        (let* ((asd-path (the asd-file))
               (tmp-path nil)
               (rng (make-random-state t))
               (absent-failures 0)
               (enc (the encoding-line))
               (loc (the local-name))
               (lines (the asdf-system-lines))
               (extra (the additional-asd-code))
               (done? nil))
          (unwind-protect
               (progn
                 (loop named alloc-tmp
                       for attempt from 0 below 64
                       for suffix = (%cl-lite-temp-suffix rng attempt)
                       for candidate = (make-pathname
                                        :name (format nil ".~a.~d.~d.~8,'0x"
                                                      (pathname-name asd-path)
                                                      (get-universal-time)
                                                      attempt
                                                      suffix)
                                        :type "asd-tmp"
                                        :defaults asd-path)
                       do (handler-case
                              (progn
                                (with-open-file (out candidate :direction :output
                                                 :if-exists :error
                                                 :if-does-not-exist :create
                                                 :external-format :utf-8)
                                  (setq tmp-path candidate)
                                  (write-string enc out)
                                  (format out "~%")
                                  ;; The directory's own name only, never the absolute path: the
                                  ;; header must read the same wherever the tree is checked out.
                                  (format out "~%;;; Do not edit; generated by (cl-lite ~s :create-asd-file? t)~%"
                                          (format nil "~a/" loc))
                                  (dolist (line lines)
                                    (write-string line out)
                                    (format out "~%"))
                                  (when extra
                                    (format out "~%~%~a~%" extra)))
                                (return-from alloc-tmp))
                            (file-error (c)
                              (when tmp-path
                                (error 'cl-lite-file-error
                                       :pathname asd-path
                                       :format-control "Failed writing temporary file for ~a: ~a"
                                       :format-arguments (list (namestring asd-path) c)))
                              (cond
                                ((probe-file candidate)
                                 (setq absent-failures 0)
                                 (unless (< attempt 63)
                                   (error 'cl-lite-file-error
                                          :pathname asd-path
                                          :format-control "Failed to allocate temporary file for ~a after ~d attempts: ~a"
                                          :format-arguments (list (namestring asd-path) (1+ attempt) c))))
                                (t
                                 (incf absent-failures)
                                 (unless (and (< absent-failures 2) (< attempt 63))
                                   (error 'cl-lite-file-error
                                          :pathname asd-path
                                          :format-control "Failed to stage temporary file for ~a: ~a"
                                          :format-arguments (list (namestring asd-path) c))))))))
                 ;; The Lisp's own error for a failed rename need not name
                 ;; either file, or be a file-error (dotcl's is neither when
                 ;; the target is a directory), so it is signaled again as
                 ;; one that names both.
                 (handler-case (uiop:rename-file-overwriting-target tmp-path asd-path)
                   (error (c)
                     (error 'cl-lite-file-error
                            :pathname asd-path
                            :format-control "Failed to rename ~a to ~a: ~a"
                            :format-arguments (list (namestring tmp-path) (namestring asd-path) c))))
                 (setq done? t)
                 asd-path)
            (when (and (not done?) tmp-path (probe-file tmp-path))
              (ignore-errors (delete-file tmp-path))))))))
   
   
   (compile-and-load
    (&key (create-fasl? (the :create-fasl?)) 
          (package-file-ht (make-hash-table))
          (dry-run? (the dry-run?))
          (source-map nil))
    (let ((list-of-binaries nil)
          (sources-found?
           (and (or (getf (the :type-matches) :source)
                    (getf (the :type-matches) :tables))
                (or (getf (the :relevant-files) :source)
                    (getf (the :relevant-files) :tables))))
          (packages-found? (the :package-files)))
      (when (or sources-found? packages-found?)
        (format *trace-output* "~&~%; CL-LITE is now processing: ~a...~%~%"
                (the :ppathname)))
      (when (and (not dry-run?) packages-found?)
        (mapc #'(lambda (file)
                  (if (null (gethash file package-file-ht))
                      (progn (load file) (setf (gethash file package-file-ht) t))))
              (the :package-files)))
      (dolist (subdir (list-elements (the :subdirs)))
        (let ((list
               (the-object subdir
                           (:compile-and-load :package-file-ht package-file-ht
                                              :dry-run? dry-run?
                                              :source-map source-map))))
          (setq list-of-binaries (append list-of-binaries list))))
      (when (getf (the :type-matches) :source)
        (dolist (file (getf (the :relevant-files) :source))
          (let ((feature-entry (assoc file (the :file-computation :component-if-features) :test #'equal)))
            (when (or dry-run? (null feature-entry) (%feature-expression-p (cdr feature-entry)))
              (let ((output-file
                     (make-pathname
                      :directory (the :binary-directory)
                      :device (the :device)
                      :name (pathname-name file)
                      :type (the :fasl-type))))
                (%record-component-source source-map output-file file)
                (let ((output-date (when (probe-file output-file) (file-write-date output-file)))
                      (file-date (file-write-date file)))
                  (when (and (not dry-run?)
                             (or (null output-date) (<= output-date file-date)))
                    (compile-file file :output-file output-file))
                  (setq list-of-binaries (append list-of-binaries (list output-file)))
                  (when (and (not dry-run?)
                             (or (the :load-always?)
                                 (or (null output-date) (<= output-date file-date))))
                    (load output-file))))))))
      
      (when (getf (the :type-matches) :tables)
        (dolist (file (getf (the :relevant-files) :tables))
          (let ((feature-entry (assoc file (the :file-computation :component-if-features) :test #'equal)))
            (when (or dry-run? (null feature-entry) (%feature-expression-p (cdr feature-entry)))
              (let ((output-file
                     (make-pathname
                      :directory (the :binary-directory)
                      :device (the :device)
                      :name (pathname-name file)
                      :type (the :fasl-type))))
                (%record-component-source source-map output-file file)
                (let ((output-date (when (probe-file output-file) (file-write-date output-file)))
                      (file-date (file-write-date file)))
                  (when (and (not dry-run?)
                             (or (null output-date) (<= output-date file-date)))
                    (funcall (read-from-string "peruse-file") file :load nil :output-file output-file))
                  (setq list-of-binaries (append list-of-binaries (list output-file)))
                  (when (and (not dry-run?)
                             (or (the :load-always?)
                                 (or (null output-date) (<= output-date file-date))))
                    (load output-file))))))))
      
      (if create-fasl?
          (let ((fasl-name
                 (make-pathname
                  :directory (the fasl-output-directory)
                  :device (the fasl-output-device)
                  :name (the fasl-output-name)
                  :type (the fasl-output-type))))
            (glisp:concatenate-fasls list-of-binaries fasl-name)
            (format *trace-output* "~%~%Created Fasl File: ~a~%~%" fasl-name) 
            fasl-name
            )
        list-of-binaries)))))


(define-object file ()
  :input-slots (pathname)
  :computed-slots ((strings-for-display (file-namestring (the pathname)))))

(define-object file-computation ()

  :input-slots
  (pathname
   type-mapping
   type-matches
   contents
   subdir-pathnames
   source-files-to-ignore)

  :computed-slots
  ((ordering-bias (metadata-sexpr-from-file (make-pathname
				    :directory (pathname-directory (the :pathname))
				    :device (the :device)
				    :name "file-ordering"
				    :type "isc")))

   ;;
   ;; FLAG -- read this info once in the parent directory object, not here for each file!
   ;;
   ;; FLAG -- convert to use read-metadata-file function
   ;;
   ;;
   (component-if-features
    (let ((files (append (getf (the :relevant-files) :source)
                         (getf (the :relevant-files) :tables))))
      (mapcan #'(lambda (entry)
                  (multiple-value-bind (name expr present-p)
                      (%parse-ordering-entry entry)
                    (when present-p
                      (let ((match (find name files :test #'string= :key #'pathname-name)))
                        (unless match
                          (error "file-ordering entry ~s with :if-feature does not match any file in ~a (use the file stem without extension)."
                                 entry (the :pathname)))
                        (list (cons match expr))))))
              (the :ordering-bias))))

   (ignore-list (metadata-sexpr-from-file (make-pathname
					:directory (pathname-directory (the :pathname))
					:device (the :device)
					:name "ignore-list"
					:type "isc")))

   (relevant-files (let (key)
                     (mapcar #'(lambda (thing)
                                 (if (not (listp thing))
                                     (setq key thing)
                                   (let ((ordered-pathnames
                                          (remove

                                           nil
                                           (mapcar
                                            #'(lambda
                                                  (entry)
                                                (find

                                                 (%ordering-entry-name entry)
                                                 (getf
                                                  (the :relevant-files-unordered)
                                                  key)

                                                 :test
                                                 #'string=
                                                 :key
                                                 #'pathname-name))
                                            (the :ordering-bias)))))
                                     (remove-duplicates
                                      (append ordered-pathnames thing)
                                      :test #'equal
                                      :from-end t))))
                             (the :relevant-files-unordered))))
   (relevant-files-unordered (apply #'append
                                    (mapcar #'(lambda
                                                  (key)
                                                (list
                                                 key
                                                 (when
                                                     (getf (the :type-matches) key)
                                                   (sort

                                                    (remove-if

                                                     #'(lambda
                                                           (file)
                                                         (and
                                                          (eql key :source)
                                                          (member

                                                           (pathname-name file)
                                                           (append
                                                            (the
                                                                :source-files-to-ignore)
                                                            (the :ignore-list))

                                                           :test
                                                           #'string=)))
                                                     (remove-if-not

                                                      #'(lambda
                                                            (file)
                                                          (member

                                                           (pathname-type file)
                                                           (second
                                                            (getf
                                                             (the :type-mapping)
                                                             key))

                                                           :test
                                                           #'string=))
                                                      (set-difference

                                                       (the :contents)
                                                       (the :subdir-pathnames))))
                                                    #'(lambda
                                                          (x y)
                                                        (string<

                                                         (file-namestring x)
                                                         (file-namestring y)))))))
                                            (ind-filter
                                             #'evenp
                                             (the :type-mapping)))))))


(define-object subdir-computation ()

  :input-slots
  (pathname
   local-name
   contents
   exclude-names
   subdirs-in
   subdirs-unordered-in
   type-mapping
   parent-dir)

  :computed-slots
  (
   ;;
   ;; FLAG -- convert to use read-metadata-file function. 
   ;;
   (ordering-bias (metadata-sexpr-from-file
		   (make-pathname
		    :directory (pathname-directory (the :pathname))
		    :device (the :device)
		    :name "system-ordering"
		    :type "isc")))

   (ignore-list (metadata-sexpr-from-file 
		 (make-pathname
		  :directory (pathname-directory (the :pathname))
		  :device (the :device)
		  :name "ignore-list"
		  :type "isc")))

   (subdir-pathnames-unordered (sort
                                (set-difference
                                 (mapcar #'pathname-directory
                                         (remove-if-not #'glisp:file-directory-p
                                                        (the :contents)))
                                 (the :exclude-names)
                                 :test #'(lambda
                                             (path name)
                                           (and
                                            (the :exclude-names)
                                            (string-equal

                                             name
                                             (lastcar path)))))
                                #'string-lessp
                                :key #'lastcar))
   (subdir-pathnames (remove-if
                      #'(lambda (pathname)
                          (and (the :ignore-list)
                               (member pathname (the :ignore-list)
                                       :test #'(lambda
                                                   (path name)
                                                 (string-equal name (lastcar path))))))
                      (remove-duplicates
                       (append (mapcar #'(lambda
                                             (name)
                                           (append
                                            (pathname-directory

                                             (the :pathname))
                                            (list name)))
                                       (the :ordering-bias))
                               (the :subdir-pathnames-unordered))

                       :from-end t
                       :test #'equalp)))
   (type-matches (apply #'append
                        (mapcar #'(lambda (key)
                                    (list key
                                          (member

                                           (the :local-name)
                                           (first (getf (the :type-mapping) key))

                                           :test
                                           #'string=)))
                                (ind-filter #'evenp (the :type-mapping)))))))

   

(defun ind-filter (fn list)
  (let (result
        (count -1))
    (dolist (elem list (nreverse result))
      (when (funcall fn (incf count))
        (push elem result)))))



;;
;; Built images carry no asdf, so nothing below names an asdf symbol
;; at read time: each is looked up when the function runs.
;;
(defparameter *fasl-types* (list "fasl" "lx64fsl" "dx64fsl" "wx64fsl")
  "List of strings. File types taken as compiled files when
delete-system-fasls sweeps a source directory, besides
glisp:*fasl-extension*.")

(defun delete-system-fasls (system &key sweep-source?)
  "List of pathnames. Deletes the compiled files of an ASDF system,
so that the next load compiles it afresh, and returns the files it
deleted. These are the files ASDF compiles each Lisp source component
of the system into, wherever its output translations put them; other
systems, including those the system depends on, are left alone.

With `sweep-source?`, compiled files lying anywhere under the
system's source directory are deleted as well: those whose type is
in `*fasl-types*` (fasl, lx64fsl, dx64fsl, wx64fsl) or is
glisp:*fasl-extension*, such as fasls left behind by cl-lite or by a
Lisp other than the running one. Only files under that directory are
deleted, even where a link inside it points elsewhere.

This is a development utility: it needs ASDF, which a built image
does not carry, and signals an error when ASDF is not loaded.

:arguments (system \"Keyword symbol, string or ASDF system. The system whose compiled files are deleted.\")

:&key ((sweep-source? nil) \"Boolean. Also deletes compiled files of any kind under the system's source directory.\")"
  (unless (find-package :asdf)
    (error "delete-system-fasls needs ASDF, which is not loaded in this image."))
  (flet ((asdf (name) (or (find-symbol name :asdf)
                          (error "This ASDF has no ~a." name))))
    (let* ((system (funcall (asdf "FIND-SYSTEM") system))
           (compile-op (funcall (asdf "MAKE-OPERATION") (asdf "COMPILE-OP")))
           (components (funcall (asdf "REQUIRED-COMPONENTS") system
                                :other-systems nil
                                :keep-component (asdf "CL-SOURCE-FILE")))
           (output-files (mapcan #'(lambda(component)
                                     (copy-list (funcall (asdf "OUTPUT-FILES") compile-op component)))
                                 components))
           (swept-files
             (when sweep-source?
               (let* ((home (funcall (asdf "SYSTEM-SOURCE-DIRECTORY") system))
                      (home-name (and home (namestring (truename home)))))
                 (when home-name
                   (remove-if-not
                    #'(lambda(file)
                        (let ((name (namestring file)))
                          (and (> (length name) (length home-name))
                               (string= home-name name :end2 (length home-name)))))
                    (mapcan #'(lambda(type)
                                (directory (make-pathname :name :wild :type type :version nil
                                                          :directory (append (pathname-directory home)
                                                                             (list :wild-inferiors))
                                                          :defaults home)))
                            (remove-duplicates (cons glisp:*fasl-extension* *fasl-types*)
                                               :test #'string-equal)))))))
           deleted)
      (dolist (file (append output-files swept-files) (nreverse deleted))
        (let ((file (probe-file file)))
          (when (and file (pathname-name file) (not (member file deleted :test #'equal)))
            (delete-file file)
            (push file deleted)))))))



