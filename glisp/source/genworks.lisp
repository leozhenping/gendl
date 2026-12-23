;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :com.genworks.lisp)


(defparameter *temporary-folder-function* #'(lambda() (merge-pathnames "tmp/" (user-homedir-pathname))))


(defparameter *utf-16-ef*
  #+allegro :unicode
  #+sbcl :utf-16le
  #+clasp :UTF-8
  #+(or ecl dotcl) :utf-16le
  #+(or ccl abcl) :utf-16)


#-(or allegro lispworks sbcl ccl clasp ecl dotcl) 
(warn "~&Please implement concatenate-fasls for the currently running lisp.~%")

;;
;; FLAG -- OBSOLETED by asdf/bundle:compile-bundle-op and asdf/bundle:monolithic-compile-bundle-op
;;     (except for current apparent bug where it leaves out a depended-upon uiop). 
;;
(defun concatenate-fasls (files dest)
  #-(or allegro lispworks sbcl ccl) (declare (ignore files dest))
  #-(or allegro lispworks sbcl ccl) (error "~&Please implement concatenate-fasls for the currently running lisp.~%")

  
  #+(or allegro sbcl)
  ;;
  ;; Provided by Franz:
  ;;
  ;; copy the contents of all files to the file named dest.
  ;; append .fasl to the filenames
  (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8))))
    (with-open-file (p dest :direction :output
                     :if-exists :supersede
                     :element-type '(unsigned-byte 8))
      (dolist (file files)
        (with-open-file (in (if (pathname-type file)
                                file
                              (format nil "~a.~a" file *fasl-extension*))
                         :element-type '(unsigned-byte 8))
          (do ((count (read-sequence buffer in) (read-sequence buffer in)))
              ((<= count 0))
            (cl:write-sequence buffer p :end count))))))

  #+lispworks
    ;; created a defsystem on the fly and use concatenate-system.
  (let ((defsys (concatenate `string
                  (format nil "(defsystem gdl::my-system () :members (")
                  (let (result
                        (bin-files (mapcar #'(lambda(bin-file)
                                               (namestring bin-file))
                                           files)))
                    (dolist (file bin-files)
                      (setq result (concatenate 'string result (format nil "~s~%" file))))
                    result)
                  (format nil "))~%"))))
    (eval (read-from-string defsys))
    (lispworks:concatenate-system dest 'my-system))

  #+ccl (ccl:fasl-concatenate dest files :if-exists :supersede))


(defvar *wild-entry*
  (make-pathname :name :wild :type :wild :version :wild))

#+sbcl
;;
;; From Quicklisp, impl-util.lisp
;;
(defun map-directory-tree (directory fun)
  "Call FUN for every file in directory and all its subdirectories,
recursively. Uses the truename of directory as a starting point. Does
not follow symlinks, but, on some implementations, DOES include
potentially dead symlinks."
  (let ((directories-to-process (list (truename directory))))
    (loop
      (unless directories-to-process
        (return))
      (let* ((current (pop directories-to-process))
             (entries (directory-entries current)))
        (dolist (entry entries)
          (if (glisp:file-directory-p entry)
              (push entry directories-to-process)
              (funcall fun entry)))))))

#+sbcl
(defun directory-entries (directory)
  "Return a list of all entries in DIRECTORY."
  (directory (merge-pathnames *wild-entry* directory)
             :resolve-symlinks nil))

#+(or allegro clozure sbcl)
(defun copy-directory (from-dir to-dir &rest args)
  (declare (ignore args))
  #+allegro (excl:copy-directory from-dir to-dir)
  #+clozure (ccl::recursive-copy-directory from-dir to-dir )
  ;;
  ;; From Quicklisp, bundle.lisp
  ;;
  #+sbcl
  (progn
    (setf from-dir (truename from-dir))
    (map-directory-tree
     from-dir
     (lambda (from-pathname)
       (when (probe-file from-pathname)
         (let* ((relative (enough-namestring from-pathname from-dir))
                (relative-directory (pathname-directory relative))
                (to-pathname (merge-pathnames relative to-dir)))
           (unless (or (null relative-directory)
                       (eql (first relative-directory)
                            :relative))
             (error "Expected relative pathname to copy from ~A ~
                   - bad symlink? - ~S"
                    from-pathname
                    relative))
           (ensure-directories-exist to-pathname)
           (copy-file from-pathname to-pathname)))))))

;; dotcl: the same walk through UIOP, which knows the platform.
#+dotcl
(defun copy-directory (from-dir to-dir &rest args)
  (declare (ignore args))
  (let ((from-dir (truename from-dir)))
    (uiop:collect-sub*directories
     from-dir t t
     (lambda (directory)
       (dolist (from-pathname (uiop:directory-files directory))
         (let ((to-pathname (merge-pathnames (enough-namestring from-pathname from-dir) to-dir)))
           (ensure-directories-exist to-pathname)
           (copy-file from-pathname to-pathname)))))))


#+(or allegro lispworks clozure sbcl dotcl)
(defun copy-file (from to)
  #+allegro (sys:copy-file from to :overwrite t)
  #+lispworks (lw:copy-file from to)
  #+clozure (ccl:copy-file from to)
  #+(or sbcl dotcl) (uiop:copy-file from to))



#+nil
(defun delete-directory-and-files (target &key force quiet (if-does-not-exist :error))
  #-allegro (declare (ignore force quiet))
  (cond ((probe-file target)
	 #+lispworks (system:run-shell-command (format nil "rm -rf ~a" target))
	 #+allegro (excl.osi:delete-directory-and-files 
		    target :force force :quiet quiet)
	 #-(or allegro (and unix lispworks))
	 (cl-fad:delete-directory-and-files target :if-does-not-exist if-does-not-exist))
	((null if-does-not-exist) nil)
	(t (ecase if-does-not-exist
	     (:ignore nil)
	     (:warn (warn "Target ~s does not exist.~%" target))
	     (:error (error "Target ~s does not exist.~%" target))))))


(defun directory-list (pathspec)
  "(derived from quicklisp ql-impl-util:directory-entries): 
Return all directory entries of DIRECTORY as a
list, or NIL if there are no directory entries. Excludes the \".\"
and \"..\" entries."

  #+allegro
  (directory pathspec :directories-are-files nil)

  #+lispworks
  (directory (merge-pathnames *wild-entry* pathspec)
              :directories t
              :link-transparency nil)
  #+sbcl
  (directory (merge-pathnames *wild-entry* pathspec)
             :resolve-symlinks nil)
  #+ccl
  (directory (merge-pathnames *wild-entry* pathspec)
                :directories t)
  #+abcl
  (directory (merge-pathnames *wild-entry* pathspec)
                :resolve-symlinks  nil)

  ;; With :resolve-symlinks nil, ECL's directory (26.5.5) answers no real
  ;; subdirectory for a file pattern, and names a link to a directory as
  ;; a file: #p"dir/link", whose pathname-directory is the parent's, so a
  ;; walk down the tree never ends.  Name those as directories, and list
  ;; the real ones with a directory pattern, which leaves links out.
  #+ecl
  (append (mapcar #'(lambda (entry)
                      (if (uiop:directory-exists-p entry)
                          (uiop:ensure-directory-pathname entry)
                          entry))
                  (directory (merge-pathnames *wild-entry* pathspec)
                             :resolve-symlinks nil))
          (directory (merge-pathnames (make-pathname :directory '(:relative :wild)
                                                     :name nil :type nil)
                                      pathspec)
                     :resolve-symlinks nil))
  
  #+clisp
  (mapcar 'first
            (nconc (directory (merge-pathnames *wild-entry* directory)
                               :full  t)
                   (directory (merge-pathnames *wild-relative* directory)
                              :full  t)))

  #+clasp (uiop:subdirectories directory)
  #+dotcl (append (uiop:subdirectories pathspec) (uiop:directory-files pathspec)))


(defun file-directory-p (file)
  "Returns non-nil if the path is a directory."
  (uiop/filesystem:directory-exists-p file))


(defun glisp:run-command (&key command args directory)
  (let ((command-line (cons command args)))
    (multiple-value-bind (output error result)
	(uiop:with-current-directory (directory)
	  (uiop:run-program command-line :ignore-error-status t :error-output :string :output :string))
      (declare (ignore output))
      (unless (zerop result)
	(error "~&~a threw result code ~s with error: ~a
The command line was: ~%~%~s~%" command result error command-line)))))

;;
;; temporary-folder is potentially platform-specific so it is defined here. 
;;
(defun temporary-folder (&key (create? t))
  (let ((folder (funcall *temporary-folder-function*)))
    (if create?
        ;; ~/tmp/ can't be made with no or an unwritable HOME, so fall
        ;; back to the system temporary directory.
        (handler-case (ensure-directories-exist folder)
          (error () (ensure-directories-exist (uiop:temporary-directory))))
        folder)))


;;
;; Names that cannot repeat (2026-11-19).
;;
;; A temporary file used to be named by GENSYM and nothing else, and an
;; upload by whatever its sender called it.  A gensym's number is only
;; as unique as *gensym-counter*, which a thread may see its own copy
;; of, and which starts again with the image; so two requests could be
;; handed one file.  A unique name is made of this process's id, the
;; second it was made in, a count kept for the whole image under a
;; lock, and eight characters drawn at random under the same lock.
;;
(defvar *unique-name-lock* (make-recursive-lock "glisp unique names"))

(defvar *unique-name-count* 0)

(defvar *unique-name-random-state* (make-random-state t))

(defun unique-name (&optional (prefix "gdl"))
  "String.  A name no other call in this image answers, and that a call in
another process or a later run of this one will not answer either: PREFIX,
the process id, the time in seconds, a count and eight random characters,
lower-case letters, digits and hyphens only, for example
\"gdl-4711-2n8f4k3-1c-0x9qk3zp\".  For the names of temporary files and
directories.  It is not a secret: do not use it as a token.

:&optional ((prefix \"gdl\") \"String. What the name starts with.\")"
  (multiple-value-bind (count noise)
      (with-recursive-lock-held (*unique-name-lock*)
        (values (incf *unique-name-count*)
                (random (expt 36 8) *unique-name-random-state*)))
    (string-downcase
     (format nil "~a-~a-~36r-~36r-~36,8,'0r"
             prefix (get-pid) (get-universal-time) count noise))))


(defun temporary-file (&key (extension nil) create?)
  "String.  The name of a file in the temporary folder that no other call
answers (see unique-name) and that does not exist.  With CREATE? the file
is made, empty."
  (let ((file (loop for candidate = (merge-pathnames (make-pathname :name (unique-name)
                                                                    :type extension)
                                                     (temporary-folder))
                    unless (probe-file candidate) return candidate)))
    (when create? 
      (with-open-file 
          (out file :direction :output :if-does-not-exist :create :if-exists :append)
	(declare (ignorable out))))
    ;;
    ;; FLAG -- change this to return true pathname, fix code which uses it
    ;;
    (namestring file)))





;; EGCL keeps its POSIX bindings in a module (lib/posix.lisp); require it
;; before the reader meets EGCL-POSIX:GETPID below.
#+egcl (eval-when (:compile-toplevel :load-toplevel :execute) (require :egcl-posix))
#-(or allegro lispworks sbcl ccl abcl clasp clisp egcl ecl dotcl) (error "Need implementation for get-pid for currently running lisp~%")
(defun get-pid ()
  #+egcl (egcl-posix:getpid)
  #+ecl (ext:getpid)
  #+dotcl (dotcl:getpid)
  #+allegro (excl.osi:getpid) 
  #+lispworks (multiple-value-bind (status pid) 
                  (system:call-system-showing-output "echo $PPID" 
                                                     :show-cmd nil :output-stream nil) 
                (declare (ignore status))
                (read-from-string pid))
  #+sbcl (sb-posix:getpid)
  #+ccl (ccl::getpid)
  #+clasp (core:getpid)

  
  ;;
  ;; This ABCL implementation is lifted from Quicklisp's
  ;; slime-20121125-cvs/swank-abcl.lisp:
  ;;
  #+abcl
  (handler-case 
      (let* ((runtime 
              (java:jstatic "getRuntime" "java.lang.Runtime"))
             (command
              (java:jnew-array-from-array 
               "java.lang.String" #("sh" "-c" "echo $PPID")))
             (runtime-exec-jmethod 		
              ;; Complicated because java.lang.Runtime.exec() is
              ;; overloaded on a non-primitive type (array of
              ;; java.lang.String), so we have to use the actual
              ;; parameter instance to get java.lang.Class
              (java:jmethod "java.lang.Runtime" "exec" 
                            (java:jcall 
                             (java:jmethod "java.lang.Object" "getClass")
                             command)))
             (process 
              (java:jcall runtime-exec-jmethod runtime command))
             (output 
              (java:jcall (java:jmethod "java.lang.Process" "getInputStream")
                          process)))
         (java:jcall (java:jmethod "java.lang.Process" "waitFor")
                     process)
	 (loop :with b :do 
	    (setq b 
		  (java:jcall (java:jmethod "java.io.InputStream" "read")
			      output))
	    :until (member b '(-1 #x0a))	; Either EOF or LF
	    :collecting (code-char b) :into result
	    :finally (return 
		       (parse-integer (coerce result 'string)))))
    (t () 0)))

;;
;; FLAG Lifted from swank-clisp.lisp:
;;
#+clisp
(let ((getpid (or (find-symbol "PROCESS-ID" :system)
		  ;; old name prior to 2005-03-01, clisp <= 2.33.2
		  (find-symbol "PROGRAM-ID" :system)
		  #+win32 ; integrated into the above since 2005-02-24
		  (and (find-package :win32) ; optional modules/win32
		       (find-symbol "GetCurrentProcessId" :win32)))))
  (defun getpid ()			; a required interface
    (cond
      (getpid (funcall getpid))
      #+win32 ((ext:getenv "PID"))	; where does that come from?
      (t -1))))

#-(and mswindows lispworks)
(defun run-gs (command)
  "Shell out a ghostscript command and handle errors."
  (gdl:print-variables command)
  (multiple-value-bind (output error result)
      (run-program command)
    (declare (ignore output))
    (unless (zerop result) (error "Ghostscript threw error: ~a~%" error))))

#+(and mswindows lispworks)
(defun run-gs (command)
  "Shell out a ghostscript command and handle errors."
  (let ((result 
	 (system:run-shell-command command)))
    (unless (zerop result) (error "Ghostscript threw error"))))



(defun run-program (command &rest keys
		    &key ignore-error-status force-shell
		      (input nil inputp) (if-input-does-not-exist :error)
		      output (if-output-exists :supersede)
		      (error-output nil error-output-p) (if-error-output-exists :supersede)
		      (element-type #-clozure uiop:*default-stream-element-type* #+clozure 'character)
		      (external-format uiop:*utf-8-external-format*)
                      &allow-other-keys)
  "Three values: output, error-output, and return-code. This is a trivial wrapper on uiop:run-program with all the same arguments."
  (cond ((and error-output-p inputp) (apply #'uiop:run-program command 
					    :ignore-error-status ignore-error-status
					    :force-shell force-shell
					    :input input
					    :if-input-does-not-exist if-input-does-not-exist
					    :output output
					    :if-output-exists if-output-exists
					    :error-output error-output
					    :if-error-output-exists if-error-output-exists
					    :element-type element-type
					    :external-format external-format
					    keys))
	(inputp (apply #'uiop:run-program command 
		       :ignore-error-status ignore-error-status
		       :force-shell force-shell
		       :input input
		       :if-input-does-not-exist if-input-does-not-exist
		       :output output
		       :if-output-exists if-output-exists
		       :if-error-output-exists if-error-output-exists
		       :element-type element-type
		       :external-format external-format
		       keys))
	(t (apply #'uiop:run-program command 
		  :ignore-error-status ignore-error-status
		  :force-shell force-shell
		  :input input
		  :if-input-does-not-exist if-input-does-not-exist
		  :output output
		  :if-output-exists if-output-exists
		  :if-error-output-exists if-error-output-exists
		  :element-type element-type
		  :external-format external-format
		  keys))))
	

(defun run-shell-command (&rest args)
  (warn "~&run-shell-command is deprecated, please use run-program.~%")
  (apply #'run-program args))


(defun find-windows-gs ()
  (let ((gs-dirs (list "gs8.63/" "gs9.10/"))
	(parent-dirs (remove 
		      nil
		      (list (and glisp:*gdl-home* (probe-file (merge-pathnames "gpl/gs/" glisp:*gdl-home*)))
			    (and glisp:*gdl-home* (probe-file (merge-pathnames "../gpl/gs/" glisp:*gdl-home*)))
			    (and glisp:*gdl-program-home* (probe-file (merge-pathnames "gpl/gs/" glisp:*gdl-program-home*)))
			    (and glisp:*genworks-source-home* 
				 (probe-file (merge-pathnames "gpl/gs/" glisp:*genworks-source-home*)))
			    "c:/gs/"))))
    (block :daddy
    (dolist (gs-dir gs-dirs)
      (dolist (parent-dir parent-dirs)
	(let ((candidate (merge-pathnames "bin/gswin32c.exe" 
					  (merge-pathnames gs-dir parent-dir))))
	  (when (probe-file candidate) (return-from :daddy candidate))))))))

(defun find-gs-path (&optional gs-path)
  (let ((gs-path
	 (or gs-path
	     (if (or (featurep :os-windows)
                     (featurep :windows))
		 (find-windows-gs)
		 (or (probe-file #p"~/bin/gs")
		     (probe-file #p"/usr/local/bin/gs")
		     (probe-file #p"/sw/bin/gs")
		     (probe-file #p"/opt/local/bin/gs")
		     (probe-file #p"/usr/bin/gs") "gs")))))
    (unless  (and gs-path (probe-file gs-path))
      (warn "Gnu Ghostscript was not found. PNG and JPEG output will not function.

You can set it manually with (glisp:set-gs-path <path-to-gs-executable>).~%"))
    gs-path))

(defun set-gs-path (&optional gs-path)
  (setq gdl:*gs-path* (find-gs-path gs-path))
  (format t "gdl:*gs-path* has been set to ~a.~%" gdl:*gs-path*)) 



(defparameter *enable-utf8?* t)

(defparameter *base64-encode-func* 
  #+allegro #'(lambda(string)
		(excl:string-to-base64-string string :external-format (if *enable-utf8?* :utf-8 :default)))
  #-allegro
  #'(lambda(string)
      (if *enable-utf8?*
	  (cl-base64:usb8-array-to-base64-string 
	   (babel:string-to-octets string :encoding :utf-8))
	  (cl-base64:string-to-base64-string string))))


(defparameter *base64-decode-func* 
  #+allegro
  #'(lambda(string)
      (excl:base64-string-to-string string :external-format (if *enable-utf8?* :utf-8 :default)))
  #-allegro
  #'(lambda(string)
      (if *enable-utf8?*
	  (babel:octets-to-string 
	   (cl-base64:base64-string-to-usb8-array string) :encoding :utf-8)
	  (cl-base64:base64-string-to-string string))))



(defun class-slots (class)
  #-(or allegro lispworks sbcl ccl clasp egcl ecl dotcl) (error "Need implementation for class-slots for currently running lisp.~%")
  (#+allegro mop:class-slots
   #+lispworks hcl:class-slots 
   #+sbcl sb-mop:class-slots 
   #+ccl ccl:class-slots
   #+(or clasp ecl) clos:class-slots
   #+egcl egcl-mop:class-slots
   #+dotcl dotcl-mop:class-slots
   class))

;;
;; from Hunchentoot:
;;

(defun get-backtrace ()
  "Returns a string with a backtrace of what the Lisp system thinks is
the \"current\" error."
  (handler-case
      (with-output-to-string (s) (uiop:print-backtrace :stream s))
    (error (condition)
      (format nil "Could not generate backtrace: ~A." condition))))


(defun gc-full ()
  "Force a garbage collection."
  #+allegro  (excl:gc t)
  #+lispworks  (hcl:gc-all)
  #+sbcl (sb-ext:gc :full t)
  #+ccl (ccl:gc)
  #+ecl (ext:gc t)
  #+dotcl (dotcl:gc)
  )


(defun initialize-multiprocessing ()
  #+lispworks (mp:initialize-multiprocessing)
  ;;
  ;; CCL: zacl's ccl-timers.lisp installs process-timer-requests as a
  ;; periodic task when it is loaded, and a saved image comes up
  ;; without it, which leaves sys:with-timeout (and with it
  ;; with-error-handling's :timeout) never firing.  Install it again
  ;; here, at every start; %install-periodic-task replaces a task of
  ;; the same name, so calling this twice does no harm.
  ;;
  #+ccl (when (fboundp 'ccl::process-timer-requests)
          (ccl::%install-periodic-task 'ccl::process-timer-requests
                                       'ccl::process-timer-requests
                                       ccl::*ticks-per-second*))
  ;;
  ;; Don't have to do it in Allegro - see about other CLs when we get here.
  ;;
  )



(defun match-regexp (string-or-regexp string-to-match
                     &key newlines-special case-fold return
		       (start 0) end shortest)

  (when (or newlines-special case-fold return shortest)
    (error "keyword arguments :newlines-special, :case-fold, :return, and :shortest 
are no longer supported by glisp:match-regexp.~%"))

  #+allegro (let ((result (multiple-value-list
			   (excl:match-regexp string-or-regexp string-to-match :start start :end end :return :index))))
	      (when (and result (consp result) (first result))
		(values (first (second result)) (rest (second result)))))
  
  #-allegro (let ((end-default (or end (length string-to-match))))
	      (cl-ppcre:scan string-or-regexp string-to-match :start start :end end-default)))


(defun patches-dir ()
  nil)


(defun process-run-function (name-or-options preset-function &rest initial-bindings)
  (bt:make-thread preset-function :name name-or-options :initial-bindings initial-bindings))

(defun sexpr-from-file (pathname &optional if-does-not-exist-error?)
  (if (probe-file pathname)
      (with-open-file (in pathname) (read in))
      (when if-does-not-exist-error? (error "~&The File `~a' does not exist.~%" pathname))))


(defun replace-regexp (string regexp to-string)
  (cl-ppcre:regex-replace-all regexp string to-string))



#+(or allegro sbcl)
(defun room-report (&optional (gc? t))
  "Plist with keys :new-free-cons, :new-used-cons, :new-free-other, :new-used-other, :old-free-cons, :old-used-cons, :old-free-other, :old-used-other. 
 This is the main output from this object and gives a general overview of memory state. The especially
 noteworthy values are usually the :free-used-other and :old-used-other.

:&optional ((gc nil) \"Determines whether to do a full gc before probing the room data.\")
"
  (when gc? 
    (if (integerp gc?) (dotimes (n gc?) (glisp:gc-full)) (glisp:gc-full))) 
  (let ((gdl:self (gdl:make-object 'room-report))) (gdl:the room-data)))
    


;;#+ccl 
#+nil
(gdl:define-object room-report ()

  :computed-slots 
  ((room-string (with-output-to-string (*standard-output*) (room)))

   (room-lines (with-input-from-string (in (gdl:the room-string))
		 (let (lines)
		   (do ((report-line (read-line in nil) (read-line in nil)))
		       ((null report-line) (nreverse lines))
		     (push report-line lines)))))

   (new-data (list :new-free-cons 0 :new-used-cons 0 :new-free-other 0 :new-used-other 0))

   (old-data (list :old-free-cons 0 :old-used-cons (gdl:the cons-bytes) :old-used-other (- (gdl:the space-total) (gdl:the cons-bytes))))
   
   (cons-bytes (gdl:the (parse-line-data "cons objects.")))

   (space-total (gdl:the (parse-line-data "space total.")))

   ("Plist with keys :new-free-cons, :new-used-cons, :new-free-other, :new-used-other, 
     :old-free-cons, :old-used-cons, :old-free-other, :old-used-other. This is the main
     output from this object and gives a general overview of memory state. The especially
     noteworthy values are usually the :free-used-other and :old-used-other."
    room-data (let* ((data (append (gdl:the new-data) (gdl:the old-data)))
		     (total (+ (getf data :new-used-cons)
			       (getf data :old-used-cons)
			       (getf data :new-used-other)
			       (getf data :old-used-other))))
		(let ((mb (/ (gdl:round-to-nearest total 1000000) 1000000)))
		  (append data (list :total total
				     :MB-int mb
				     :MB (format nil "~a MB" mb)))))))

  :functions ((parse-line-data
	       (report-label)
	       (let* ((line (find report-label (gdl:the room-lines) :test #'search))
		      (components (remove "" (glisp:split-regexp "\\s" line) :test #'string-equal))
		      

		 components)))))



#+sbcl
(gdl:define-object room-report ()

  :computed-slots 
  ((room-string (with-output-to-string (*standard-output*) (room)))

   (room-lines (with-input-from-string (in (gdl:the room-string))
		 (let (lines)
		   (do ((report-line (read-line in nil) (read-line in nil)))
		       ((null report-line) (nreverse lines))
		     (push report-line lines)))))

   (new-data (list :new-free-cons 0 :new-used-cons 0 :new-free-other 0 :new-used-other 0))

   (old-data (list :old-free-cons 0 :old-used-cons (gdl:the cons-bytes) :old-used-other (- (gdl:the space-total) (gdl:the cons-bytes))))
   
   (cons-bytes (gdl:the (parse-line-data "cons objects.")))

   (space-total (gdl:the (parse-line-data "space total.")))

   ("Plist with keys :new-free-cons, :new-used-cons, :new-free-other, :new-used-other, 
     :old-free-cons, :old-used-cons, :old-free-other, :old-used-other. This is the main
     output from this object and gives a general overview of memory state. The especially
     noteworthy values are usually the :free-used-other and :old-used-other."
    room-data (let* ((data (append (gdl:the new-data) (gdl:the old-data)))
		     (total (+ (getf data :new-used-cons)
			       (getf data :old-used-cons)
			       (getf data :new-used-other)
			       (getf data :old-used-other))))
		(let ((mb (/ (gdl:round-to-nearest total 1000000) 1000000)))
		  (append data (list :total total
				     :MB-int mb
				     :MB (format nil "~a MB" mb)))))))

  :functions ((parse-line-data
	       (report-label)
	       (let ((line (find report-label (gdl:the room-lines) :test #'search)))
		 (parse-integer (glisp:replace-regexp (first (glisp:split-regexp "\\s" (string-trim (list #\space) line))) "," ""))))))



#+allegro
(gdl:define-object room-report ()

  :computed-slots 
  ((room-string (with-output-to-string (*standard-output*) (room)))

   (room-lines (with-input-from-string (in (gdl:the room-string))
		 (let (lines)
		   (do ((report-line (read-line in nil) (read-line in nil)))
		       ((null report-line) (nreverse lines))
		     (push report-line lines)))))

   (new-data (gdl:the (parse-line-data "New")))
   (old-data (gdl:the (parse-line-data "OTot")))

   ("Plist with keys :new-free-cons, :new-used-cons, :new-free-other, :new-used-other, 
     :old-free-cons, :old-used-cons, :old-free-other, :old-used-other. This is the main
     output from this object and gives a general overview of memory state. The especially
     noteworthy values are usually the :free-used-other and :old-used-other."
    room-data (append (gdl:the new-data) (gdl:the old-data))))

  :functions ((parse-line-data
	       (report-label)
	       (let ((prefix (cond ((string-equal report-label "New") "new")
				   ((string-equal report-label "OTot") "old"))))
		 (let ((report-line (find t (gdl:the room-lines)
				   :test #'(lambda(item report-line)
					     (declare (ignore item))
					     (and (search report-label report-line)
						  (not (search "-----" report-line)))))))
		   (let ((fields (remove "" (glisp:split-regexp "\\s" report-line) :test #'string-equal)))
		 
		     (let ((cons (third fields))
			   (other (fourth fields)))
		       (append
			(destructuring-bind (free used)
			    (glisp:split-regexp ":" cons)
			  (list (gdl:make-keyword (format nil "~a-free-cons" prefix)) (parse-integer free)
				(gdl:make-keyword (format nil "~a-used-cons" prefix)) (parse-integer used)))
			(destructuring-bind (free used)
			    (glisp:split-regexp ":" other)
			  (list (gdl:make-keyword (format nil "~a-free-other" prefix)) (parse-integer free)
				(gdl:make-keyword (format nil "~a-used-other" prefix)) (parse-integer used)))))))))))


(defun slot-definition-name (slot-definition)
  #-(or allegro lispworks sbcl ccl clasp egcl ecl dotcl) (error "Need implementation for slot-definition-name for currently running lisp.~%")
  (#+allegro mop:slot-definition-name
   #+lispworks hcl:slot-definition-name 
   #+sbcl sb-mop:slot-definition-name 
   #+ccl ccl:slot-definition-name
   #+(or clasp ecl) clos:slot-definition-name
   #+egcl egcl-mop:slot-definition-name
   #+dotcl dotcl-mop:slot-definition-name
   slot-definition))

(defun snap-folder ()
  (or #+allegro (probe-file (merge-pathnames "snaps/" "sys:"))
      (ensure-directories-exist (merge-pathnames "snaps/" (glisp:temporary-folder)))))

(defun socket-bytes-written (socket)
  #-allegro (declare (ignore socket))
  #+allegro (excl::socket-bytes-written socket)
  #-allegro (progn (warn "Returning 0 for socket-bytes-written -- 

please find implementation for the currently running lisp.~%")
                   0))

(defun split-regexp (regexp string)
  (cl-ppcre:split regexp string))

(defmacro with-heuristic-case-mode ((&rest args) &body body)
  (declare (ignore args))
  #-allegro `(let ((*print-case* :downcase)) ,@body)
  #+allegro `(progn ,@body))








(defmacro without-redefinition-warnings (&rest body)
  #+allegro
  `(excl:without-redefinition-warnings ,@body)
  #+sbcl
  `(locally 
       (declare (sb-ext:muffle-conditions sb-kernel:redefinition-warning))
     (handler-bind
	 ((sb-kernel:redefinition-warning #'muffle-warning)) ,@body))
  #-(or allegro sbcl)
  (progn
    (warn "Need an implementation for without-redefinition-warnings for ~a~%." (lisp-implementation-type))
    `(progn ,@body)))

(defun rsync (source dest &key directory 
                            print-command?
                            dry-run?
                            options-plist
                            (options (list "a"))
                            long-form-options)
  #+os-windows (declare (ignore source dest directory  print-command? dry-run?
                                options long-form-options))
  #+os-windows (error "~&Sorry, glisp:rsync is not yet implemented for MS Windows.~%")

  #-mswindows
  (flet ((expanded-pathname-string (pathname)
           (let ((namestring (namestring pathname)))
             (if (or (search "@" namestring) (search ":" namestring)) pathname
                 (replace-regexp (namestring (translate-logical-pathname pathname)) "~/"
                                 (namestring (user-homedir-pathname))))))
         (dotted-relative-pathname (source-list)
           (destructuring-bind (head tail) source-list
             (format nil "/~{~a/~}./~{~a/~}" head tail))))

    (labels ((plist-keys (plist) (when plist
                                   (cons (first plist) (plist-keys (rest (rest plist))))))
             (plist-values (plist) (when (consp (rest plist))
                                     (cons (second plist) (plist-values (rest (rest plist)))))))

      (let ((command-list 
              (remove nil
                      (cons "rsync" 
                            (cons (when options (format nil "-~{~a~}" options))
                                  (append 
                                   (mapcar #'(lambda(option) (concatenate 'string "--" option))
                                           long-form-options)

                                   (mapcan #'(lambda(key value)
                                               (list (format nil "--~(~a~)" key)
                                                     value)) (plist-keys options-plist) (plist-values options-plist))
                                
                                   (list
                                    (etypecase source
                                      (list (dotted-relative-pathname source))
                                      ((or string pathname)
                                       (expanded-pathname-string source))))

                                   (list (if (search ":" (namestring dest)) dest
                                             (expanded-pathname-string (namestring dest))))))))))
        (when (or print-command? dry-run?) (format t "~s~%" command-list))
        (unless dry-run?
          (uiop:with-current-directory (directory) 
            ;;
            ;; FLAG capture this pattern as a standard form of run-program:
            ;;
            (multiple-value-bind (output error-output return-code)
                (run-program command-list :output :string :error-output :string :ignore-error-status t)
              (unless (zerop return-code)
                (error "The following command returned an error:

~s

The output was:

~a

The error-output was:

~a

and the return-code was:

~a

"
                       command-list output error-output return-code)))))))))

#+linux
(defun getuid ()
  #-(or allegro ccl sbcl) (error "need getuid impl.")
  (#+allegro excl.osi:getuid #+ccl ccl::getuid #+sbcl sb-posix:getuid))

#+linux
(defun setuid (num)
    #-(or allegro ccl sbcl) (error "need setuid impl.")
    (#+allegro excl.osi:setuid #+ccl ccl::setuid #+sbcl sb-posix:setuid num))

#+linux
(defun setgid (num)
    #-(or allegro ccl sbcl) (error "need setgid impl.")
    (#+allegro excl.osi:setgid #+ccl ccl::setgid #+sbcl sb-posix:setgid num))

  
(defun send-letter (host from to subject body &key cc bcc reply-to headers attachments
						(port 25) ssl authentication ssl-client-keywords)
  #+(or sbcl ccl)
  (if (find-package :cl-smtp)
      (funcall (read-from-string "cl-smtp:send-email")
	       host from to subject body
	       :cc cc :bcc bcc :reply-to reply-to
	       :extra-headers headers :attachments attachments
	       ;;
	       ;; :ssl :starttls (port 587) and :ssl :tls (port 465) used
	       ;; to fail the TLS handshake with a cl+ssl error against
	       ;; servers that need SNI (tested with smtppro.zoho.com;
	       ;; gendl issue #172).  The local patch to cl-smtp below
	       ;; passes the host to cl+ssl as the TLS hostname.
	       ;;
	       :port port :ssl ssl :authentication authentication)
      (warn "Send-letter attempted but cl-smtp is not
loaded.  You may want to `(ql:quickload :cl-smtp)` or otherwise add
cl-smtp to your dependencies.~%"))
  #+allegro
  (progn

    (let* ((starttls? (eq ssl :starttls))
	   (ssl? (and ssl (not starttls?)))

	    (host (if (consp host)
		      (error "host must be a string. Use :port and :ssl as separate key arguments")
		      (append (list host :port port :starttls starttls? :ssl ssl?)
			      ssl-client-keywords))))
	  
      (destructuring-bind (login password) (or authentication (list nil nil))

	(require :smtp)
	(funcall (read-from-string "net.post-office:send-letter")
		 host from to body
		 :subject subject
		 :cc cc :bcc bcc :reply-to reply-to
		 :headers headers :attachments attachments :login login
		 :password password)))))


;;;
;;; LOCAL PATCH to cl-smtp (the Quicklisp release: 20210228, and
;;; still 20241012 in the 2026-01-01 dist, checked 2026-10-08 -- that
;;; release's smtp-handshake passes no :hostname either, and its two
;;; function bodies are the ones below apart from :host and a
;;; print-debug), kept here pending an upstream fix; remove it once
;;; the dist carries a cl-smtp that passes :hostname itself (gendl
;;; issue #172).
;;;
;;; cl-smtp's SMTP-HANDSHAKE upgrades the connection with
;;; cl+ssl:make-ssl-client-stream but never passes :hostname, in both
;;; the STARTTLS path (:ssl :starttls or t) and the SSL path (:ssl
;;; :tls).  Without it the client sends no SNI, so servers that need
;;; SNI fail the handshake, and cl+ssl verifies the certificate chain
;;; but not that the certificate names the host.  The host never
;;; reaches SMTP-HANDSHAKE, so both DO-WITH-SMTP-MAIL (which has the
;;; host) and SMTP-HANDSHAKE (which takes it as a new :host keyword)
;;; are redefined here.  Apart from :host and the :hostname it feeds,
;;; both bodies are the upstream ones (Allegro branches dropped).
;;;
;;; Non-Allegro only: Allegro sends mail through net.post-office.
;;; Glisp depends on cl-smtp for non-Allegro, but the read-time test
;;; below skips the patch, rather than failing to read it, wherever
;;; cl-smtp is not loaded when this file is compiled.
;;;
#-allegro
#+#.(cl:if (cl:find-package :cl-smtp) '(:and) '(:or))
(progn
  (defun cl-smtp::do-with-smtp-mail (host envelope-sender to thunk
                                     &key port authentication ssl local-hostname
                                       (external-format :utf-8))
    (usocket:with-client-socket (socket stream host port :element-type '(unsigned-byte 8))
      (setf stream (flexi-streams:make-flexi-stream
                    stream
                    :external-format (flexi-streams:make-external-format
                                      external-format :eol-style :lf)))
      (let ((stream (cl-smtp::smtp-handshake stream
                                             :host host
                                             :authentication authentication
                                             :ssl ssl
                                             :local-hostname local-hostname)))
        (cl-smtp::initiate-smtp-mail stream envelope-sender to)
        (funcall thunk stream)
        (cl-smtp::finish-smtp-mail stream))))

  (defun cl-smtp::smtp-handshake (stream &key host authentication ssl local-hostname)
    "Perform the initial SMTP handshake on STREAM.  Returns the stream
to use further down in the conversation, which may be different from
the original stream if we switched to SSL.  HOST, when a string, goes
to cl+ssl as the TLS hostname (SNI and certificate host check)."
    (unless (or ssl authentication)
      ;; Classic SMTP handshake when no ESMTP features are wanted.
      (cl-smtp::smtp-command stream nil 220)
      (cl-smtp::smtp-command stream (format nil "HELO ~A" (usocket::get-host-name)) 250)
      (return-from cl-smtp::smtp-handshake stream))
    (let ((features)
          (flexi-external-format (flexi-streams:flexi-stream-external-format stream)))
      (labels ((read-greetings ()
                 (cl-smtp::smtp-command stream nil 220))
               (do-ehlo ()
                 (setf features (rest (cl-smtp::smtp-command
                                       stream (format nil "EHLO ~A" local-hostname) 250))))
               (convert-connection-to-ssl ()
                 (setf stream
                       (let ((s (flexi-streams:flexi-stream-stream stream)))
                         (cl+ssl:make-ssl-client-stream
                          (cl+ssl:stream-fd s)
                          :hostname (and (stringp host) host)
                          :close-callback (lambda () (close s)))))
                 (setf stream (flexi-streams:make-flexi-stream
                               stream :external-format flexi-external-format))))
        (ecase ssl
          ((t :starttls)
           (read-greetings)
           (do-ehlo)
           (unless (find "STARTTLS" features :test #'equal)
             (error "this server does not supports TLS"))
           (cl-smtp::smtp-command stream "STARTTLS" 220)
           (convert-connection-to-ssl)
           ;; After STARTTLS the connection is "like new": EHLO again
           ;; to switch to ESMTP and read the announced features.
           (do-ehlo))
          (:tls
           (convert-connection-to-ssl)
           (read-greetings)
           (do-ehlo))
          ((nil)
           (read-greetings)
           (do-ehlo))))
      (when authentication
        (cl-smtp::smtp-authenticate stream authentication features)))
    stream))


(defun increment-object-counter ()
  (bt2:atomic-integer-incf *object-counter-atomic*))


;;
;; A time limit that is safe in a web server's worker.
;;
;; bordeaux-threads' with-timeout starts a thread that sleeps and then
;; interrupts the caller, and stops that thread only when its body ends
;; NORMALLY: a body left by an error or a throw leaves the sleeper
;; alive, and it interrupts the calling thread when its time is up,
;; whatever that thread is doing by then.  On Clozure CL an AllegroServe
;; worker interrupted while it waits for its next request never takes
;; another, and the server stops answering when that worker's turn comes
;; round.  Here the sleeper is stopped however the body ends, and it
;; interrupts nothing once the body has ended.
;;

(define-condition deadline-reached ()
  ((mark :initarg :mark :reader deadline-reached-mark)))

;; On the Lisps whose own form holds an interrupt (without-interrupts)
;; this is the definition as it has been since 2026-11.  Allegro CL
;; without SMP has its own, below.
;;
;; On Allegro CL 11.0 a sleep of 75 ms or less returns at once, and a
;; longer one returns about 75 ms early when another thread makes short
;; sleeps in the meantime (measured).  With SMP a limit of 75 ms or less
;; therefore fired the moment it was set, cutting a 20 ms body under a
;; 50 ms limit every time, and a longer limit on a body that naps 10 ms
;; at a time came due 75 ms early.  So on Allegro CL the
;; sleeper sleeps *deadline-early-seconds* longer than the limit and
;; never less than 0.1 s: the limit is late by that much at most, and
;; never early.  The wait for an interrupt on its way is in steps of
;; 0.1 s there for the same reason.

#+allegro
(defparameter *deadline-early-seconds* 0.08
  "Seconds added to a time limit on Allegro CL before its sleep or its
mp:with-timeout is given it.  A timer there fires as soon as a thread
waits with 75 ms or less of the time left (measured on Allegro CL 11.0:
73 to 76 ms before the time, never more), and at once, whatever its body
does, when the whole time is 75 ms or less: without SMP a limit of 50 ms
on mp:with-timeout cut a body that does nothing, every time.")

#+(or sbcl ccl (and allegro smp))
(defun call-with-deadline (seconds function)
  "Value of FUNCTION, a function of no arguments, called in this thread.
Signals bt2:timeout, a serious-condition, in this thread if FUNCTION has
not returned within SECONDS.  However FUNCTION is left -- a return, an
error, a throw -- no timer is left behind to interrupt this thread
later.

:arguments (seconds \"Number\"
            function \"Function of no arguments\")"
  (let* ((caller (bt2:current-thread))
         (lock (bt2:make-lock :name "glisp deadline"))
         (state :running)               ; then :fired or :done, under the lock
         (delivered? nil)
         (mark (list seconds))
         (sleeper
           (bt2:make-thread
            #'(lambda ()
                (sleep #-allegro seconds
                       #+allegro (max 0.1 (+ seconds *deadline-early-seconds*)))
                (bt2:with-lock-held (lock)
                  (when (eq state :running)
                    (setq state :fired)
                    (bt2:interrupt-thread caller
                                          #'(lambda ()
                                              (setq delivered? t)
                                              (signal 'deadline-reached :mark mark))))))
            :name "glisp deadline")))
    (unwind-protect
         (handler-bind ((deadline-reached
                          #'(lambda (condition)
                              (when (eq (deadline-reached-mark condition) mark)
                                (error 'bt2:timeout :length seconds)))))
           (funcall function))
      (let ((fired? (bt2:with-lock-held (lock)
                      (prog1 (eq state :fired)
                        (when (eq state :running) (setq state :done))))))
        (if fired?
            ;; the interrupt is on its way: let it land here, where it
            ;; finds no handler, and not on whatever this thread does next
            (loop repeat #-allegro 200 #+allegro 20 until delivered?
                  do (sleep #-allegro 0.01 #+allegro 0.1))
            (when (bt2:thread-alive-p sleeper)
              (ignore-errors (bt2:destroy-thread sleeper))))))))

;; Allegro CL without SMP runs one thread at a time and changes threads
;; only when the running one waits or its time slice (two seconds) is
;; up.  There a sleep of 75 ms or less returns at once and is no wait: a
;; body that naps that way in a loop was never set aside, the timer
;; thread of the definition above never ran, and a one-second limit
;; never fired: the body ran its six seconds out.  A one-second limit on
;; a body that only computes fired after four (Allegro CL 11.0,
;; 2026-12-05).  The Lisp's own mp:with-timeout needs no second thread:
;; it fires on both bodies, in the thread a Lisp starts in and in any
;; other.  With SMP the definition above holds its limit on both, and is
;; the one in use.
;;
;; mp:with-timeout stands back from a stretch in without-interrupts as
;; the interrupt did.  It does not stand back from a cleanup form: one
;; that takes time is cut short when the limit comes due in it, as it is
;; on SBCL and on Allegro CL with SMP.  The release of a slot's claim in
;; base, a compare-and-swap in a cleanup form, was not cut once by
;; 12,000 limits that fired on a loop of claims and releases.

#+(and allegro (not smp))
(defun call-with-deadline (seconds function)
  "Value of FUNCTION, a function of no arguments, called in this thread.
Signals bt2:timeout, a serious-condition, in this thread if FUNCTION has
not returned within SECONDS.  However FUNCTION is left -- a return, an
error, a throw -- no timer is left behind to interrupt this thread
later.

This is the definition for Allegro CL without SMP, on the Lisp's own
mp:with-timeout; it starts no thread.  FUNCTION is left by a throw,
which no handler inside it sees, and bt2:timeout is signaled when its
cleanup forms have run.  The limit is never early: see
*deadline-early-seconds*.

:arguments (seconds \"Number\"
            function \"Function of no arguments\")"
  (mp:with-timeout ((+ seconds *deadline-early-seconds*)
                    (error 'bt2:timeout :length seconds))
    (funcall function)))

(defvar *deadline-resend-seconds* 60
  "How long, in seconds, a time limit that keeps standing back from a
stretch that must not be cut short is sent again before it is given up.
Read only where call-with-deadline has no native form to rely on.")

#-(or sbcl ccl allegro)
(defun call-with-deadline (seconds function)
  "Value of FUNCTION, a function of no arguments, called in this thread.
Signals bt2:timeout, a serious-condition, in this thread if FUNCTION has
not returned within SECONDS.  However FUNCTION is left -- a return, an
error, a throw -- no timer is left behind to interrupt this thread
later.

This is the definition for a Lisp with no form of its own that holds an
interrupt for the whole of a stretch (ECL: see without-interrupts).  A
limit that comes due while this thread is in such a stretch stands back
and is sent again, at lengthening intervals, until it lands outside one
or FUNCTION has returned; it is given up after
*deadline-resend-seconds*, so that a thread which stays in such
stretches does not draw interrupts without end.

:arguments (seconds \"Number\"
            function \"Function of no arguments\")"
  (let* ((caller (bt2:current-thread))
         (lock (bt2:make-lock :name "glisp deadline"))
         (state :running)               ; then :fired or :done, under the lock
         (delivered? nil)
         (finished? nil)                ; the caller is past waiting, or the limit was given up
         (mark (list seconds))
         (sleeper
           (bt2:make-thread
            #'(lambda ()
                (sleep seconds)
                (when (bt2:with-lock-held (lock)
                        (when (eq state :running)
                          (setq state :fired)
                          t))
                  (let ((pause 0.005) (waited 0))
                    (loop
                      (when (or delivered? finished?) (return))
                      (when (> waited *deadline-resend-seconds*)
                        (setq finished? t)
                        (return))
                      (ignore-errors
                       (bt2:interrupt-thread
                        caller
                        #'(lambda ()
                            (cond (finished? nil)
                                  ;; not now: it is sent again
                                  (*interrupts-deferred?* nil)
                                  (t (setq delivered? t)
                                     (signal 'deadline-reached :mark mark))))))
                      (sleep pause)
                      (incf waited pause)
                      (setq pause (min 0.2 (* 2 pause)))))))
            :name "glisp deadline")))
    (unwind-protect
         (handler-bind ((deadline-reached
                          #'(lambda (condition)
                              (when (eq (deadline-reached-mark condition) mark)
                                (error 'bt2:timeout :length seconds)))))
           (funcall function))
      (let ((fired? (bt2:with-lock-held (lock)
                      (prog1 (eq state :fired)
                        (when (eq state :running) (setq state :done))))))
        (if fired?
            ;; the interrupt is on its way: let it land here, where it
            ;; finds no handler, and not on whatever this thread does next
            (progn
              (loop repeat 200 until (or delivered? finished?) do (sleep 0.01))
              (setq finished? t))
            (when (bt2:thread-alive-p sleeper)
              (ignore-errors (bt2:destroy-thread sleeper))))))))

(defmacro with-deadline ((seconds) &body body)
  "Value of BODY.  Signals bt2:timeout if BODY takes longer than SECONDS.
Use this, not bordeaux-threads' with-timeout, in anything a web request
may run: see call-with-deadline."
  `(call-with-deadline ,seconds #'(lambda () ,@body)))
