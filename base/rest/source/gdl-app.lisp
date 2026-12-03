#|

 - Set SBCL_HOME correctly in start script for made app.
 \/ Disable :deploy? for non-linux platforms for now.

|#

(in-package :gdl)

(defparameter *ci-info* nil)

(defparameter *restart-app-function* nil)
(defparameter *restart-init-function* nil)


(define-object gdl-app-scripts-mixin ()

  :input-slots
  (application-name
   (ci-info *ci-info*)
   (generate-scripts? nil)
   (deploy-target-toplevel "/opt/")

   (scripts (list (the start-script) (the safe-start-script) (the rc-dot-local)
                  (the shutdown-script) (the restart-script)))

   (os (uiop:operating-system))

   (start-script
    (case (the os)
      (:linux
       (list :contents (format nil "#!/bin/bash
# meant to be run as root -- process will setuid to normal user after webserver startup.

killall -q -9 ~a || true

kitchen=`dirname $0`

cd ${kitchen}/..
mkdir -p logs/

if [ -e ./sbcl/ ]; then
  export SBCL_HOME=\"$(realpath ./sbcl/)\"
fi

./~a -n >> logs/~a.log 2>&1
"
                               (the application-name)
                               (the application-name)
                               (the application-name))
             :name  (format nil "start~a" (case (getf (the ci-info) :branch)
                                            ((:master :main) "")
                                            (:devo "-devo")
                                            (otherwise "-test")))))
      (otherwise (warn "start-script not yet implemented for ~a.~%" (the os)))))

   (rc-dot-local
    (case (the os)
      (:linux
       (list :contents (format nil "#!/bin/sh -e

# meant to be run as root e.g. at boot time.

kitchen=`dirname $0`

script=~a

${kitchen}/${script} &

exit 0
"
                               (getf (the safe-start-script) :name))
             :name "rc.local"))
      (otherwise (warn "start-script not yet implemented for ~a.~%" (the os)))))

   (restart-script
    (case (the os)
      (:linux (list :name "restart"
                    :contents (format nil "#!/bin/bash

sudo killall -q -9 ~a || true
"
                                      (the application-name))))
      (otherwise (warn "restart-script not yet implemented for ~a.~%" (the os)))))
                    
   (safe-start-script
    (case (the os)
      (:linux
       (list :contents (format nil "#!/bin/bash

# meant to be run as root

killall -q -9 ~a || true

kitchen=`dirname $0`

while [ 1 ]
do
  ${kitchen}/~a
done
"
                               (getf (the start-script) :name)
                               (getf (the start-script) :name))
             :name (format nil "safe-start~a" (case (getf (the ci-info) :branch)
                                                ((:master :main) "")
                                                (:devo "-devo")
                                                (otherwise "-test")))))
      (otherwise (warn "safe-start-script not yet implemented for ~a.~%" (the os)))))

                    
   (shutdown-script
    (case (the os)
      (:linux (list :name "shutdown"
                    :contents (format nil "#!/bin/bash

sudo killall -q -9 ~a || true
sudo killall -q -9 ~a || true
sudo killall -q -9 ~a || true
"
                                      (getf (the safe-start-script) :name)
                                      (getf (the start-script) :name)
                                      (the application-name))))
      (otherwise (warn "shutdown-script not yet implemented for ~a.~%" (the os)))))
                    
                    

   (deploy? nil))

  
  :functions
  ((generate-scripts!
    ()

    (format t "~&Generating scripts...~%")
    
    (cond ((and (the deploy?) (glisp:featurep :linux))
           (let ((target (merge-pathnames (string-append (the application-name) "/")
                                          (the deploy-target-toplevel))))
             (glisp:rsync (the destination-directory) target :options (list "z" "a" "v"))

             
             ;; Populate kitchen with scripts from in-memory:
             (let ((kitchen (ensure-directories-exist  (merge-pathnames "kitchen/" target))))
               (mapc #'(lambda(script)
                         (destructuring-bind (&key name contents) script
                           (with-open-file (out (merge-pathnames name kitchen)
                                                :direction :output
                                                :if-exists :supersede
                                                :if-does-not-exist :create)
                             (write-string contents out))))
                     (the scripts))
               (uiop:with-current-directory (kitchen) (uiop:run-program "chmod 755 *"))

               ;;     (Assume we are running build on deploy host as same user)
	       (uiop:with-current-directory (kitchen)
                 (when (probe-file (getf (the restart-script) :name))
		   (multiple-value-bind (output error result)
                       (uiop:run-program (format nil "./~a"  (getf (the restart-script) :name))
					 :ignore-error-status t)
		     (print-variables output error result)))))))

	  ((the deploy?)
           (warn "The :deploy? option is not implemented for non-Linux platforms at this juncture.

Please contact info@genworks.com and/or consult base/rest/source/gdl-app.lisp in the repository:

   https://gitlab.common-lisp.net/gendl/gendl

"))

          (t )))))



#-allegro
(define-object gdl-app (gdl-app-scripts-mixin)
  :documentation (:description "Driver Object. Builds standalone GDL runtime executables and distributions from application FASLs, static folders, and startup hooks. Instantiate `gdl-app` and send `(the make!)`, or call `make-gdl-app` with the same keyword arguments."

                               :examples "```lisp
(in-package :gdl-user)

(make-gdl-app :application-name \"moon-shot\"
              :destination-directory \"/tmp/moon-shot/\"
              :overwrite? t
              :application-fasls (list \"/fasl-home/booster-rocket.fasl\"
                                       \"/fasl-home/lunar-module.fasl\"))
```"

                               :author "Genworks International")



  :input-slots
  (("Keyword. Target distribution level (for example `:runtime`, `:pro`, or `:gwl`). Defaults to `:runtime`."
    build-level :runtime)

   ("Symbol. Application class for Clozure CL `save-application`. Defaults to `'gendl-runtime-system`."
    application-class 'gendl-runtime-system)  ;; useful for CCL, have to port to SBCL and others.

   ("String. Name used for the generated application executable and image file. Defaults to `\"gdl-test-runtime\"`."
    application-name "gdl-test-runtime")


   ("Pathname or NIL. Optional root directory of the application source tree."
    application-source-home nil)

   ("List of Strings or NIL. Optional static asset subdirectory names associated with the application."
    static-folders nil)
   

   

   ("Function or NIL. Zero-argument function called in the initiating image before the build begins."
    pre-make-function nil)


   ("Function or NIL. Zero-argument function called in the initiating image after the build completes."
    post-make-function nil)

   ("Form or NIL. Expression evaluated in the target image after GDL runtime modules load and before `application-fasls` load. Defaults to `nil`."
    pre-load-form nil)

   ("Form or NIL. Expression evaluated in the target image after `application-fasls` finish loading. Defaults to `nil`."
    post-load-form nil)


   ("Boolean. When true, overwrite an existing `destination-directory`. Defaults to `nil`."
    overwrite? nil)

   ("Function, T, or NIL. Validator called on `destination-directory` before deletion when `overwrite?` is true (`t` deletes unconditionally)."
    overwrite-validation-function nil)

   ("Pathname. Directory created or overwritten for the runtime distribution. Defaults to `(the application-name)` under `(glisp:temporary-folder)`."
    destination-directory
    (merge-pathnames
     (make-pathname :directory (list :relative (the application-name)))
     (glisp:temporary-folder)))


   ("String. Human-readable display label, defaulting to capitalized `(the application-name)`."
    display-string (string-capitalize (the application-name)))

   ("Function Designator or NIL. Zero-argument function run at runtime application startup before `restart-app-function`. Defaults to `*restart-init-function*`."
    restart-init-function *restart-init-function*)

   ("Function Designator or NIL. Zero-argument main entry function run at runtime application startup. Defaults to `*restart-app-function*`."
    restart-app-function *restart-app-function*)


   ("List of Pathnames. Pre-compiled FASL files for the GDL application in load order, produced via `cl-lite` (`:create-fasl? t`) or ASDF `monolithic-compile-bundle-op`.

```lisp
(asdf:operate 'asdf:monolithic-compile-bundle-op :your-application-system-name)
(asdf:output-file 'asdf:monolithic-compile-bundle-op :your-application-system-name)
```"
    application-fasls nil)


   ;;
   ;; FLAG -- implement this.
   ;;
   ("Integer. Reserved heap space in bytes requested from the OS at startup. Defaults to 800000000."
    lisp-heap-size
    800000000)

   ("String. Contents written to `gdlinit.cl` inside `destination-directory`. Defaults to empty string."
    gdlinit-content "")


   ("Integer. Default Swank port selected from `:ci-info` branch (`1088` for `:master`/`:main`, `10088` for `:devo`, `10098` otherwise)."
    swank-port (case (getf (the ci-info) :branch)
                 ((:master :main) 1088)
                 (:devo 10088)
                 (otherwise 10098))))

  :computed-slots
  ((ci-info (let ((branch (uiop:getenv "CI_COMMIT_BRANCH"))
                  (sha (uiop:getenv "CI_COMMIT_SHA")))
              (list :branch (and branch (make-keyword branch))
                    :sha (and sha (make-keyword sha)))))


   (destination-exe (merge-pathnames (format nil "~a~a"
                                             (the application-name)
                                             #+windows ".exe" #-windows "")
                                     (the destination-directory)))


   (parent-directory (merge-pathnames "../" (the destination-directory)))

   (load-fasls-expression (when (the application-fasls)
                            `(mapcar #'load ',(the application-fasls))))


   #+nil
   (static-folder-paths
    (and (the application-source-home)
         (the static-folders)
         (probe-file (the application-source-home))
         (mapcar #'(lambda(subdir)
                     (let ((path (merge-pathnames (format nil "~a/" subdir)
                                                  (the application-source-home))))
                       (or (probe-file path)
                           (error "~s does not exist.~%" path))))(the static-folders))))
   

   (save-application-and-die-form
    (let ((branch (getf (the ci-info) :branch))
          (sha (getf (the ci-info) :sha))
          (application-key (make-keyword (the application-name))))

      #-(or ccl sbcl)
      (error "Please implement save-application-and-die-form for ~a.~%"
             (lisp-implementation-type))

      `(progn
         (gendl::deinitialize)
         ,(when branch
            `(setf (getf (getf *ci-info* ,application-key) :branch) ,branch
                   (getf (getf *ci-info* ,application-key) :sha) ,sha))

         ;;(setq *restart-init-function* ,(the restart-init-function))
         ,(when (the restart-init-function)
            `(setf (symbol-function '*restart-init-function*) ,(the restart-init-function)))

         ;;
         ;; FLAG -- if destination-directory already exists, and no
         ;; validation specified, error with continuation to delete.
         ;;


         #+sbcl (require :sb-posix)
         #+sbcl (require :sb-bsd-sockets)
         #+sbcl (require :sb-cltl2)
         #+sbcl (require :sb-rotate-byte)

         #+sbcl (glisp::set-init-hooks)
         #+sbcl (sb-ext:save-lisp-and-die (progn (ensure-directories-exist ,(the destination-exe))
                                                 ,(the destination-exe))
                                          :executable t)

         #+ccl
         (ccl:save-application (progn (ensure-directories-exist ,(the destination-exe))
                                      ,(the destination-exe))
                               :prepend-kernel t

                               ;;:clear-clos-caches t
                               :purify t
                               :application-class ',(the application-class)
                               :toplevel-function ,(the toplevel-function))
         #+ccl (ccl:quit))))


   (toplevel-function (when (the restart-app-function)
                        `(lambda()
                           (gendl::initialize :startup-banner? t)
                           ,(when (the restart-init-function)
                              `(funcall #',(the restart-init-function)))
                           (funcall #',(the restart-app-function)))))

   (exe-path (first (glisp:basic-command-line-arguments)))

   (exe-dir (make-pathname :name nil :type nil :defaults (the exe-path))))

  :functions
  ((copy-with-warning
    (source target &key (overwrite? t))
    (if (not (and source (probe-file source)))
        (warn "Could not find ~a.~%Not copying to ~a~%" source target)
        (progn
          (when (and overwrite? (probe-file target))
            (uiop:delete-directory-tree
             target :validate #'(lambda(dir)
                                  (search (namestring (the destination-directory))
                                          (namestring dir)))))
          (glisp:copy-directory source target))))

   (populate-static-folders
    ()
    (ensure-directories-exist (the destination-directory))

    (when (and (the gdlinit-content) (not (zerop (length (the gdlinit-content)))))
      (with-open-file (out (merge-pathnames "gdlinit.cl" (the destination-directory))
                           :direction :output :if-exists :supersede :if-does-not-exist :create)
        (write-string (the gdlinit-content) out)))


    (when (member (the build-level) (list :pro :runtime :gwl-graphics :gwl))
      ;; The browser apps' static trees (geysr, and sluice since
      ;; 2026-09-05): from the app's own source when its system is
      ;; loaded from source (a build from a checkout), else from the
      ;; <app>-static/ folder of the gdl home we are running in.
      (dolist (app (list :geysr :sluice))
        (let ((folder (format nil "~(~a~)-static/" app)))
          (the (copy-with-warning (or (ignore-errors
                                       (and (find-package :asdf)
                                            (probe-file (merge-pathnames "static/" (glisp:system-home app)))))
                                      (merge-pathnames folder glisp:*gdl-home*))
                                  (merge-pathnames folder (the destination-directory))))))
      (the (copy-with-warning (merge-pathnames "static/" glisp:*gdl-home*)
                              (merge-pathnames "static/" (the destination-directory)))))


    (when (member (the build-level) (list :pro :runtime :gwl-graphics :gwl :geom-base))
      (the (copy-with-warning (or (probe-file (merge-pathnames "test-certs/" glisp:*gdl-home*))
                                  (when (find-package :asdf)
                                    (probe-file (merge-pathnames "test-certs/"
                                                                 (glisp:system-home :zacl)))))
                              (merge-pathnames "test-certs/" (the destination-directory))))
      
      (the (copy-with-warning (or (probe-file (merge-pathnames "afm/" glisp:*gdl-home*))
                                  (when (find-package :asdf)
                                    (probe-file (merge-pathnames "afm/"
                                                                 (glisp:system-home :cl-pdf)))))
                              (merge-pathnames "afm/" (the destination-directory))))

      (the (copy-with-warning (or (probe-file (merge-pathnames "hyphen-patterns/" glisp:*gdl-home*))
                                  (when (find-package :asdf)
                                    (probe-file
                                     (merge-pathnames "hyphen-patterns/"
                                                      (glisp:system-home :cl-typesetting)))))
                              (merge-pathnames "hyphen-patterns/" (the destination-directory)))))


    #+sbcl
    (the (copy-with-warning (merge-pathnames "sbcl/" (the exe-dir))
                            (merge-pathnames "sbcl/" (the destination-directory))))

    #+ccl
    (dolist (dir (list "library/" "x86-headers64/" "arm64-headers/" "win64-headers/" "tools/"))
      (let ((source (merge-pathnames dir (the exe-dir))))
        (when (probe-file source)
          (the (copy-with-warning source (merge-pathnames dir (the destination-directory)))))))

    #+nil
    (dolist (static-folder (the static-folder-paths))
      (let* ((name (lastcar (pathname-directory static-folder)))
             (target-subdir (merge-pathnames (string-append name "/") target)))
        (glisp:rsync static-folder target-subdir
                     :options (list "z" "a" "d"))
        (when (search "patch" (namestring target-subdir))
          (uiop:run-program (format nil "chmod 770 ~a" target-subdir))))))


   ("Void. Does the application build and creates or replaces
  `(the destination-directory)` ."
    make!
    ()

    (when (the pre-make-function) (funcall (the pre-make-function)))

    (let ((load-file (merge-pathnames (format nil "~a-load.lisp" (gensym)) (glisp:temporary-folder))))
      (with-open-file (out load-file :direction :output :if-exists :supersede
                           :if-does-not-exist :create)
        (when (the pre-load-form) (print (the pre-load-form) out))
        (when (the load-fasls-expression) (print (the load-fasls-expression) out))
        (when (the post-load-form) (print (the post-load-form) out))
        (print (the save-application-and-die-form) out))


      (cond ((and (probe-file (the destination-directory)) (not (the overwrite?)))
             (restart-case
                 (error "~&The destination-directory, ~a, exists, and you
 have not specified `:overwrite? t` in your call to make-gdl-app.~%"
                        (the destination-directory))

               (do-nothing () (return-from :make! nil))
               (delete-anyway ()
                 :report "Delete the destination-directory and continue.
 (CAUTION: use this restart at your own risk.)"
                 (uiop:delete-directory-tree (probe-file (the destination-directory))
                                             :validate t))))

            ((probe-file (the destination-directory))
             (uiop:delete-directory-tree (probe-file (the destination-directory))
                                         :validate (the overwrite-validation-function))))

      ;;
      ;; Now fire up the appropriate executable with argument to load the above
      ;; load-file
      ;;
      (let ((rest-args #+ccl
                       (list "-n" "--batch" "-l" (namestring load-file) "-e" "(ccl:quit)")
                       #+sbcl
                       (list "--no-sysinit" "--no-userinit" "--load" (namestring load-file)
                             "--eval" "(ccl:quit)")
                       #-(or ccl sbcl) (error "Please implement rest-args for ~a"
                                              (lisp-implementation-type))))
        (multiple-value-bind
              (output error return-code)
            (uiop:with-current-directory ((the exe-dir))
              (uiop:run-program
               (cons (string-append "./" (file-namestring (the exe-path))) rest-args)
               :ignore-error-status t
               :error-output :string
               :output nil))
          (declare (ignore output))
          (unless (zerop return-code) (error error)))


        (the populate-static-folders))

      (when (the post-make-function) (funcall (the post-make-function)))
      
      (when (the generate-scripts?) (the generate-scripts!))

      (the destination-directory)

      ))))

#-allegro
(defun make-gdl-app (&rest args)
  "Pathname. Build a standalone GDL runtime distribution by instantiating `gdl-app` with ARGS and sending `(the make!)`, returning the destination directory pathname. See `gdl-app` for all supported keyword arguments."
  (the-object (apply #'make-object 'gdl-app args) make!))


(defun load-swank ()

  (flet
      ((get-swank-loader-path ()
         (let ((ql-home
                 (when glisp:*gendl-home*
                   (probe-file (merge-pathnames "quicklisp/" glisp:*gendl-home*)))))
           (unless ql-home (error "glisp:*gendl-home* not set or not set correctly.~%"))
           (let* ((swank-path-path
                    (probe-file
                     (merge-pathnames "dists/quicklisp/installed/systems/swank.txt" ql-home)))
                  (swank-asd-path
                    (and swank-path-path
                         (with-open-file (in swank-path-path) (read-line in)))))
             (and swank-asd-path
                  (merge-pathnames "swank-loader.lisp"
                                   (merge-pathnames swank-asd-path ql-home)))))))
    (let ((swank-loader-path (get-swank-loader-path)))
      (load swank-loader-path)
      (funcall (read-from-string "swank-loader:init") :setup t :load-contribs t :quiet t)
      (setf (symbol-value (read-from-string "swank-loader:*source-directory*"))
            (make-pathname :name nil :type nil :defaults swank-loader-path))
      (setf (symbol-value (read-from-string "swank-loader:*fasl-directory*"))
            (funcall (read-from-string "swank-loader::default-fasl-dir")))
      (setf (symbol-value (read-from-string "swank::*load-path*"))
            (list
             (funcall (read-from-string "swank-loader::contrib-dir")
                      (symbol-value (read-from-string "swank-loader:*source-directory*")))))
      (setf (symbol-value (read-from-string "swank-loader:*started-from-emacs*")) nil))


    (funcall (read-from-string "swank:swank-require")
             (read-from-string
              "(swank-io-package::swank-indentation
                swank-io-package::swank-trace-dialog
                swank-io-package::swank-package-fu
                swank-io-package::swank-presentations
                swank-io-package::swank-presentations
                swank-io-package::swank-macrostep
                swank-io-package::swank-fuzzy
                swank-io-package::swank-fancy-inspector
                swank-io-package::swank-c-p-c
                swank-io-package::swank-arglists
                swank-io-package::swank-repl)"))

    (setf (symbol-value (read-from-string "swank-loader::*fasl-directory*")) nil
          (symbol-value (read-from-string "swank-loader::*source-directory*")) nil
          (symbol-value (read-from-string "swank::*load-path*")) nil)))


    



      
