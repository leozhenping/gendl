;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(defparameter *ci-info* nil)

(defparameter *restart-app-function* nil)
(defparameter *restart-init-function* nil)

;;; Runtime state captured in a built application image or bundle boot script.
(defparameter *runtime-app-name* nil)
(defparameter *runtime-reopen-native-libraries?* t)
(defparameter *runtime-restart-init-function* nil)
(defparameter *runtime-restart-app-function* nil)
(defparameter *runtime-interactive?* nil)


;;; ---------------------------------------------------------------------------
;;; Section 1: Multi-Platform Support Matrix & Introspection
;;; ---------------------------------------------------------------------------

(defparameter *gdl-app-platforms*
  (list
   (list :platform :sbcl
         :label "SBCL"
         :default-strategy :native-image
         :supported-strategies '(:native-image :asdf-bundle)
         :executable "sbcl"
         :batch-args '("--noinform" "--non-interactive" "--no-sysinit" "--no-userinit")
         :load-flag "--load"
         :native-libraries-supported? t
         :image-dump-mechanism "uiop:dump-image (sb-ext:save-lisp-and-die :executable t)"
         :bundle-mechanism "asdf:monolithic-compile-bundle-op + boot.lisp"
         :caveats "Sets SBCL_HOME when ./sbcl/ is staged and LD_LIBRARY_PATH in wrapper launcher.")
   (list :platform :ccl
         :label "Clozure CL"
         :default-strategy :native-image
         :supported-strategies '(:native-image :asdf-bundle)
         :executable "ccl"
         :batch-args '("--no-init" "--batch")
         :load-flag "--load"
         :native-libraries-supported? t
         :image-dump-mechanism "uiop:dump-image (ccl:save-application :prepend-kernel t)"
         :bundle-mechanism "asdf:monolithic-compile-bundle-op + boot.lisp"
         :caveats "Stages CCL interface headers when present beside the build executable.")
   (list :platform :allegro
         :label "Allegro CL"
         :default-strategy :native-image
         :supported-strategies '(:native-image :asdf-bundle)
         :executable "alisp"
         :batch-args '("-qq" "-batch")
         :load-flag "-L"
         :native-libraries-supported? t
         :image-dump-mechanism "excl:generate-application (compiler-stripped runtime)"
         :bundle-mechanism "asdf:monolithic-compile-bundle-op + boot.lisp"
         :caveats "Compiler-stripped runtime by default (:include-compiler nil :discard-compiler t); commercial GDL enterprise overrides with license handling.")
   (list :platform :ecl
         :label "ECL"
         :default-strategy :asdf-bundle
         :supported-strategies '(:asdf-bundle :ecl-program)
         :executable "ecl"
         :batch-args '("--norc")
         :load-flag "--load"
         :native-libraries-supported? t
         :image-dump-mechanism "asdf:make-build (:type :program :monolithic t)"
         :bundle-mechanism "asdf:monolithic-compile-bundle-op + boot.lisp"
         :caveats "Requires full ECL with DFFI enabled for CFFI/foreign libraries; :ecl-program requires a C compiler toolchain.")
   (list :platform :clasp
         :label "Clasp"
         :default-strategy :native-image
         :supported-strategies '(:native-image :asdf-bundle)
         :executable "clasp"
         :batch-args '("--noinit" "--non-interactive")
         :load-flag "--load"
         :native-libraries-supported? t
         :image-dump-mechanism "uiop:dump-image / ext:save-lisp-and-die (falls back to :asdf-bundle)"
         :bundle-mechanism "asdf:monolithic-compile-bundle-op + boot.lisp"
         :caveats "Uses native snapshot when save-lisp-and-die is available; falls back cleanly to ASDF bundle + launcher.")
   (list :platform :egcl
         :label "Evergreen CL (EGCL)"
         :default-strategy :asdf-bundle
         :supported-strategies '(:asdf-bundle)
         :executable "egcl"
         :batch-args '("--no-init")
         :load-flag "--load"
         :native-libraries-supported? t
         :image-dump-mechanism nil
         :bundle-mechanism "asdf:monolithic-compile-bundle-op + boot.lisp"
         :caveats "Never dumps images by default: saved EGCL images lose cl+ssl CFFI callbacks on restore ('callback is freed or unavailable after image restore'). Native libraries require the dynamically linked glibc (gnu) EGCL build.")
   (list :platform :dotcl
         :label "dotcl (.NET)"
         :default-strategy :asdf-bundle
         :supported-strategies '(:asdf-bundle)
         :executable "dotcl"
         :batch-args '("--no-init")
         :load-flag "--load"
         :native-libraries-supported? t
         :image-dump-mechanism nil
         :bundle-mechanism "asdf:monolithic-compile-bundle-op + boot.lisp"
         :caveats "Runs on the .NET runtime via dotcl CLI; ships ASDF/Quicklisp built in and loads native libraries through dotcl CFFI.")
   (list :platform :miricl
         :label "miricl (WebAssembly)"
         :default-strategy :asdf-bundle
         :supported-strategies '(:asdf-bundle)
         :executable "miricl"
         :batch-args nil
         :load-flag nil
         :native-libraries-supported? nil
         :image-dump-mechanism nil
         :bundle-mechanism "ASDF/source bundle + miricl --directory launcher"
         :caveats "WebAssembly runtime under Node (miricl.js); no native dlopen for ELF/Mach-O/DLL shared libraries (skips smlib64.so and libmanifold.so staging)."))
  "Declarative platform build capabilities for make-gdl-app across supported Common Lisp implementations.")


(defun supported-make-gdl-app-platforms ()
  "Return the ordered list of platform keywords supported by make-gdl-app."
  (mapcar (lambda (entry) (getf entry :platform)) *gdl-app-platforms*))


(defun current-make-gdl-app-platform ()
  "Return the platform keyword for the currently running Common Lisp implementation."
  #+sbcl :sbcl
  #+ccl :ccl
  #+allegro :allegro
  #+ecl :ecl
  #+clasp :clasp
  #+egcl :egcl
  #+dotcl :dotcl
  #+miricl :miricl
  #-(or sbcl ccl allegro ecl clasp egcl dotcl miricl) :unknown)


(defun make-gdl-app-platform-info (&optional (platform :current))
  "Return a copy of the capability plist for PLATFORM (a keyword from
supported-make-gdl-app-platforms, or :current / nil for the running Lisp).
Signals an error if PLATFORM is unknown."
  (let* ((key (if (or (null platform) (eq platform :current))
                  (current-make-gdl-app-platform)
                  (make-keyword platform)))
         (entry (find key *gdl-app-platforms*
                      :key (lambda (item) (getf item :platform)))))
    (unless entry
      (error "Unsupported make-gdl-app platform ~s. Supported platforms: ~{~s~^, ~}."
             platform (supported-make-gdl-app-platforms)))
    (copy-list entry)))


(defun %resolve-build-strategy (platform requested-strategy allow-egcl-image-dump?)
  "Validate and resolve REQUESTED-STRATEGY (:auto, :native-image, :asdf-bundle,
or :ecl-program) for PLATFORM."
  (let* ((info (make-gdl-app-platform-info platform))
         (default (getf info :default-strategy))
         (supported (getf info :supported-strategies))
         (strategy (if (or (null requested-strategy) (eq requested-strategy :auto))
                       default
                       requested-strategy)))
    (when (and (eq platform :egcl)
               (eq strategy :native-image)
               (not allow-egcl-image-dump?))
      (error "Refusing :native-image on :egcl: saved EGCL images lose cl+ssl CFFI callbacks on restore ('callback is freed or unavailable after image restore'). Use :asdf-bundle (the default) or pass :allow-egcl-image-dump? t explicitly."))
    (unless (or (member strategy supported)
                (and (eq platform :egcl)
                     (eq strategy :native-image)
                     allow-egcl-image-dump?))
      (error "Build strategy ~s is not supported on platform ~s (supported: ~{~s~^, ~})."
             strategy platform supported))
    strategy))


;;; ---------------------------------------------------------------------------
;;; Section 2: Portable File & Native-Library Discovery / Staging
;;; ---------------------------------------------------------------------------

(defun %symbol-in-package (package-designator symbol-designator)
  "Look up SYMBOL-DESIGNATOR in PACKAGE-DESIGNATOR without signaling if absent.
Uses symbol-name of a symbol designator so case matches both ANSI and modern modes."
  (let ((pkg (find-package package-designator)))
    (when pkg
      (find-symbol (if (symbolp symbol-designator)
                       (symbol-name symbol-designator)
                       (string symbol-designator))
                   pkg))))


(defun %env-disabled-p (env-var)
  "True when environment variable ENV-VAR is set to none, false, 0, or nil."
  (let ((val (uiop:getenv env-var)))
    (and val
         (member val '("none" "false" "0" "nil") :test #'string-equal)
         t)))


(defun %ensure-directory-pathname (path)
  "Convert PATH into a directory pathname with trailing slash."
  (uiop:ensure-directory-pathname (pathname path)))


(defun %copy-directory-tree (from-dir to-dir)
  "Portably copy directory tree FROM-DIR into TO-DIR using UIOP."
  (let ((src (truename (%ensure-directory-pathname from-dir)))
        (dst (%ensure-directory-pathname to-dir)))
    (ensure-directories-exist dst)
    (uiop:collect-sub*directories
     src t t
     (lambda (directory)
       (dolist (from-file (uiop:directory-files directory))
         (when (probe-file from-file)
           (let* ((relative (uiop:enough-pathname from-file src))
                  (to-file (merge-pathnames relative dst)))
             (ensure-directories-exist to-file)
             (uiop:copy-file from-file to-file))))))
    dst))


(defun %chmod-executable (pathname)
  "Mark PATHNAME executable (0755) on Unix-like systems."
  (unless (eq (uiop:operating-system) :win)
    (uiop:run-program (list "chmod" "755" (namestring pathname))
                      :ignore-error-status t)))


(defun %safe-overwrite-directory-p (dir)
  "Default safety guard for :overwrite? t when no custom validation function is given.
Refuses filesystem root, user home directory, or empty pathnames."
  (let* ((resolved (ignore-errors (truename dir)))
         (home (ignore-errors (truename (user-homedir-pathname))))
         (parts (and resolved (pathname-directory resolved))))
    (and resolved
         (listp parts)
         (> (length parts) 1)
         (not (equal resolved home)))))


(defun %shared-library-filename-p (filename)
  "True if FILENAME looks like a shared library (.so, .so.N, .dylib, .dll)."
  (let ((lower (string-downcase filename)))
    (or (uiop:string-suffix-p lower ".so")
        (uiop:string-suffix-p lower ".dylib")
        (uiop:string-suffix-p lower ".dll")
        (let ((pos (search ".so." lower)))
          (and pos (< (+ pos 4) (length lower)))))))


(defun %smlib-release-string ()
  (let ((sym (%symbol-in-package :smlib '#:*release*)))
    (if (and sym (boundp sym) (stringp (symbol-value sym)))
        (symbol-value sym)
        "10.0.1")))


(defun %default-smlib-filename ()
  (let ((fn (%symbol-in-package :glisp '#:smlib-name)))
    (cond ((and fn (fboundp fn)) (funcall fn))
          ((eq (uiop:operating-system) :win)
           #+(or x86-64 x64 64bit) "smlib64.dll"
           #-(or x86-64 x64 64bit) "smlib.dll")
          ((eq (uiop:operating-system) :macosx)
           #+(or x86-64 x64 arm64 aarch64 64bit) "smlib64.dylib"
           #-(or x86-64 x64 arm64 aarch64 64bit) "smlib.dylib")
          (t
           #+(or linux86-64 x86-64 arm64 aarch64 64bit) "smlib64.so"
           #-(or linux86-64 x86-64 arm64 aarch64 64bit) "smlib.so"))))


(defun %collect-sibling-notices (directory names)
  "Return existing pathnames in DIRECTORY matching any filename in NAMES."
  (when (and directory (probe-file directory))
    (mapcan (lambda (name)
              (let ((found (probe-file (merge-pathnames name directory))))
                (when found (list found))))
            names)))


(defun %find-smlib-library ()
  "Locate the SMLib geometry kernel shared library and its attribution files.
Returns a descriptor plist or nil if not found."
  (let* ((lib-path-fn (%symbol-in-package :smlib '#:library-path))
         (release (%smlib-release-string))
         (release-dir (format nil "geom-kernel/SMLib~a/" release))
         (lib-name (%default-smlib-filename))
         (env-path (uiop:getenv "GENDL_SMLIB_LIBRARY"))
         (found
           (or (and lib-path-fn (fboundp lib-path-fn)
                    (ignore-errors (funcall lib-path-fn)))
               (and env-path (plusp (length env-path)) (probe-file env-path))
               (and glisp:*gdl-home*
                    (probe-file (merge-pathnames lib-name
                                                 (merge-pathnames release-dir glisp:*gdl-home*))))
               (and glisp:*gdl-program-home*
                    (probe-file (merge-pathnames lib-name
                                                 (merge-pathnames release-dir glisp:*gdl-program-home*))))
               (and glisp:*gdl-home*
                    (probe-file (merge-pathnames lib-name
                                                 (merge-pathnames "lib/" glisp:*gdl-home*))))
               (and glisp:*gendl-source-home*
                    (probe-file (merge-pathnames lib-name
                                                 (merge-pathnames "smlib/kernel/out/"
                                                                  glisp:*gendl-source-home*)))))))
    (when found
      (let* ((dir (uiop:pathname-directory-pathname found))
             (notices (%collect-sibling-notices dir '("NOTICE" "LICENSE" "VERSION"))))
        (list :kind :smlib
              :source (truename found)
              :filename (file-namestring found)
              :notices notices)))))


(defun %manifold-candidate-filenames ()
  (case (uiop:operating-system)
    (:macosx '("libmanifoldc.3.dylib" "libmanifoldc.dylib" "libmanifold.3.dylib" "libmanifold.dylib"))
    (:win '("manifoldc.dll" "libmanifoldc.dll" "manifold.dll" "libmanifold.dll"))
    (otherwise '("libmanifoldc.so.3" "libmanifold.so.3" "libmanifoldc.so" "libmanifold.so"))))


(defun %split-search-path (value)
  "Split a colon- or semicolon-delimited library search path string into directory pathnames."
  (when (and value (plusp (length value)))
    (let ((sep (if (eq (uiop:operating-system) :win) #\; #\:)))
      (mapcan (lambda (part)
                (when (plusp (length part))
                  (let ((p (ignore-errors (%ensure-directory-pathname part))))
                    (when (and p (probe-file p)) (list p)))))
              (uiop:split-string value :separator (list sep))))))


(defun %manifold-search-directories ()
  "Return candidate directories where libmanifold / libmanifoldc may reside."
  (let* ((cffi-dirs-sym (%symbol-in-package :cffi '#:*foreign-library-directories*))
         (cffi-dirs (when (and cffi-dirs-sym (boundp cffi-dirs-sym))
                      (mapcan (lambda (entry)
                                (let ((dir (cond ((or (pathnamep entry) (stringp entry))
                                                  (ignore-errors (%ensure-directory-pathname entry)))
                                                 ((and (consp entry) (eq (car entry) 'quote))
                                                  (ignore-errors (%ensure-directory-pathname (cadr entry))))
                                                 (t nil))))
                                  (when (and dir (probe-file dir)) (list dir))))
                              (symbol-value cffi-dirs-sym))))
         (manifold-path-sym (%symbol-in-package :manifold-mesh '#:*library-path*))
         (manifold-dir (when (and manifold-path-sym (boundp manifold-path-sym)
                                  (symbol-value manifold-path-sym))
                         (let ((p (probe-file (symbol-value manifold-path-sym))))
                           (when p (list (uiop:pathname-directory-pathname p))))))
         (env-dirs (append (%split-search-path (uiop:getenv "LD_LIBRARY_PATH"))
                           (%split-search-path (uiop:getenv "DYLD_LIBRARY_PATH"))))
         (home-dirs (mapcan (lambda (home)
                              (when home
                                (let ((lib (merge-pathnames "lib/" (%ensure-directory-pathname home))))
                                  (when (probe-file lib) (list lib)))))
                            (list glisp:*gdl-home* glisp:*gdl-program-home*)))
         (std-dirs (mapcan (lambda (d)
                             (when (probe-file d) (list (%ensure-directory-pathname d))))
                           '("/usr/local/lib/"
                             "/usr/lib/"
                             "/usr/lib/x86_64-linux-gnu/"
                             "/usr/lib/aarch64-linux-gnu/"
                             "/opt/manifold/runtime/"
                             "/opt/homebrew/lib/"))))
    (remove-duplicates (append manifold-dir cffi-dirs env-dirs home-dirs std-dirs)
                       :test #'equal)))


(defun %find-manifold-libraries ()
  "Locate Manifold shared libraries (libmanifoldc and libmanifold) and license files.
Returns a list of descriptor plists."
  (let ((candidates (%manifold-candidate-filenames))
        (dirs (%manifold-search-directories))
        (seen-names (make-hash-table :test #'equal))
        (seen-truenames (make-hash-table :test #'equal))
        (doc-notices (or (%collect-sibling-notices #p"/usr/local/share/doc/manifold/" '("LICENSE" "VERSION"))
                         (%collect-sibling-notices #p"/opt/manifold/runtime/" '("LICENSE" "VERSION"))))
        (results nil))
    (dolist (dir dirs)
      (dolist (name candidates)
        (unless (gethash name seen-names)
          (let ((path (probe-file (merge-pathnames name dir))))
            (when path
              (let ((true (truename path)))
                (unless (gethash true seen-truenames)
                  (setf (gethash name seen-names) t
                        (gethash true seen-truenames) t)
                  (push (list :kind :manifold
                              :source true
                              :filename name
                              :notices (when (null results) doc-notices))
                        results))))))))
    (nreverse results)))


(defun %expand-extra-foreign-library (spec)
  "Expand one user-supplied :foreign-libraries entry (file pathname, directory
pathname, or (:source PATH :filename NAME) plist) into descriptor plists."
  (cond
    ((and (consp spec) (keywordp (car spec)))
     (let* ((src (getf spec :source))
            (found (and src (probe-file src))))
       (if found
           (list (list :kind (or (getf spec :kind) :custom)
                       :source (truename found)
                       :filename (or (getf spec :filename) (file-namestring found))
                       :notices (getf spec :notices)))
           (progn
             (warn "Foreign library ~s not found; skipping." src)
             nil))))
    ((or (pathnamep spec) (stringp spec))
     (let ((found (probe-file spec)))
       (cond
         ((null found)
          (warn "Foreign library ~s not found; skipping." spec)
          nil)
         ((uiop:directory-pathname-p found)
          (mapcan (lambda (file)
                    (when (%shared-library-filename-p (file-namestring file))
                      (list (list :kind :custom
                                  :source (truename file)
                                  :filename (file-namestring file)
                                  :notices nil))))
                  (uiop:directory-files found)))
         (t
          (list (list :kind :custom
                      :source (truename found)
                      :filename (file-namestring found)
                      :notices nil))))))
    (t
     (warn "Unrecognized :foreign-libraries entry ~s; expected pathname, string, or plist." spec)
     nil)))


(defun discover-runtime-foreign-libraries (&key extra-libraries
                                             (include-smlib? t)
                                             (include-manifold? t))
  "Discover native shared libraries to stage into a standalone runtime app's lib/
directory.  Auto-detects SMLib (smlib64.so / .dylib / .dll) and Manifold
(libmanifoldc + libmanifold) plus any user-supplied EXTRA-LIBRARIES.
Returns a deduplicated list of plists (:kind :source :filename :notices)."
  (let ((raw (append (when include-smlib?
                       (let ((smlib (%find-smlib-library)))
                         (when smlib (list smlib))))
                     (when include-manifold?
                       (%find-manifold-libraries))
                     (mapcan #'%expand-extra-foreign-library extra-libraries)))
        (seen (make-hash-table :test #'equal))
        (out nil))
    (dolist (entry raw)
      (let ((fname (getf entry :filename)))
        (unless (gethash fname seen)
          (setf (gethash fname seen) t)
          (push entry out))))
    (nreverse out)))


(defun stage-runtime-foreign-libraries (destination-directory libraries)
  "Copy discovered native LIBRARIES into <DESTINATION-DIRECTORY>/lib/ alongside
their notice/license files.  Returns a list of staged library filenames."
  (when libraries
    (let ((lib-dir (merge-pathnames "lib/" (%ensure-directory-pathname destination-directory)))
          (staged nil))
      (ensure-directories-exist lib-dir)
      (dolist (entry libraries)
        (let* ((source (getf entry :source))
               (filename (getf entry :filename))
               (kind (getf entry :kind))
               (notices (getf entry :notices))
               (target (merge-pathnames filename lib-dir)))
          (when (and source (probe-file source))
            (uiop:copy-file source target)
            (push filename staged)
            (dolist (notice notices)
              (when (and notice (probe-file notice))
                (let ((notice-target
                        (merge-pathnames (format nil "~(~a~)-~a" kind (file-namestring notice))
                                         lib-dir)))
                  (uiop:copy-file notice notice-target)))))))
      (nreverse staged))))


;;; ---------------------------------------------------------------------------
;;; Section 3: Runtime Startup Native-Library & Kernel Initialization
;;; ---------------------------------------------------------------------------

(defun %resolve-runtime-app-directory (&optional app-directory)
  "Determine the runtime application directory at boot time."
  (let ((env-dir (uiop:getenv "GENDL_APP_DIR")))
    (cond
      (app-directory (%ensure-directory-pathname app-directory))
      ((and env-dir (plusp (length env-dir)) (probe-file env-dir))
       (%ensure-directory-pathname (truename env-dir)))
      (glisp:*gdl-home* (%ensure-directory-pathname glisp:*gdl-home*))
      (glisp:*gdl-program-home* (%ensure-directory-pathname glisp:*gdl-program-home*))
      (t (%ensure-directory-pathname (uiop:getcwd))))))


(defun %find-staged-manifoldc (lib-dir)
  (let ((candidates (case (uiop:operating-system)
                      (:macosx '("libmanifoldc.3.dylib" "libmanifoldc.dylib"))
                      (:win '("manifoldc.dll" "libmanifoldc.dll"))
                      (otherwise '("libmanifoldc.so.3" "libmanifoldc.so")))))
    (some (lambda (name)
            (probe-file (merge-pathnames name lib-dir)))
          candidates)))


(defun initialize-runtime-native-libraries (&key app-directory (reopen-kernels? t))
  "Configure foreign-library search paths for a built Gendl runtime application
so staged libraries under <app-dir>/lib/ are found on boot, and optionally reopen
SMLib and Manifold cleanly.  Honors GENDL_SOLIDS=none (and false/0/nil) and
GENDL_MESH_BOOLEANS=none gracefully.  Returns a diagnostic plist."
  (let* ((app-dir (%resolve-runtime-app-directory app-directory))
         (lib-dir (merge-pathnames "lib/" app-dir))
         (lib-exists? (and (probe-file lib-dir) t))
         (smlib-status :not-loaded)
         (manifold-status :not-loaded))
    (when lib-exists?
      ;; 1. Register <app-dir>/lib/ on CFFI search path.
      (let ((cffi-dirs (%symbol-in-package :cffi '#:*foreign-library-directories*)))
        (when (and cffi-dirs (boundp cffi-dirs))
          (pushnew lib-dir (symbol-value cffi-dirs) :test #'equal)))
      ;; 2. Register <app-dir>/lib/ on SMLib library directories.
      (let ((smlib-dirs (%symbol-in-package :smlib '#:*library-directories*)))
        (when (and smlib-dirs (boundp smlib-dirs))
          (pushnew lib-dir (symbol-value smlib-dirs) :test #'equal)))
      ;; 3. Point manifold-mesh:*library-path* at staged libmanifoldc when unset.
      (let ((manifold-path (%symbol-in-package :manifold-mesh '#:*library-path*))
            (staged-manifold (%find-staged-manifoldc lib-dir)))
        (when (and manifold-path (boundp manifold-path)
                   (null (symbol-value manifold-path))
                   staged-manifold)
          (setf (symbol-value manifold-path) staged-manifold))))
    ;; 4. Reopen geometry kernels if requested.
    (when reopen-kernels?
      (let ((smlib-init (%symbol-in-package :smlib '#:initialize)))
        (when (and smlib-init (fboundp smlib-init))
          (setf smlib-status
                (cond
                  ((%env-disabled-p "GENDL_SOLIDS")
                   ;; Let smlib::initialize fall back cleanly to Batten.
                   (funcall smlib-init)
                   :disabled)
                  (t
                   (if (funcall smlib-init) :loaded :unavailable))))))
      (let ((manifold-load (%symbol-in-package :manifold-mesh '#:load-library)))
        (when (and manifold-load (fboundp manifold-load))
          (setf manifold-status
                (cond
                  ((%env-disabled-p "GENDL_MESH_BOOLEANS")
                   :disabled)
                  (t
                   (if (ignore-errors (funcall manifold-load))
                       :loaded
                       :unavailable)))))))
    (list :app-directory app-dir
          :lib-directory (when lib-exists? lib-dir)
          :smlib smlib-status
          :manifold manifold-status)))


(defun %invoke-runtime-hook (hook)
  "Call HOOK (a function, a symbol naming a function, or a lambda expression)."
  (cond
    ((null hook) nil)
    ((functionp hook) (funcall hook))
    ((symbolp hook)
     (when (fboundp hook)
       (funcall (symbol-function hook))))
    ((and (consp hook) (eq (car hook) 'lambda))
     (funcall (compile nil hook)))
    (t
     (error "Invalid runtime hook ~s: expected function, symbol, or lambda expression." hook))))


(defun %runtime-app-entry ()
  "Unified startup entry point for standalone Gendl runtime executables and bundles."
  (glisp:set-default-float-format)
  (let ((env-app-dir (uiop:getenv "GENDL_APP_DIR")))
    (gendl::initialize :startup-banner? (not (or (uiop:getenv "GENDL_QUIET")
                                                 (uiop:getenv "EMACS_GDL"))))
    (when (and env-app-dir (plusp (length env-app-dir)) (probe-file env-app-dir))
      (let ((resolved (%ensure-directory-pathname (truename env-app-dir))))
        (setf glisp:*gdl-program-home* resolved
              glisp:*gdl-home* resolved
              glisp:*gendl-home* resolved))))
  (when *runtime-reopen-native-libraries?*
    (initialize-runtime-native-libraries))
  (when *runtime-restart-init-function*
    (%invoke-runtime-hook *runtime-restart-init-function*))
  (when *runtime-restart-app-function*
    (%invoke-runtime-hook *runtime-restart-app-function*))
  t)


(defun %runtime-repl-init-hook ()
  "Startup init hook for interactive (no restart-app-function) saved images."
  (glisp:set-default-float-format)
  (unless (uiop:getenv "EMACS_GDL")
    (gendl::initialize :startup-banner? (not (uiop:getenv "GENDL_QUIET"))))
  (when *runtime-reopen-native-libraries?*
    (initialize-runtime-native-libraries))
  (when *runtime-restart-init-function*
    (%invoke-runtime-hook *runtime-restart-init-function*)))


;;; ---------------------------------------------------------------------------
;;; Section 4: ASDF Bundling, Build Script & Launcher Generators
;;; ---------------------------------------------------------------------------

(defun build-asdf-bundle (systems &key destination-directory (mode :monolithic))
  "Compile one or more ASDF SYSTEMS into compiled FASL bundle(s) using ASDF's
monolithic-compile-bundle-op (when MODE is :monolithic) or compile-bundle-op
(when MODE is :per-system).  If DESTINATION-DIRECTORY is provided, copy the
resulting bundle file(s) there.  Returns the list of output pathnames."
  (let* ((system-list (if (listp systems) systems (list systems)))
         (asdf-pkg (find-package :asdf)))
    (unless asdf-pkg
      (error "ASDF is not loaded; load Quicklisp or (require :asdf) before calling build-asdf-bundle."))
    (let* ((op-name (ecase mode
                      (:monolithic '#:monolithic-compile-bundle-op)
                      (:per-system '#:compile-bundle-op)))
           (op-sym (or (%symbol-in-package :asdf op-name)
                       (error "This ASDF version lacks ~a." op-name)))
           (operate-fn (%symbol-in-package :asdf '#:operate))
           (output-files-fn (%symbol-in-package :asdf '#:output-files))
           (outputs nil))
      (dolist (sys system-list)
        (funcall operate-fn op-sym sys)
        (let ((files (funcall output-files-fn op-sym sys)))
          (dolist (file files)
            (if destination-directory
                (let* ((dest-dir (%ensure-directory-pathname destination-directory))
                       (target (merge-pathnames (file-namestring file) dest-dir)))
                  (ensure-directories-exist target)
                  (uiop:copy-file file target)
                  (push target outputs))
                (push file outputs)))))
      (nreverse outputs))))


(defun %serialize-hook-form (hook)
  "Convert HOOK into a printable Lisp form suitable for a build or boot script.
Symbol hooks serialize via find-symbol so scripts never fail at read time before
the application's own package has been loaded."
  (cond
    ((null hook) nil)
    ;; A string names the function as it would be typed, "package:name",
    ;; for a caller that does not have the application's package: it is
    ;; read once the application is loaded, as one name and nothing else,
    ;; with *read-eval* off.
    ((stringp hook)
     ;; the form's own variables are CL-USER's: a boot script is read by a
     ;; Lisp that may not have GDL's package yet
     `(let ((cl-user::hook-symbol
              (let ((*package* (find-package :common-lisp-user))
                    (*read-eval* nil))
                (multiple-value-bind (cl-user::name cl-user::end) (read-from-string ,hook)
                  (unless (every #'(lambda (cl-user::character)
                                     (member cl-user::character '(#\Space #\Tab #\Newline #\Return)))
                                 (subseq ,hook cl-user::end))
                    (error "Runtime hook ~s holds more than one name." ,hook))
                  cl-user::name))))
        (if (and cl-user::hook-symbol (symbolp cl-user::hook-symbol) (fboundp cl-user::hook-symbol))
            cl-user::hook-symbol
            (error "Runtime hook ~s names no function after loading application." ,hook))))
    ((symbolp hook)
     (let ((pkg (symbol-package hook)))
       (if pkg
           `(or (find-symbol ,(symbol-name hook) ,(package-name pkg))
                (error "Runtime hook symbol ~a:~a not found after loading application."
                       ,(package-name pkg) ,(symbol-name hook)))
           `',hook)))
    ((and (consp hook) (eq (car hook) 'lambda)) `#',hook)
    ((functionp hook)
     (error "Cannot serialize raw function object ~s into an external build script; pass a function symbol or (lambda () ...) expression." hook))
    (t
     (error "Invalid hook specification ~s; expected symbol, \"package:name\" string, or (lambda () ...) expression." hook))))


(defun %resolve-child-executable (platform explicit-executable)
  "Return the executable path or command name used to launch the build subprocess."
  (cond
    (explicit-executable
     (let ((found (probe-file explicit-executable)))
       (if found (namestring (truename found)) (namestring explicit-executable))))
    ((eq platform (current-make-gdl-app-platform))
     (or #+sbcl (and (boundp 'sb-ext:*core-pathname*)
                     sb-ext:*core-pathname*
                     (probe-file sb-ext:*core-pathname*)
                     (namestring (truename sb-ext:*core-pathname*)))
         #+ccl (let ((k (ignore-errors (funcall (read-from-string "ccl::kernel-path")))))
                 (and k (probe-file k) (namestring (truename k))))
         (let* ((argv0 (first (glisp:basic-command-line-arguments)))
                (direct (and argv0 (probe-file argv0)))
                (in-home (and argv0 glisp:*gdl-program-home*
                              (probe-file (merge-pathnames (file-namestring argv0)
                                                           glisp:*gdl-program-home*)))))
           (cond (direct (namestring (truename direct)))
                 (in-home (namestring (truename in-home)))
                 (argv0 argv0)
                 (t (getf (make-gdl-app-platform-info platform) :executable))))))
    (t
     (getf (make-gdl-app-platform-info platform) :executable))))


(defmacro %with-script-syntax (&body body)
  "Print forms into a native build's script so that the child Lisp that
reads it gets the same symbols back.  The script opens with an in-package
to CL-USER and is printed with CL-USER current: a symbol CL-USER cannot
see is written with its package, whatever package make-gdl-app was called
from.  (Printed in the caller's package, the script of a build started
with GDL's own package current named GDL's internal variables with no
package, and the child read them as CL-USER's.)"
  `(let ((*package* (find-package :common-lisp-user))
         (*print-pretty* t)
         (*print-case* :downcase)
         (*print-length* nil)
         (*print-level* nil)
         (*print-circle* nil)
         (*print-escape* t)
         (*print-readably* nil))
     ,@body))


(defun %child-load-systems-form (systems directories)
  "The form with which a build's child Lisp loads SYSTEMS from source,
finding their .asd files in DIRECTORIES.  A Gendl image carries no ASDF
until gdl:load-quicklisp brings it in, and the child reads each form of
its script whole before evaluating it, so everything that names an ASDF
or UIOP symbol goes in as a string, read after that call.  The source
registry and configuration the image was built with name directories of
the machine that built it; they are cleared, and the systems the image
already holds are declared immutable so that none is compiled again over
the running image."
  (let ((text
          (with-standard-io-syntax
            (let ((*package* (find-package :common-lisp-user)))
              (format nil "(progn ~
  (asdf:clear-source-registry) ~
  (asdf:clear-configuration) ~
  (setq asdf:*user-cache* (uiop/configuration::compute-user-cache)) ~
  (asdf:initialize-output-translations) ~
  (dolist (system gendl::*already-loaded-systems*) ~
    (asdf:register-immutable-system system)) ~
  (setq asdf:*central-registry* ~
        (append (mapcar (function pathname) (quote ~s)) asdf:*central-registry*)) ~
  (dolist (system (quote ~s)) ~
    (asdf:load-system system)))"
                      (mapcar #'namestring directories)
                      (mapcar (lambda (system) (string-downcase (string system)))
                              systems))))))
    `(progn
       (load-quicklisp)
       (let ((*package* (find-package :common-lisp-user)))
         (eval (read-from-string ,text))))))


(defun %child-batch-command (platform executable load-file &key dynamic-space-megabytes)
  "Return the argv list to run LOAD-FILE non-interactively in a child Lisp process.
DYNAMIC-SPACE-MEGABYTES, when given, is the heap size an SBCL child is started with."
  (let ((load-str (namestring load-file)))
    (ecase platform
      (:sbcl
       ;; A runtime option: it goes ahead of the toplevel options.
       (append (list executable)
               (when dynamic-space-megabytes
                 (list "--dynamic-space-size" (format nil "~d" dynamic-space-megabytes)))
               (list "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit"
                     "--load" load-str)))
      (:ccl
       (list executable "--no-init" "--batch" "--load" load-str "--eval" "(ccl:quit 0)"))
      (:allegro
       (list executable "-qq" "-batch" "-L" load-str "-e" "(excl:exit 0 :no-unwind t)"))
      (:ecl
       (list executable "--norc" "--load" load-str "--eval" "(ext:quit 0)"))
      (:clasp
       (list executable "--noinit" "--non-interactive" "--load" load-str "--eval" "(ext:quit 0)"))
      (:egcl
       (list executable "--no-init" "--load" load-str))
      (:dotcl
       (list executable "--no-init" "--load" load-str))
      (:miricl
       (list executable "--directory" (namestring (uiop:pathname-directory-pathname load-file)))))))


(defun %generate-launcher-script-contents (application-name platform strategy &key (os (uiop:operating-system)))
  "Return the POSIX shell (or Windows .bat) launcher script contents for an app built
for PLATFORM using STRATEGY."
  (let* ((info (make-gdl-app-platform-info platform))
         (exe-cmd (getf info :executable)))
    (if (eq os :win)
        (with-output-to-string (s)
          (format s "@echo off~%setlocal~%")
          (format s "set \"GENDL_APP_DIR=%~~dp0\"~%")
          (format s "if exist \"%GENDL_APP_DIR%lib\" set \"PATH=%GENDL_APP_DIR%lib;%PATH%\"~%")
          (if (member strategy '(:native-image :ecl-program))
              (format s "\"%GENDL_APP_DIR%~a.exe\" %*~%" application-name)
              (ecase platform
                (:sbcl (format s "sbcl --noinform --no-sysinit --no-userinit --load \"%GENDL_APP_DIR%boot.lisp\" %*~%"))
                (:ccl (format s "ccl --no-init --load \"%GENDL_APP_DIR%boot.lisp\" %*~%"))
                (:allegro (format s "alisp -qq -L \"%GENDL_APP_DIR%boot.lisp\" %*~%"))
                (:ecl (format s "ecl --norc --load \"%GENDL_APP_DIR%boot.lisp\" %*~%"))
                (:clasp (format s "clasp --noinit --load \"%GENDL_APP_DIR%boot.lisp\" %*~%"))
                (:egcl (format s "egcl --no-init --load \"%GENDL_APP_DIR%boot.lisp\" %*~%"))
                (:dotcl (format s "dotcl --no-init --load \"%GENDL_APP_DIR%boot.lisp\" %*~%"))
                (:miricl (format s "miricl --directory \"%GENDL_APP_DIR%\" %* < \"%GENDL_APP_DIR%boot.lisp\"~%")))))
        (with-output-to-string (s)
          (format s "#!/bin/sh~%")
          (format s "# Standalone runtime launcher for ~a (~a, ~(~a~))~%"
                  application-name (getf info :label) strategy)
          (format s "set -eu~%~%")
          (format s "APP_DIR=\"$(cd \"$(dirname \"$0\")\" && pwd)\"~%")
          (format s "export GENDL_APP_DIR=\"$APP_DIR\"~%~%")
          (format s "if [ -d \"$APP_DIR/lib\" ]; then~%")
          (format s "  export LD_LIBRARY_PATH=\"$APP_DIR/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"~%")
          (format s "  export DYLD_LIBRARY_PATH=\"$APP_DIR/lib${DYLD_LIBRARY_PATH:+:$DYLD_LIBRARY_PATH}\"~%")
          (format s "fi~%~%")
          (format s "if [ -d \"$APP_DIR/sbcl\" ] && [ -z \"${SBCL_HOME:-}\" ]; then~%")
          (format s "  export SBCL_HOME=\"$APP_DIR/sbcl\"~%")
          (format s "fi~%~%")
          (if (member strategy '(:native-image :ecl-program))
              (format s "exec \"$APP_DIR/~a\" \"$@\"~%" application-name)
              (ecase platform
                (:sbcl
                 (format s "exec \"${GENDL_LISP:-~a}\" --noinform --no-sysinit --no-userinit --load \"$APP_DIR/boot.lisp\" \"$@\"~%" exe-cmd))
                (:ccl
                 (format s "exec \"${GENDL_LISP:-~a}\" --no-init --load \"$APP_DIR/boot.lisp\" \"$@\"~%" exe-cmd))
                (:allegro
                 (format s "exec \"${GENDL_LISP:-~a}\" -qq -L \"$APP_DIR/boot.lisp\" \"$@\"~%" exe-cmd))
                (:ecl
                 (format s "exec \"${GENDL_LISP:-~a}\" --norc --load \"$APP_DIR/boot.lisp\" \"$@\"~%" exe-cmd))
                (:clasp
                 (format s "exec \"${GENDL_LISP:-~a}\" --noinit --load \"$APP_DIR/boot.lisp\" \"$@\"~%" exe-cmd))
                (:egcl
                 (format s "# EGCL runs compiled bundles rather than dumped images so cl+ssl CFFI callbacks stay valid.~%")
                 (format s "exec \"${GENDL_LISP:-~a}\" --no-init --load \"$APP_DIR/boot.lisp\" \"$@\"~%" exe-cmd))
                (:dotcl
                 (format s "exec \"${GENDL_LISP:-~a}\" --no-init --load \"$APP_DIR/boot.lisp\" \"$@\"~%" exe-cmd))
                (:miricl
                 (format s "exec \"${GENDL_LISP:-~a}\" --directory \"$APP_DIR\" \"$@\" < \"$APP_DIR/boot.lisp\"~%" exe-cmd))))))))


(defun %write-launcher-script (destination-directory application-name platform strategy)
  "Write the wrapper launcher script into DESTINATION-DIRECTORY and return its pathname."
  (let* ((os (uiop:operating-system))
         (filename (format nil "run-~a~a" application-name (if (eq os :win) ".bat" "")))
         (path (merge-pathnames filename (%ensure-directory-pathname destination-directory)))
         (contents (%generate-launcher-script-contents application-name platform strategy :os os)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede :if-does-not-exist :create)
      (write-string contents out))
    (%chmod-executable path)
    path))


(defun %write-bundle-boot-script (destination-directory
                                  &key application-name platform bundle-filenames
                                    pre-load-form post-load-form
                                    restart-init-function restart-app-function
                                    (reopen-native-libraries? t)
                                    ci-info)
  "Write portable <dest>/boot.lisp for :asdf-bundle applications.  The
script finds each symbol it needs at load time, by a name it takes from
a symbol its own reader has read ((string '#:quit)), so the name has the
case of the Lisp that loads the script, whether that Lisp's reader folds
to upper case or keeps case.

The launcher starts a plain Lisp on the script, so the script is a
series of top-level forms, each read only when the ones before it have
run: Gendl itself where the Lisp has none, then PRE-LOAD-FORM, then the
bundles, then POST-LOAD-FORM, then the runtime's start.  A form may
therefore name the symbols of a package that an earlier form loads.  The
script's own variables are CL-USER's, which any Lisp can read.

A Lisp that reads the script from its standard input goes on to the next
form when one signals.  The form that loads the bundles therefore records
that it reached its end, and the last form starts the runtime only then,
and only where the GDL package exists; otherwise it says on
*error-output* that the application is not started, and, for an
application with a RESTART-APP-FUNCTION, leaves with exit code 1 where
UIOP is there to do it."
  (let* ((dest (%ensure-directory-pathname destination-directory))
         (boot-path (merge-pathnames "boot.lisp" dest))
         (branch (getf ci-info :branch))
         (sha (getf ci-info :sha))
         (app-key (make-keyword application-name))
         (init-form (%serialize-hook-form restart-init-function))
         (app-form (%serialize-hook-form restart-app-function)))
    (with-open-file (out boot-path :direction :output :if-exists :supersede :if-does-not-exist :create)
      (format out ";;;; Generated by gdl:make-gdl-app for ~a (~a, :asdf-bundle)~%~%"
              application-name platform)
      (format out "(in-package :cl-user)~%~%")
      (%with-script-syntax
        (dolist (form
                 (list
                  ;; nothing of the application is loaded yet
                  '(defparameter cl-user::*gdl-app-bundles-loaded* nil)
                  ;; Gendl itself, where this Lisp has none
                  `(unless (find-package :gdl)
                     (let ((cl-user::ql-setup
                             (or (let ((cl-user::qh (and (find-package :uiop)
                                                         (funcall (find-symbol (string '#:getenv) :uiop) "QUICKLISP_HOME"))))
                                   (and cl-user::qh (probe-file (merge-pathnames "setup.lisp" cl-user::qh))))
                                 (probe-file (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))))
                       (when cl-user::ql-setup (load cl-user::ql-setup)))
                     (when (find-package :asdf)
                       (let ((cl-user::gendl-src (and (find-package :uiop)
                                                      (funcall (find-symbol (string '#:getenv) :uiop) "GENDL_SOURCE"))))
                         (when (and cl-user::gendl-src (probe-file cl-user::gendl-src))
                           (funcall (find-symbol (string '#:initialize-source-registry) :asdf)
                                    (list :source-registry (list :tree (pathname cl-user::gendl-src)) :inherit-configuration)))))
                     (cond
                       ((find-package :ql)
                        (funcall (find-symbol (string '#:quickload) :ql) :gendl))
                       ((find-package :asdf)
                        (funcall (find-symbol (string '#:load-system) :asdf) :gendl))))
                  pre-load-form
                  ;; the bundles, from beside the script or from GENDL_APP_DIR
                  `(let* ((cl-user::env-dir (and (find-package :uiop)
                                                 (funcall (find-symbol (string '#:getenv) :uiop) "GENDL_APP_DIR")))
                          (cl-user::app-dir
                            (cond
                              ((and cl-user::env-dir (plusp (length cl-user::env-dir)) (probe-file cl-user::env-dir))
                               (make-pathname :name nil :type nil
                                              :defaults (truename (if (char= (char cl-user::env-dir (1- (length cl-user::env-dir))) #\/)
                                                                      cl-user::env-dir
                                                                      (concatenate 'string cl-user::env-dir "/")))))
                              (*load-truename*
                               (make-pathname :name nil :type nil :defaults *load-truename*))
                              (t *default-pathname-defaults*)))
                          (cl-user::bundles-dir (merge-pathnames "bundles/" cl-user::app-dir)))
                     (dolist (cl-user::bundle ',bundle-filenames)
                       (load (merge-pathnames cl-user::bundle cl-user::bundles-dir)))
                     (setq cl-user::*gdl-app-bundles-loaded* t))
                  post-load-form
                  ;; the runtime's start, only over bundles that loaded
                  `(cond
                     ((and (find-package :gdl) cl-user::*gdl-app-bundles-loaded*)
                      ,@(when branch
                          `((let ((cl-user::ci-sym (find-symbol (string '#:*ci-info*) :gdl)))
                              (when cl-user::ci-sym
                                (setf (getf (getf (symbol-value cl-user::ci-sym) ,app-key) :branch) ,branch
                                      (getf (getf (symbol-value cl-user::ci-sym) ,app-key) :sha) ,sha)))))
                      (setf (symbol-value (find-symbol (string '#:*runtime-app-name*) :gdl)) ,application-name
                            (symbol-value (find-symbol (string '#:*runtime-reopen-native-libraries?*) :gdl)) ,reopen-native-libraries?
                            (symbol-value (find-symbol (string '#:*runtime-restart-init-function*) :gdl)) ,init-form
                            (symbol-value (find-symbol (string '#:*runtime-restart-app-function*) :gdl)) ,app-form)
                      (funcall (find-symbol (string '#:%runtime-app-entry) :gdl))
                      ,@(when app-form
                          '((when (and (find-package :uiop)
                                       (fboundp (find-symbol (string '#:quit) :uiop)))
                              (funcall (find-symbol (string '#:quit) :uiop) 0)))))
                     (t
                      (format *error-output* "~&~a is not started: ~a.~%" ,application-name
                              (if cl-user::*gdl-app-bundles-loaded*
                                  "this Lisp has no GDL package after its bundles loaded"
                                  "its bundles did not load"))
                      ,@(when app-form
                          '((when (and (find-package :uiop)
                                       (fboundp (find-symbol (string '#:quit) :uiop)))
                              (funcall (find-symbol (string '#:quit) :uiop) 1))))))))
          (when form
            (prin1 form out)
            (terpri out)
            (terpri out)))))
    boot-path))


(defun %write-app-manifest (destination-directory plist)
  "Write machine-readable metadata to <DESTINATION-DIRECTORY>/app-manifest.sexp."
  (let ((path (merge-pathnames "app-manifest.sexp"
                               (%ensure-directory-pathname destination-directory))))
    (with-open-file (out path :direction :output :if-exists :supersede :if-does-not-exist :create)
      (let ((*print-pretty* t)
            (*print-case* :downcase)
            (*print-length* nil)
            (*print-level* nil)
            (*print-circle* nil)
            (*print-escape* t)
            (*print-readably* nil))
        (prin1 plist out)
        (terpri out)))
    path))

(defun %allegro-application-options (caller-options &key lisp-heap-size newspace oldspace purify?)
  "Plist. The keyword arguments make-gdl-app gives excl:generate-application
after its own four hook arguments: CALLER-OPTIONS first (the
:generate-application-args left once the hooks are taken out), so that a
caller's value for a key wins over the one given here, then the ones
make-gdl-app sets.

:allow-existing-directory is among them because make! has by then settled
the destination directory itself (refused it, or emptied it under
:overwrite?) and created it, and generate-application refuses a directory
that exists unless it is told otherwise."
  (append caller-options
          (list :allow-existing-directory t
                :lisp-heap-size lisp-heap-size
                :newspace newspace
                :oldspace oldspace
                :include-compiler nil
                :discard-compiler t
                :include-devel-env nil
                :purify purify?
                :suppress-allegro-cl-banner t)))


;;; ---------------------------------------------------------------------------
;;; Section 5: Deployment Scripts Mixin & gdl-app Driver Object
;;; ---------------------------------------------------------------------------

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

if [ -d ./lib/ ]; then
  export LD_LIBRARY_PATH=\"$(realpath ./lib/)${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"
fi

./~a -n >> logs/~a.log 2>&1
"
                               (the application-name)
                               (the application-name)
                               (the application-name))
             :name (format nil "start~a" (case (getf (the ci-info) :branch)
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
             (let ((kitchen (ensure-directories-exist (merge-pathnames "kitchen/" target))))
               (mapc (lambda (script)
                       (destructuring-bind (&key name contents) script
                         (with-open-file (out (merge-pathnames name kitchen)
                                              :direction :output
                                              :if-exists :supersede
                                              :if-does-not-exist :create)
                           (write-string contents out))))
                     (the scripts))
               (uiop:with-current-directory (kitchen) (uiop:run-program "chmod 755 *"))
               (uiop:with-current-directory (kitchen)
                 (when (probe-file (getf (the restart-script) :name))
                   (multiple-value-bind (output error result)
                       (uiop:run-program (format nil "./~a" (getf (the restart-script) :name))
                                         :ignore-error-status t)
                     (print-variables output error result)))))))
          ((the deploy?)
           (warn "The :deploy? option is not implemented for non-Linux platforms at this juncture.

Please contact info@genworks.com and/or consult base/rest/source/gdl-app.lisp in the repository:

   https://gitlab.common-lisp.net/gendl/gendl

"))
          (t nil)))))


(define-object gdl-app (gdl-app-scripts-mixin)
  :documentation
  (:description "Driver Object. Builds standalone Gendl runtime applications across all
supported Common Lisp implementations (SBCL, CCL, Allegro CL, ECL, Clasp,
EGCL, dotcl, and miricl).

Invoke `(the make!)` on an instance of `gdl-app`, or call `make-gdl-app`
with the same keyword arguments.  Native-image platforms (SBCL, CCL, Clasp)
dump an executable via `uiop:dump-image`; Allegro uses compiler-stripped
`excl:generate-application`; ECL supports both ASDF bundles and `asdf:make-build`
executables; EGCL, dotcl, and miricl produce portable ASDF bundles with a
platform-tailored boot script and wrapper launcher.

Native geometry libraries (`smlib64.so` and `libmanifold.so.3` / `libmanifoldc.so.3`)
are auto-discovered, staged into `<destination>/lib/`, and reopened cleanly at
startup (honoring `GENDL_SOLIDS=none` and `GENDL_MESH_BOOLEANS=none`).

A native-image build runs in a child Lisp, which reads a script this object
writes.  The script is read in CL-USER: in `pre-load-form`, a symbol of a
package the child does not have yet (the application's own) cannot be read,
so name such a thing through a string or `find-symbol`.  With `load-systems`
the child loads the application from source, and the Lisp that calls
make-gdl-app needs neither the application nor ASDF.
"
   :examples "```lisp
(in-package :gdl-user)

(make-gdl-app :application-name \"moon-shot\"
              :destination-directory \"/tmp/moon-shot/\"
              :overwrite? t
              :application-systems '(:moon-shot)
              :restart-app-function 'moon-shot:start-server)

;; A web server loaded from source by the build's child, with a heap
;; ceiling of 4 GB on SBCL and only gwl's static tree beside it:
(make-gdl-app :application-name \"moon-shot\"
              :destination-directory \"/tmp/moon-shot/\"
              :overwrite? t
              :application-source-home \"/src/moon-shot/\"
              :system-directories '(\"common/\" \"moon-shot/\")
              :load-systems '(:moon-shot)
              :dynamic-space-megabytes 4096
              :support-folders '(:static)
              :restart-app-function \"moon-shot:start-server\")
```"
   :author "Genworks International")

  :input-slots
  (("Keyword. Target distribution level (for example `:runtime`, `:pro`, or `:gwl`). Defaults to `:runtime`."
    build-level :runtime)

   ("Symbol. Application class for Clozure CL `save-application`, used when no
`restart-app-function` is given. Defaults to `'gendl-runtime-system`."
    application-class 'gendl-runtime-system)

   ("String. Name used for the generated application executable, launcher, and manifest.
Defaults to `\"gdl-test-runtime\"`."
    application-name "gdl-test-runtime")

   ("Keyword. Target CL implementation (:sbcl, :ccl, :allegro, :ecl, :clasp,
:egcl, :dotcl, :miricl). Defaults to the currently running implementation."
    platform (current-make-gdl-app-platform))

   ("Keyword. Build strategy: :auto (platform default), :native-image,
:asdf-bundle, or :ecl-program."
    build-strategy :auto)

   ("List of Keywords or Strings. ASDF system names to compile into bundle FASL(s) via
ASDF's bundle operations and include in the runtime application."
    application-systems nil)

   ("Keyword. :monolithic (default, asdf:monolithic-compile-bundle-op) or
:per-system (asdf:compile-bundle-op) when building :application-systems."
    bundle-systems-mode :monolithic)

   ("List of Keywords or Strings. ASDF systems the build's child Lisp loads
from source, in order, after `pre-load-form` and before `application-fasls`.
The child gets ASDF from `gdl:load-quicklisp`, finds the systems through
`system-directories`, and compiles into the usual fasl cache, so a second
build of unchanged source only loads.  Nothing is loaded into the Lisp that
calls make-gdl-app, which `application-systems` needs.  For the
:native-image strategy on SBCL, CCL and Clasp.  Defaults to nil."
    load-systems nil)

   ("List of Pathnames or Strings. The directories that hold the .asd files
of `load-systems` and of the local systems they depend on, each either
absolute or relative to `application-source-home`.  Defaults to nil."
    system-directories nil)

   ("Integer or NIL. On SBCL, the heap ceiling of the built image, in
megabytes.  The build's child is started with `--dynamic-space-size`, and
an executable image keeps the size it was saved with: it ignores that
option on its own command line.  NIL, the default, keeps the size the
building Lisp was started with.  A server run under a memory limit wants
a ceiling above the limit: the operating system then ends a process that
outgrows the limit, where one whose heap fills first stops in SBCL's
low-level debugger, alive and answering nothing.  Other Lisps ignore it."
    dynamic-space-megabytes nil)

   ("List of Keywords. Which of Gendl's own support folders are staged
beside the executable, where they are found: `:static` (gwl's static
tree, where the scripts and stylesheets of every gwl page come from),
`:sluice-static`, `:geysr-static`, `:test-certs`, and `:afm` and
`:hyphen-patterns` for PDF output.  Defaults to all six; an application
that needs fewer names the ones it uses."
    support-folders (list :static :sluice-static :geysr-static
                          :test-certs :afm :hyphen-patterns))

   ("Pathname or NIL. Optional root directory of the application source tree."
    application-source-home nil)

   ("List. Relative subdirectories under application-source-home, absolute
directory pathnames, or (source-dir . target-subdir) conses to stage into
the application distribution."
    static-folders nil)

   ("List. Additional foreign library pathnames, directories, or plists to
stage into <destination>/lib/."
    foreign-libraries nil)

   ("Boolean. Auto-discover and stage Gendl's native libraries (smlib64.so and
libmanifold.so / libmanifoldc.so) into <destination>/lib/. Defaults to t."
    include-native-libraries? t)

   ("Boolean. Automatically configure <app-dir>/lib/ and reopen native geometry
kernels on startup. Defaults to t."
    reopen-native-libraries? t)

   ("Boolean. Write a portable wrapper launcher script run-<application-name>
that sets GENDL_APP_DIR, LD_LIBRARY_PATH, and SBCL_HOME. Defaults to t."
    generate-launcher? t)

   ("Boolean. Keep interactive REPL behavior when dumping with uiop:dump-image.
Defaults to nil (non-interactive runtime when restart-app-function is supplied)."
    interactive? nil)

   ("Boolean or Integer. Optional compression setting passed to uiop:dump-image on
SBCL (nil, t, or integer -1..9). Defaults to nil."
    compression nil)

   ("Pathname or NIL. Optional explicit path to the Lisp executable used to spawn
the build child. Defaults to nil (the running implementation's own)."
    child-executable nil)

   ("Boolean. Override the EGCL safety guard against dumping images with cl+ssl
callbacks. Defaults to nil."
    allow-egcl-image-dump? nil)

   ("Plist. Extra keyword arguments forwarded to Allegro CL's
excl:generate-application. A value given here wins over the one make-gdl-app
would give for the same key. The four hook keys (`:pre-load-form`,
`:post-load-form`, `:restart-init-function`, `:restart-app-function`) are
taken out of the list and used in place of the inputs of those names."
    generate-application-args nil)

   ("Boolean. Passed as :purify when the image is saved on Clozure CL and to
excl:generate-application on Allegro CL. Defaults to t."
    purify? t)

   ("Integer. Initial newspace size in bytes passed to excl:generate-application on
Allegro CL. Defaults to 16000000."
    newspace 16000000)

   ("Integer. Initial oldspace size in bytes passed to excl:generate-application on
Allegro CL. Defaults to 5000000."
    oldspace 5000000)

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

   ("Function, T, or NIL. Validator called on `destination-directory` before deletion when `overwrite?` is true (`t` deletes unconditionally).
Defaults to nil (uses a safe non-root/non-home check)."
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

   ("Function Designator, String or NIL. Zero-argument main entry function run at runtime application startup: a symbol, a `(lambda () ...)` expression, or a string such as `\"moon-shot:start-server\"`, read after the application is loaded, for a caller that does not have the application's package (see `load-systems`). `restart-init-function` takes the same. Defaults to `*restart-app-function*`."
    restart-app-function *restart-app-function*)

   ("List of Pathnames. Pre-compiled FASL files for the GDL application in load order, produced via `cl-lite` (`:create-fasl? t`) or ASDF `monolithic-compile-bundle-op`; `application-systems` builds such bundles for you.

```lisp
(asdf:operate 'asdf:monolithic-compile-bundle-op :your-application-system-name)
(asdf:output-file 'asdf:monolithic-compile-bundle-op :your-application-system-name)
```"
    application-fasls nil)

   ("Integer. Reserved heap size in bytes (used on Allegro and as guidance on
other platforms). Defaults to 800000000."
    lisp-heap-size 800000000)

   ("String. Contents written to `gdlinit.cl` inside `destination-directory` when
non-empty. Defaults to empty string."
    gdlinit-content "")

   ("Integer. Default Swank port selected from `:ci-info` branch (`1088` for `:master`/`:main`, `10088` for `:devo`, `10098` otherwise)."
    swank-port (case (getf (the ci-info) :branch)
                 ((:master :main) 1088)
                 (:devo 10088)
                 (otherwise 10098))))

  :computed-slots
  ((platform-info (make-gdl-app-platform-info (the platform)))

   (resolved-strategy
    (%resolve-build-strategy (the platform)
                             (the build-strategy)
                             (the allow-egcl-image-dump?)))

   (normalized-destination-directory
    (%ensure-directory-pathname (the destination-directory)))

   (ci-info (let ((branch (uiop:getenv "CI_COMMIT_BRANCH"))
                  (sha (uiop:getenv "CI_COMMIT_SHA")))
              (list :branch (and branch (make-keyword branch))
                    :sha (and sha (make-keyword sha)))))

   (destination-exe
    (merge-pathnames (format nil "~a~a"
                             (the application-name)
                             (if (eq (uiop:operating-system) :win) ".exe" ""))
                     (the normalized-destination-directory)))

   (parent-directory (merge-pathnames "../" (the normalized-destination-directory)))

   (resolved-child-executable
    (%resolve-child-executable (the platform) (the child-executable)))

   (exe-path (the resolved-child-executable))

   (exe-dir (let ((found (probe-file (the resolved-child-executable))))
              (if found
                  (uiop:pathname-directory-pathname (truename found))
                  (or glisp:*gdl-program-home* (uiop:getcwd)))))

   (discovered-foreign-libraries
    (if (and (the include-native-libraries?)
             (getf (the platform-info) :native-libraries-supported?))
        (discover-runtime-foreign-libraries
         :extra-libraries (the foreign-libraries)
         :include-smlib? t
         :include-manifold? t)
        (when (and (the foreign-libraries)
                   (getf (the platform-info) :native-libraries-supported?))
          (discover-runtime-foreign-libraries
           :extra-libraries (the foreign-libraries)
           :include-smlib? nil
           :include-manifold? nil))))

   (resolved-system-directories
    (mapcar (lambda (directory)
              (let* ((given (%ensure-directory-pathname directory))
                     (home (the application-source-home))
                     (resolved (if (and home (not (uiop:absolute-pathname-p given)))
                                   (merge-pathnames given (%ensure-directory-pathname home))
                                   given)))
                (unless (probe-file resolved)
                  (error "System directory ~a not found~@[ under ~a~]." directory
                         (and (not (uiop:absolute-pathname-p given)) home)))
                resolved))
            (the system-directories)))

   (resolved-static-folder-pairs
    (mapcan (lambda (spec)
              (cond
                ((consp spec)
                 (let ((src (probe-file (car spec)))
                       (target-sub (cdr spec)))
                   (if src
                       (list (cons (%ensure-directory-pathname src) target-sub))
                       (progn
                         (warn "Static folder ~s not found; skipping." (car spec))
                         nil))))
                ((or (pathnamep spec) (stringp spec))
                 (let* ((candidate
                          (or (probe-file spec)
                              (and (the application-source-home)
                                   (probe-file (merge-pathnames
                                                (%ensure-directory-pathname spec)
                                                (%ensure-directory-pathname (the application-source-home)))))))
                        (name (and candidate
                                   (lastcar (pathname-directory (%ensure-directory-pathname candidate))))))
                   (if candidate
                       (list (cons (%ensure-directory-pathname candidate)
                                   (format nil "static/~a/" name)))
                       (progn
                         (warn "Static folder ~s not found; skipping." spec)
                         nil))))
                (t nil)))
            (the static-folders))))

  :functions
  ((copy-with-warning
    (source target &key (overwrite? t) (warn-missing? t))
    (cond
      ((not (and source (probe-file source)))
       (when warn-missing?
         (warn "Could not find ~a.~%Not copying to ~a~%" source target))
       nil)
      (t
       (when (and overwrite? (probe-file target))
         (uiop:delete-directory-tree
          (truename (%ensure-directory-pathname target))
          :validate (lambda (dir)
                      (search (namestring (truename (the normalized-destination-directory)))
                              (namestring dir)))))
       (%copy-directory-tree source target)
       t)))

   (prepare-destination-directory!
    ()
    (let ((dest (the normalized-destination-directory)))
      (cond
        ((and (probe-file dest) (not (the overwrite?)))
         (restart-case
             (error "~&The destination-directory, ~a, exists, and you have not specified `:overwrite? t` in your call to make-gdl-app.~%"
                    dest)
           (do-nothing () (return-from :prepare-destination-directory! nil))
           (delete-anyway ()
             :report "Delete the destination-directory and continue. (CAUTION: use this restart at your own risk.)"
             (uiop:delete-directory-tree (truename dest) :validate t))))
        ((probe-file dest)
         (let ((validator (or (the overwrite-validation-function)
                              #'%safe-overwrite-directory-p)))
           (uiop:delete-directory-tree (truename dest) :validate validator))))
      (ensure-directories-exist dest)
      t))

   (collect-application-fasls!
    ()
    (let* ((system-fasls
             (when (the application-systems)
               (build-asdf-bundle (the application-systems)
                                  :mode (the bundle-systems-mode))))
           (explicit-fasls
             (mapcar (lambda (entry)
                       (unless entry
                         (error "NIL entry in :application-fasls; check that compile-file succeeded before calling make-gdl-app."))
                       (pathname entry))
                     (the application-fasls))))
      (append system-fasls explicit-fasls)))

   (generate-native-build-script
    (fasls)
    (let* ((platform (the platform))
           (dest-exe (the destination-exe))
           (branch (getf (the ci-info) :branch))
           (sha (getf (the ci-info) :sha))
           (app-key (make-keyword (the application-name)))
           (init-form (%serialize-hook-form (the restart-init-function)))
           (app-form (%serialize-hook-form (the restart-app-function)))
           (has-app-fn? (not (null (the restart-app-function))))
           (interactive? (or (the interactive?) (not has-app-fn?)))
           (load-file (merge-pathnames (format nil "gdl-app-build-~a.lisp" (gensym))
                                       (glisp:temporary-folder))))
      (with-open-file (out load-file :direction :output :if-exists :supersede :if-does-not-exist :create)
        (%with-script-syntax
          (format out "(in-package :common-lisp-user)~%")
          (prin1
           `(setf *debugger-hook*
                  (lambda (condition hook)
                    (declare (ignore hook))
                    (format *error-output* "~&make-gdl-app build failed: ~a~%" condition)
                    (finish-output *error-output*)
                    (uiop:quit 1)))
           out)
          (terpri out)
          ;; A child that is itself an image saved with its runtime options
          ;; ignores --dynamic-space-size: stop here, not with an image of
          ;; another size than was asked for.
          (when (and (eq platform :sbcl) (the dynamic-space-megabytes))
            (format out "(when (< (sb-ext:dynamic-space-size) (* ~d 1024 1024))~%  (error \"The build's child Lisp did not take --dynamic-space-size ~d: its heap ceiling is ~~d bytes.\" (sb-ext:dynamic-space-size)))~%"
                    (the dynamic-space-megabytes) (the dynamic-space-megabytes)))
          (when (the pre-load-form)
            (prin1 (the pre-load-form) out)
            (terpri out))
          (when (the load-systems)
            (prin1 (%child-load-systems-form (the load-systems)
                                             (the resolved-system-directories))
                   out)
            (terpri out))
          (when fasls
            (prin1 `(dolist (fasl ',(mapcar #'namestring fasls))
                      (load fasl))
                   out)
            (terpri out))
          (when (the post-load-form)
            (prin1 (the post-load-form) out)
            (terpri out))
          (prin1
           `(progn
              (gendl::deinitialize)
              (glisp:set-default-float-format)
              ,@(when branch
                  `((setf (getf (getf gdl::*ci-info* ,app-key) :branch) ,branch
                          (getf (getf gdl::*ci-info* ,app-key) :sha) ,sha)))
              (setf gdl::*runtime-app-name* ,(the application-name)
                    gdl::*runtime-reopen-native-libraries?* ,(the reopen-native-libraries?)
                    gdl::*runtime-restart-init-function* ,init-form
                    gdl::*runtime-restart-app-function* ,app-form
                    gdl::*runtime-interactive?* ,interactive?)
              ,(when (the restart-init-function)
                 `(setf (symbol-function 'gdl::*restart-init-function*)
                        (lambda () (gdl::%invoke-runtime-hook ,init-form))))
              (ensure-directories-exist ,dest-exe))
           out)
          (terpri out)
          ;; Emit the platform-specific image dump tail as portable source text so
          ;; gdl-app.lisp compiles cleanly on every Lisp without reading foreign
          ;; implementation package prefixes (sb-ext:, ccl:, ext:).
          (ecase platform
            (:sbcl
             ;; Wait briefly for short-lived background threads (such as GWL's 0.5s
             ;; class-redefinition settle thread) to finish before save-lisp-and-die,
             ;; then terminate any lingering workers cleanly. Keep the build error
             ;; trap active until save-hooks fire so any dump failure exits non-zero.
             (format out "(progn~%  (require :sb-posix)~%  (require :sb-bsd-sockets)~%  (require :sb-cltl2)~%  (require :sb-rotate-byte)~%  (dotimes (i 25)~%    (let ((others (remove sb-thread:*current-thread* (sb-thread:list-all-threads))))~%      (unless others (return))~%      (sleep 0.1)))~%  (dolist (th (remove sb-thread:*current-thread* (sb-thread:list-all-threads)))~%    (ignore-errors (sb-thread:terminate-thread th))~%    (ignore-errors (sb-thread:join-thread th :default nil :timeout 1)))~%  (setf sb-ext:*init-hooks* (remove-if (lambda (fn) (let ((n (format nil \"~~a\" fn))) (or (search \"SET-INIT-HOOKS\" n) (search \"%RUNTIME-REPL-INIT-HOOK\" n)))) sb-ext:*init-hooks*))~%  (pushnew (lambda () (setf *debugger-hook* nil) (sb-ext:enable-debugger)) sb-ext:*save-hooks*)~%")
             (if has-app-fn?
                 (format out "  (setf uiop:*image-entry-point* #'gdl::%runtime-app-entry uiop:*lisp-interaction* ~s)~%  (uiop:dump-image ~s :executable t~@[ :compression ~s~]))~%"
                         interactive? (namestring dest-exe) (the compression))
                 (format out "  (pushnew #'gdl::%runtime-repl-init-hook sb-ext:*init-hooks*)~%  (uiop:dump-image ~s :executable nil~@[ :compression ~s~]))~%"
                         (namestring dest-exe) (the compression))))
            (:ccl
             (if has-app-fn?
                 (format out "(progn~%  (setf *debugger-hook* nil uiop:*image-entry-point* #'gdl::%runtime-app-entry uiop:*lisp-interaction* ~s)~%  (uiop:dump-image ~s :executable t :purify ~s))~%"
                         interactive? (namestring dest-exe) (the purify?))
                 (format out "(progn~%  (setf *debugger-hook* nil)~%  (ccl:save-application ~s :prepend-kernel t :purify ~s :application-class '~s))~%"
                         (namestring dest-exe) (the purify?) (the application-class))))
            (:clasp
             (format out "(let ((save-fn (or (and (find-package :ext) (find-symbol \"SAVE-LISP-AND-DIE\" :ext)) (and (find-package :core) (find-symbol \"SAVE-LISP-AND-DIE\" :core)))))~%  (unless (and save-fn (fboundp save-fn)) (error \"This Clasp image does not support save-lisp-and-die; rebuild with :build-strategy :asdf-bundle.\"))~%  (setf *debugger-hook* nil)~%  (funcall save-fn ~s :executable t :toplevel #'gdl::%runtime-app-entry))~%"
                     (namestring dest-exe))))))
      load-file))

   (build-native-image!
    (fasls)
    (let ((platform (the platform)))
      (cond
        ((eq platform :allegro)
         (the (build-allegro-application! fasls)))
        (t
         (let ((load-file (the (generate-native-build-script fasls))))
           (unwind-protect
                (let ((cmd (%child-batch-command platform
                                                 (the resolved-child-executable)
                                                 load-file
                                                 :dynamic-space-megabytes
                                                 (the dynamic-space-megabytes))))
                  (multiple-value-bind (output error-output return-code)
                      (uiop:with-current-directory ((the exe-dir))
                        (uiop:run-program cmd
                                          :ignore-error-status t
                                          :input nil
                                          :output :string
                                          :error-output :string))
                    (unless (zerop return-code)
                      (error "make-gdl-app native build failed on ~a (exit ~d):~%~a~%~a"
                             platform return-code output error-output))))
             (when (probe-file load-file)
               (ignore-errors (delete-file load-file)))))))))

   (build-allegro-application!
    (fasls)
    #+allegro
    (let* ((dest (the normalized-destination-directory))
           (extra-args (the generate-application-args))
           (user-pre (or (getf extra-args :pre-load-form) (the pre-load-form)))
           (user-post (or (getf extra-args :post-load-form) (the post-load-form)))
           (user-init (or (getf extra-args :restart-init-function) (the restart-init-function)))
           (user-app (or (getf extra-args :restart-app-function) (the restart-app-function)))
           (filtered-args (remove-plist-keys extra-args
                                             '(:pre-load-form :post-load-form
                                               :restart-init-function :restart-app-function))))
      (uiop:with-current-directory ((glisp:temporary-folder))
        (apply #'excl:generate-application
               (the application-name)
               dest
               fasls
               :pre-load-form `(progn ,user-pre)
               :post-load-form `(progn
                                  (gendl::deinitialize)
                                  (glisp:set-default-float-format)
                                  ,user-post)
               :restart-init-function
               `(lambda ()
                  (setf gdl::*runtime-app-name* ,(the application-name)
                        gdl::*runtime-reopen-native-libraries?* ,(the reopen-native-libraries?)
                        gdl::*runtime-restart-init-function* ,(%serialize-hook-form user-init)
                        gdl::*runtime-restart-app-function* ,(%serialize-hook-form user-app))
                  (gdl::%runtime-app-entry))
               (%allegro-application-options filtered-args
                                             :lisp-heap-size (the lisp-heap-size)
                                             :newspace (the newspace)
                                             :oldspace (the oldspace)
                                             :purify? (the purify?)))))
    #-allegro
    (declare (ignore fasls))
    #-allegro
    (error "Allegro excl:generate-application builds must run on Allegro CL (use :build-strategy :asdf-bundle to emit portable bundle artifacts from ~a)."
           (current-make-gdl-app-platform)))

   (build-ecl-program!
    (fasls)
    (declare (ignore fasls))
    (unless (the application-systems)
      (error ":ecl-program strategy requires :application-systems to be specified."))
    #+ecl
    (let* ((dest (the normalized-destination-directory))
           (make-build-fn (%symbol-in-package :asdf '#:make-build))
           (app-sys (if (= 1 (length (the application-systems)))
                        (first (the application-systems))
                        (let ((synth (make-keyword (format nil "gdl-app-~a" (the application-name)))))
                          (eval `(asdf:defsystem ,synth :depends-on ,(the application-systems)))
                          synth))))
      (unless (and make-build-fn (fboundp make-build-fn))
        (error "asdf:make-build is unavailable in this ECL image; use :build-strategy :asdf-bundle."))
      (funcall make-build-fn app-sys
               :type :program
               :monolithic t
               :move-here dest
               :epilogue-code `(progn
                                 (setf gdl::*runtime-app-name* ,(the application-name)
                                       gdl::*runtime-reopen-native-libraries?* ,(the reopen-native-libraries?)
                                       gdl::*runtime-restart-init-function* ,(%serialize-hook-form (the restart-init-function))
                                       gdl::*runtime-restart-app-function* ,(%serialize-hook-form (the restart-app-function)))
                                 (gdl::%runtime-app-entry)
                                 (ext:quit 0))))
    #-ecl
    (error ":ecl-program strategy must run on ECL (use :build-strategy :asdf-bundle to emit portable bundle artifacts from ~a)."
           (current-make-gdl-app-platform)))

   (build-asdf-bundle-app!
    (fasls)
    (let* ((dest (the normalized-destination-directory))
           (bundles-dir (merge-pathnames "bundles/" dest))
           (staged-names nil))
      (ensure-directories-exist bundles-dir)
      (dolist (fasl fasls)
        (let ((found (probe-file fasl)))
          (unless found
            (error "Application FASL or bundle not found: ~a" fasl))
          (let* ((fname (file-namestring found))
                 (target (merge-pathnames fname bundles-dir)))
            (uiop:copy-file found target)
            (push fname staged-names))))
      (setf staged-names (nreverse staged-names))
      (with-open-file (out (merge-pathnames "manifest.sexp" bundles-dir)
                           :direction :output :if-exists :supersede :if-does-not-exist :create)
        (let ((*print-pretty* t)
              (*print-length* nil)
              (*print-level* nil)
              (*print-circle* nil)
              (*print-escape* t)
              (*print-readably* nil))
          (prin1 staged-names out)
          (terpri out)))
      (%write-bundle-boot-script dest
                                 :application-name (the application-name)
                                 :platform (the platform)
                                 :bundle-filenames staged-names
                                 :pre-load-form (the pre-load-form)
                                 :post-load-form (the post-load-form)
                                 :restart-init-function (the restart-init-function)
                                 :restart-app-function (the restart-app-function)
                                 :reopen-native-libraries? (the reopen-native-libraries?)
                                 :ci-info (the ci-info))
      staged-names))

   (populate-static-folders
    ()
    (let ((dest (the normalized-destination-directory)))
      (ensure-directories-exist dest)

      (when (and (the gdlinit-content) (plusp (length (the gdlinit-content))))
        (with-open-file (out (merge-pathnames "gdlinit.cl" dest)
                             :direction :output :if-exists :supersede :if-does-not-exist :create)
          (write-string (the gdlinit-content) out)))

      ;; Stage GWL static assets (and optional browser apps only when present),
      ;; each only when support-folders names it.
      (when (member (the build-level) '(:pro :runtime :gwl-graphics :gwl))
        (when (member :static (the support-folders))
          (let ((gwl-static
                  (or (and glisp:*gdl-home*
                           (probe-file (merge-pathnames "static/" glisp:*gdl-home*)))
                      (and glisp:*gendl-source-home*
                           (probe-file (merge-pathnames "gwl/static/" glisp:*gendl-source-home*)))
                      (ignore-errors
                       (and (find-package :asdf)
                            (probe-file (merge-pathnames "static/" (glisp:system-home :gwl))))))))
            (the (copy-with-warning gwl-static
                                    (merge-pathnames "static/" dest)
                                    :warn-missing? nil))))
        (dolist (entry '((:sluice :sluice-static) (:geysr :geysr-static)))
          (let* ((app (first entry))
                 (folder (format nil "~(~a~)-static/" app))
                 (src (and (member (second entry) (the support-folders))
                           (or (ignore-errors
                                (and (find-package :asdf)
                                     (probe-file (merge-pathnames "static/" (glisp:system-home app)))))
                               (and glisp:*gdl-home*
                                    (probe-file (merge-pathnames folder glisp:*gdl-home*)))))))
            (when src
              (the (copy-with-warning src
                                      (merge-pathnames folder dest)
                                      :warn-missing? nil))))))

      ;; Stage user-supplied :static-folders.
      (dolist (pair (the resolved-static-folder-pairs))
        (the (copy-with-warning (car pair)
                                (merge-pathnames (cdr pair) dest)
                                :warn-missing? t)))

      ;; Stage optional PDF / TLS / typesetting support assets when present.
      (when (member (the build-level) '(:pro :runtime :gwl-graphics :gwl :geom-base))
        (dolist (spec '(("test-certs/" :zacl :test-certs)
                        ("afm/" :cl-pdf :afm)
                        ("hyphen-patterns/" :cl-typesetting :hyphen-patterns)))
          (let* ((folder (first spec))
                 (sys (second spec))
                 (src (and (member (third spec) (the support-folders))
                           (or (and glisp:*gdl-home*
                                    (probe-file (merge-pathnames folder glisp:*gdl-home*)))
                               (ignore-errors
                                (and (find-package :asdf)
                                     (probe-file (merge-pathnames folder (glisp:system-home sys)))))))))
            (when src
              (the (copy-with-warning src
                                      (merge-pathnames folder dest)
                                      :warn-missing? nil))))))

      ;; Stage Lisp runtime support files for native-image builds.
      (when (eq (the resolved-strategy) :native-image)
        (case (the platform)
          (:sbcl
           (let ((sbcl-dir (probe-file (merge-pathnames "sbcl/" (the exe-dir)))))
             (when sbcl-dir
               (the (copy-with-warning sbcl-dir
                                       (merge-pathnames "sbcl/" dest)
                                       :warn-missing? nil)))))
          (:ccl
           (dolist (dir '("library/" "x86-headers64/" "arm64-headers/" "win64-headers/" "tools/"))
             (let ((source (probe-file (merge-pathnames dir (the exe-dir)))))
               (when source
                 (the (copy-with-warning source
                                         (merge-pathnames dir dest)
                                         :warn-missing? nil))))))))))

   ("Build the standalone Gendl runtime distribution in destination-directory."
    make!
    ()
    (when (the pre-make-function) (funcall (the pre-make-function)))

    ;; Loading systems from source needs a child Lisp that compiles and
    ;; then saves itself: refuse before anything is deleted or built.
    (when (and (the load-systems)
               (not (and (eq (the resolved-strategy) :native-image)
                         (member (the platform) '(:sbcl :ccl :clasp)))))
      (error ":load-systems is for the :native-image strategy on SBCL, CCL and Clasp; this build is ~s on ~s. Use :application-systems or :application-fasls."
             (the resolved-strategy) (the platform)))

    ;; Inputs that can be wrong are checked before the destination is
    ;; touched: with :overwrite? t it is deleted next.
    (the resolved-system-directories)
    (let ((megabytes (the dynamic-space-megabytes)))
      (unless (or (null megabytes) (and (integerp megabytes) (plusp megabytes)))
        (error ":dynamic-space-megabytes is ~s; it must be a positive integer of megabytes, or nil."
               megabytes)))

    (unless (the prepare-destination-directory!)
      (return-from :make! nil))

    (let* ((platform (the platform))
           (strategy (the resolved-strategy))
           (dest (the normalized-destination-directory))
           (fasls (the collect-application-fasls!))
           (staged-bundles nil)
           (staged-libs nil)
           (launcher nil))
      (ecase strategy
        (:native-image
         (the (build-native-image! fasls)))
        (:ecl-program
         (the (build-ecl-program! fasls)))
        (:asdf-bundle
         (setf staged-bundles (the (build-asdf-bundle-app! fasls)))))

      (the populate-static-folders)

      (setf staged-libs
            (stage-runtime-foreign-libraries dest (the discovered-foreign-libraries)))

      (when (the generate-launcher?)
        (setf launcher
              (%write-launcher-script dest (the application-name) platform strategy)))

      (%write-app-manifest
       dest
       (list :application-name (the application-name)
             :platform platform
             :strategy strategy
             :host-implementation (lisp-implementation-type)
             :host-version (lisp-implementation-version)
             :os (uiop:operating-system)
             :architecture (uiop:architecture)
             :gendl-version *gendl-version*
             :ci-info (the ci-info)
             :load-systems (mapcar (lambda (system) (string-downcase (string system)))
                                   (the load-systems))
             :dynamic-space-megabytes (and (eq platform :sbcl)
                                           (the dynamic-space-megabytes))
             :executable (when (member strategy '(:native-image :ecl-program))
                           (file-namestring (the destination-exe)))
             :launcher (when launcher (file-namestring launcher))
             :bundles staged-bundles
             :native-libraries staged-libs))

      (when (the post-make-function) (funcall (the post-make-function)))

      (when (the generate-scripts?) (the generate-scripts!))

      dest))))


(defun make-gdl-app (&rest args)
  "Pathname. Build a standalone Gendl runtime application by instantiating `gdl-app` with ARGS and sending `(the make!)`, returning the destination directory pathname. See `gdl-app` for all supported keyword arguments."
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
                swank-io-package::swank-macrostep
                swank-io-package::swank-fuzzy
                swank-io-package::swank-fancy-inspector
                swank-io-package::swank-c-p-c
                swank-io-package::swank-arglists
                swank-io-package::swank-repl)"))

    (setf (symbol-value (read-from-string "swank-loader::*fasl-directory*")) nil
          (symbol-value (read-from-string "swank-loader::*source-directory*")) nil
          (symbol-value (read-from-string "swank::*load-path*")) nil)))
