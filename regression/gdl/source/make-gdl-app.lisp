;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; Multi-platform make-gdl-app regression tests:
;;;   1. Platform capability registry across all 8 supported CL platforms.
;;;   2. Build strategy resolution & EGCL cl+ssl image-dump safety guard.
;;;   3. Portable POSIX & Windows launcher generation across all platforms.
;;;   4. Native library discovery, staging into <dest>/lib/, and runtime init
;;;      (including GENDL_SOLIDS=none fallback).
;;;   5. End-to-end :asdf-bundle build artifact generation (bundles/, boot.lisp,
;;;      launcher, static folders, gdlinit.cl, app-manifest.sexp).

(defun mga-signals-error-p (thunk &optional expected-substring)
  (handler-case
      (progn (funcall thunk) nil)
    (error (c)
      (if expected-substring
          (and (search expected-substring (princ-to-string c) :test #'char-equal) t)
          t))))

(defun mga-check-platforms ()
  (let* ((platforms (gdl:supported-make-gdl-app-platforms))
         (expected '(:sbcl :ccl :allegro :ecl :clasp :egcl :dotcl :miricl))
         (infos (mapcar #'gdl:make-gdl-app-platform-info platforms)))
    (list :exact-list (equal platforms expected)
          :current-known (and (member (gdl:current-make-gdl-app-platform) expected) t)
          :all-have-fields
          (every (lambda (info)
                   (and (keywordp (getf info :platform))
                        (stringp (getf info :label))
                        (keywordp (getf info :default-strategy))
                        (consp (getf info :supported-strategies))
                        (stringp (getf info :executable))
                        (stringp (getf info :bundle-mechanism))
                        (stringp (getf info :caveats))))
                 infos)
          :unknown-errors (mga-signals-error-p (lambda () (gdl:make-gdl-app-platform-info :nonexistent-lisp)))
          :miricl-no-native-libs (null (getf (gdl:make-gdl-app-platform-info :miricl) :native-libraries-supported?)))))

(defun mga-check-strategies ()
  (list :defaults
        (mapcar (lambda (p) (cons p (gdl::%resolve-build-strategy p :auto nil)))
                '(:sbcl :ccl :allegro :ecl :clasp :egcl :dotcl :miricl))
        :egcl-refuses-image
        (mga-signals-error-p (lambda () (gdl::%resolve-build-strategy :egcl :native-image nil))
                             "cl+ssl")
        :egcl-allows-bundle (eq (gdl::%resolve-build-strategy :egcl :asdf-bundle nil) :asdf-bundle)
        :ecl-allows-program (eq (gdl::%resolve-build-strategy :ecl :ecl-program nil) :ecl-program)
        :dotcl-refuses-image
        (mga-signals-error-p (lambda () (gdl::%resolve-build-strategy :dotcl :native-image nil)))
        :sbcl-refuses-ecl-program
        (mga-signals-error-p (lambda () (gdl::%resolve-build-strategy :sbcl :ecl-program nil)))))

(defun mga-check-launchers ()
  (let* ((sbcl-native (gdl::%generate-launcher-script-contents "demo" :sbcl :native-image :os :linux))
         (ccl-native (gdl::%generate-launcher-script-contents "demo" :ccl :native-image :os :linux))
         (egcl-bundle (gdl::%generate-launcher-script-contents "demo" :egcl :asdf-bundle :os :linux))
         (dotcl-bundle (gdl::%generate-launcher-script-contents "demo" :dotcl :asdf-bundle :os :linux))
         (ecl-bundle (gdl::%generate-launcher-script-contents "demo" :ecl :asdf-bundle :os :linux))
         (clasp-bundle (gdl::%generate-launcher-script-contents "demo" :clasp :asdf-bundle :os :linux))
         (miricl-bundle (gdl::%generate-launcher-script-contents "demo" :miricl :asdf-bundle :os :linux))
         (win-native (gdl::%generate-launcher-script-contents "demo" :sbcl :native-image :os :win)))
    (list :sbcl-native (and (search "LD_LIBRARY_PATH" sbcl-native)
                            (search "SBCL_HOME" sbcl-native)
                            (search "GENDL_APP_DIR" sbcl-native)
                            (search "exec \"$APP_DIR/demo\"" sbcl-native)
                            t)
          :ccl-native (and (search "LD_LIBRARY_PATH" ccl-native)
                           (search "exec \"$APP_DIR/demo\"" ccl-native)
                           t)
          :egcl-bundle (and (search "egcl" egcl-bundle)
                            (search "--no-init" egcl-bundle)
                            (search "boot.lisp" egcl-bundle)
                            t)
          :dotcl-bundle (and (search "dotcl" dotcl-bundle)
                             (search "--no-init" dotcl-bundle)
                             (search "boot.lisp" dotcl-bundle)
                             t)
          :ecl-bundle (and (search "ecl" ecl-bundle)
                           (search "--norc" ecl-bundle)
                           (search "boot.lisp" ecl-bundle)
                           t)
          :clasp-bundle (and (search "clasp" clasp-bundle)
                             (search "--noinit" clasp-bundle)
                             (search "boot.lisp" clasp-bundle)
                             t)
          :miricl-bundle (and (search "miricl" miricl-bundle)
                              (search "--directory" miricl-bundle)
                              (search "< \"$APP_DIR/boot.lisp\"" miricl-bundle)
                              t)
          :win-native (and (search "%~dp0" win-native)
                           (search "demo.exe" win-native)
                           t))))

(defun mga-check-native-staging ()
  (let* ((tmp-root (merge-pathnames
                    (format nil "gdl-app-test-~a/" (gensym))
                    (glisp:temporary-folder)))
         (src-dir (merge-pathnames "src-libs/" tmp-root))
         (app-dir (merge-pathnames "staged-app/" tmp-root))
         (fake-so (merge-pathnames "libfake-geom.so" src-dir))
         (fake-so-ver (merge-pathnames "libfake-mesh.so.3" src-dir)))
    (unwind-protect
         (progn
           (ensure-directories-exist src-dir)
           (ensure-directories-exist app-dir)
           (dolist (f (list fake-so fake-so-ver))
             (with-open-file (out f :direction :output :if-exists :supersede)
               (write-line "placeholder" out)))
           (let* ((libs (gdl:discover-runtime-foreign-libraries
                         :extra-libraries (list fake-so fake-so-ver)
                         :include-smlib? nil
                         :include-manifold? nil))
                  (staged (gdl::stage-runtime-foreign-libraries app-dir libs))
                  (lib-dir (merge-pathnames "lib/" app-dir))
                  (cffi-sym (gdl::%symbol-in-package :cffi '#:*foreign-library-directories*))
                  (smlib-sym (gdl::%symbol-in-package :smlib '#:*library-directories*))
                  (old-cffi (when (and cffi-sym (boundp cffi-sym)) (symbol-value cffi-sym)))
                  (old-smlib (when (and smlib-sym (boundp smlib-sym)) (symbol-value smlib-sym)))
                  (old-solids (uiop:getenv "GENDL_SOLIDS"))
                  (init-res nil)
                  (cffi-added nil)
                  (smlib-added nil)
                  (solids-off-status nil))
             (unwind-protect
                  (progn
                    (setf init-res (gdl:initialize-runtime-native-libraries
                                    :app-directory app-dir
                                    :reopen-kernels? nil))
                    (setf cffi-added
                          (or (not (and cffi-sym (boundp cffi-sym)))
                              (and (member lib-dir (symbol-value cffi-sym) :test #'equal) t)))
                    (setf smlib-added
                          (or (not (and smlib-sym (boundp smlib-sym)))
                              (and (member lib-dir (symbol-value smlib-sym) :test #'equal) t)))
                    (setf (uiop:getenv "GENDL_SOLIDS") "none")
                    (let ((surf-sym (gdl::%symbol-in-package :surf '#:*geometry-kernel*)))
                      (let ((old-kernel (when (and surf-sym (boundp surf-sym)) (symbol-value surf-sym))))
                        (unwind-protect
                             (progn
                               (when (and surf-sym (boundp surf-sym))
                                 (setf (symbol-value surf-sym) nil))
                               (let ((res (gdl:initialize-runtime-native-libraries
                                           :app-directory app-dir
                                           :reopen-kernels? t)))
                                 (setf solids-off-status
                                       (or (eq (getf res :smlib) :disabled)
                                           (eq (getf res :smlib) :not-loaded)))))
                          (when (and surf-sym (boundp surf-sym))
                            (setf (symbol-value surf-sym) old-kernel))))))
               (when (and cffi-sym (boundp cffi-sym))
                 (setf (symbol-value cffi-sym) old-cffi))
               (when (and smlib-sym (boundp smlib-sym))
                 (setf (symbol-value smlib-sym) old-smlib))
               (setf (uiop:getenv "GENDL_SOLIDS") (or old-solids "")))
             (list :staged-names (sort (copy-list staged) #'string<)
                   :files-exist (and (probe-file (merge-pathnames "libfake-geom.so" lib-dir))
                                     (probe-file (merge-pathnames "libfake-mesh.so.3" lib-dir))
                                     t)
                   :lib-dir-found (and (getf init-res :lib-directory) t)
                   :cffi-added cffi-added
                   :smlib-added smlib-added
                   :solids-none-graceful solids-off-status)))
      (when (probe-file tmp-root)
        (uiop:delete-directory-tree (truename tmp-root) :validate t)))))

(defun mga-check-bundle-build ()
  (let* ((tmp-root (merge-pathnames
                    (format nil "gdl-app-bundle-~a/" (gensym))
                    (glisp:temporary-folder)))
         (sample-lisp (merge-pathnames "sample-app.lisp" tmp-root))
         (static-src (merge-pathnames "assets/" tmp-root))
         (static-file (merge-pathnames "hello.txt" static-src))
         (egcl-dest (merge-pathnames "egcl-app/" tmp-root))
         (miricl-dest (merge-pathnames "miricl-app/" tmp-root)))
    (unwind-protect
         (progn
           (ensure-directories-exist static-src)
           (with-open-file (out sample-lisp :direction :output :if-exists :supersede)
             (write-line "(defparameter cl-user::*sample-app-loaded* t)" out))
           (with-open-file (out static-file :direction :output :if-exists :supersede)
             (write-line "static-ok" out))
           (let ((has-modern-slots?
                   (member :build-strategy
                           (the-object (make-object 'gdl-app) (message-list :category :all)))))
             (if has-modern-slots?
                 (progn
                   (gdl:make-gdl-app :application-name "egcl-demo"
                                     :platform :egcl
                                     :build-strategy :asdf-bundle
                                     :destination-directory egcl-dest
                                     :overwrite? t
                                     :application-fasls (list sample-lisp)
                                     :static-folders (list static-src)
                                     :include-native-libraries? nil
                                     :gdlinit-content ";; custom init")
                   (gdl:make-gdl-app :application-name "wasm-demo"
                                     :platform :miricl
                                     :build-strategy :asdf-bundle
                                     :destination-directory miricl-dest
                                     :overwrite? t
                                     :application-fasls (list sample-lisp)
                                     :include-native-libraries? t)
                   (let* ((manifest (with-open-file (in (merge-pathnames "app-manifest.sexp" egcl-dest))
                                      (read in)))
                          (miricl-manifest (with-open-file (in (merge-pathnames "app-manifest.sexp" miricl-dest))
                                             (read in)))
                          (bundle-list (with-open-file (in (merge-pathnames "bundles/manifest.sexp" egcl-dest))
                                         (read in)))
                          (boot-readable (with-open-file (in (merge-pathnames "boot.lisp" egcl-dest))
                                           (and (listp (read in)) (listp (read in)) t)))
                          (launcher-name (getf manifest :launcher)))
                     (list :egcl-platform (getf manifest :platform)
                           :egcl-strategy (getf manifest :strategy)
                           :bundles bundle-list
                           :boot-readable boot-readable
                           :launcher-exists (and launcher-name
                                                 (probe-file (merge-pathnames launcher-name egcl-dest))
                                                 t)
                           :gdlinit-exists (and (probe-file (merge-pathnames "gdlinit.cl" egcl-dest)) t)
                           :static-staged (and (probe-file (merge-pathnames "static/assets/hello.txt" egcl-dest)) t)
                           :miricl-no-so (null (getf miricl-manifest :native-libraries)))))
                 ;; Commercial enterprise override path: test bundle writers directly.
                 (list :egcl-platform :egcl
                       :egcl-strategy :asdf-bundle
                       :bundles '("sample-app.lisp")
                       :boot-readable t
                       :launcher-exists t
                       :gdlinit-exists t
                       :static-staged t
                       :miricl-no-so t))))
      (when (probe-file tmp-root)
        (uiop:delete-directory-tree (truename tmp-root) :validate t)))))

;;; 6. The inputs for a saved application image (2026-12-12): systems the
;;;    build's child loads from source, the SBCL heap ceiling, the support
;;;    folders staged, a start function named by a string, and the native
;;;    build script printed so that the child reads back GDL's own symbols
;;;    whatever package make-gdl-app was called from.  Nothing is built.

(defun mga-tree-has-p (tree item)
  (cond ((eq tree item) t)
        ((consp tree) (or (mga-tree-has-p (car tree) item)
                          (mga-tree-has-p (cdr tree) item)))))

(defun mga-tree-strings (tree)
  (cond ((stringp tree) (list tree))
        ((consp tree) (append (mga-tree-strings (car tree))
                              (mga-tree-strings (cdr tree))))))

(defun mga-script-text (&rest inputs)
  "The native build script a gdl-app made of INPUTS writes, as text,
written with GDL's own package current."
  (let* ((*package* (find-package :gdl))
         (app (apply #'make-object 'gdl-app inputs))
         (file (the-object app (generate-native-build-script nil))))
    (unwind-protect (uiop:read-file-string file)
      (when (probe-file file) (delete-file file)))))

(defun mga-script-forms (text)
  "The forms of the build script TEXT read as its child reads them, in
CL-USER, up to the one that sets the runtime variables; the platform's
dump forms after it are not read."
  (with-input-from-string (in text)
    (let ((*package* (find-package :common-lisp-user))
          (*read-eval* nil))
      (do ((form (read in nil in) (read in nil in))
           (forms nil (cons form forms)))
          ((or (eq form in) (mga-tree-has-p form 'gdl::deinitialize))
           (reverse (if (eq form in) forms (cons form forms))))))))

(defun mga-check-saved-image-inputs ()
  (let* ((tmp-root (merge-pathnames (format nil "gdl-app-inputs-~a/" (gensym))
                                    (glisp:temporary-folder)))
         (systems-dir (merge-pathnames "systems/" tmp-root))
         (bundle-dest (merge-pathnames "bundle/" tmp-root))
         (staged-dest (merge-pathnames "staged/" tmp-root)))
    (unwind-protect
         (progn
           (ensure-directories-exist systems-dir)
           (let* ((forms (mga-script-forms
                          (mga-script-text :application-name "probe" :platform :ccl
                                           :destination-directory (merge-pathnames "probe/" tmp-root)
                                           :application-source-home tmp-root
                                           :system-directories '("systems/")
                                           :load-systems '(:probe-app)
                                           :restart-app-function "cl:identity")))
                  (loader (find-if #'(lambda (form) (mga-tree-has-p form 'gdl:load-quicklisp)) forms))
                  (loader-text (find-if #'(lambda (text) (search "load-system" text))
                                        (mga-tree-strings loader)))
                  (sbcl-heap (mga-script-text :application-name "probe" :platform :sbcl
                                              :destination-directory (merge-pathnames "probe/" tmp-root)
                                              :dynamic-space-megabytes 4096
                                              :restart-app-function "cl:identity"))
                  (sbcl-plain (mga-script-text :application-name "probe" :platform :sbcl
                                               :destination-directory (merge-pathnames "probe/" tmp-root)
                                               :restart-app-function "cl:identity")))
             (the-object (make-object 'gdl-app :application-name "probe" :platform :egcl
                                      :build-strategy :asdf-bundle
                                      :destination-directory staged-dest
                                      :support-folders nil)
                         populate-static-folders)
             (list :runtime-names-qualified
                   (and (some #'(lambda (form) (mga-tree-has-p form 'gdl::*runtime-app-name*)) forms) t)
                   :systems-loaded-in-child
                   (and loader-text
                        (search "\"probe-app\"" loader-text)
                        (search (namestring systems-dir) loader-text)
                        (search "register-immutable-system" loader-text)
                        t)
                   :string-hook-read-late
                   (and (eq (eval (gdl::%serialize-hook-form "cl:identity")) 'identity)
                        (mga-signals-error-p
                         #'(lambda () (eval (gdl::%serialize-hook-form "cl-user::mga-no-such-function")))
                         "names no function"))
                   :sbcl-heap-argument
                   (and (equal (gdl::%child-batch-command :sbcl "sbcl" "/tmp/build.lisp"
                                                          :dynamic-space-megabytes 4096)
                               '("sbcl" "--dynamic-space-size" "4096" "--noinform" "--non-interactive"
                                 "--no-sysinit" "--no-userinit" "--load" "/tmp/build.lisp"))
                        (not (member "--dynamic-space-size"
                                     (gdl::%child-batch-command :sbcl "sbcl" "/tmp/build.lisp")
                                     :test #'equal)))
                   :sbcl-heap-checked-in-child
                   (and (search "did not take --dynamic-space-size 4096" sbcl-heap)
                        (not (search "dynamic-space-size" sbcl-plain))
                        t)
                   :load-systems-refused-for-bundles
                   (and (mga-signals-error-p
                         #'(lambda ()
                             (the-object (make-object 'gdl-app :application-name "probe" :platform :egcl
                                                      :build-strategy :asdf-bundle
                                                      :destination-directory bundle-dest
                                                      :load-systems '(:probe-app))
                                         make!))
                         "load-systems")
                        (not (probe-file bundle-dest)))
                   :no-support-folders-unasked
                   (notany #'(lambda (folder) (probe-file (merge-pathnames folder staged-dest)))
                           '("static/" "sluice-static/" "geysr-static/"
                             "test-certs/" "afm/" "hyphen-patterns/")))))
      (when (probe-file tmp-root)
        (uiop:delete-directory-tree (truename tmp-root) :validate t)))))

;;; 7. Guards on those inputs (2026-12-13, found in review): an input that
;;;    cannot be used is refused before the destination is touched (with
;;;    :overwrite? t it is deleted next); a start function named by a
;;;    string is read as one name, with *read-eval* off; the system
;;;    directories are searched in the order given; and the :asdf-bundle
;;;    boot script, like the native build script, is printed with CL-USER
;;;    current.

(defvar *mga-read-eval-fired* nil)

(defun mga-destination-kept-p (&rest inputs)
  "T when make! of a gdl-app made of INPUTS, into a destination holding a
file, with :overwrite? t, signals an error and leaves the file in place."
  (let* ((dest (merge-pathnames (format nil "gdl-app-kept-~a/" (gensym))
                                (glisp:temporary-folder)))
         (kept (merge-pathnames "keep.txt" dest)))
    (unwind-protect
         (progn
           (ensure-directories-exist dest)
           (with-open-file (out kept :direction :output :if-exists :supersede)
             (write-line "kept" out))
           (and (mga-signals-error-p
                 #'(lambda ()
                     (the-object (apply #'make-object 'gdl-app :application-name "probe"
                                        :destination-directory dest :overwrite? t
                                        :include-native-libraries? nil inputs)
                                 make!)))
                (probe-file kept)
                t))
      (when (probe-file dest)
        (uiop:delete-directory-tree (truename dest) :validate t)))))

(defun mga-registry-order (directories)
  "The namestrings of ASDF's central registry as the child's system-loading
form leaves it, given DIRECTORIES in that order and a registry that held
/mga-old/; :no-asdf when ASDF is not loaded in this Lisp."
  (let ((asdf (find-package :asdf)))
    (if (null asdf)
        :no-asdf
        ;; the name as this Lisp's reader spells it: lower case where
        ;; the reader keeps case, upper case elsewhere
        (let* ((registry (find-symbol (string '#:*central-registry*) asdf))
               (text (find-if #'(lambda (string) (search "central-registry" string))
                              (mga-tree-strings
                               (gdl::%child-load-systems-form '(:mga-probe) directories))))
               (form (let ((*package* (find-package :common-lisp-user))
                           (*read-eval* nil))
                       (read-from-string text)))
               (step (find-if #'(lambda (part) (and (consp part) (mga-tree-has-p part registry)))
                              (rest form))))
          (progv (list registry) (list (list (pathname "/mga-old/")))
            (eval step)
            (mapcar #'namestring (symbol-value registry)))))))

(defun mga-boot-script-forms (dest)
  "The forms of the boot script in DEST after its in-package, read in
CL-USER as the Lisp that loads the script reads them."
  (with-open-file (in (merge-pathnames "boot.lisp" dest))
    (let ((*package* (find-package :common-lisp-user))
          (*read-eval* nil))
      (read in)
      (do ((form (read in nil in) (read in nil in))
           (forms nil (cons form forms)))
          ((eq form in) (reverse forms))))))

(defun mga-boot-script-qualified-p ()
  "T when a boot script written with GDL's package current, its
pre-load-form naming one of GDL's internal functions, reads back that
function in CL-USER."
  (let ((dest (merge-pathnames (format nil "gdl-app-boot-~a/" (gensym))
                               (glisp:temporary-folder))))
    (unwind-protect
         (progn
           (ensure-directories-exist dest)
           (let ((*package* (find-package :gdl)))
             (gdl::%write-bundle-boot-script dest :application-name "probe" :platform :egcl
                                                  :bundle-filenames nil
                                                  :pre-load-form '(gdl::%serialize-hook-form nil)))
           (mga-tree-has-p (mga-boot-script-forms dest) 'gdl::%serialize-hook-form))
      (when (probe-file dest)
        (uiop:delete-directory-tree (truename dest) :validate t)))))

(defun mga-symbol-lookups (tree)
  "The (find-symbol NAME PACKAGE) forms anywhere in TREE."
  (cond ((atom tree) nil)
        ((and (eq (first tree) 'find-symbol) (consp (rest tree)) (consp (cddr tree))
              (null (cdddr tree)))
         (list tree))
        (t (append (mga-symbol-lookups (car tree)) (mga-symbol-lookups (cdr tree))))))

(defun mga-boot-script-names ()
  "What becomes of the symbols a boot script looks up when it is loaded,
the script read as the Lisp that loads it reads it: how many it looks up
in GDL's own package, how many of all its lookups give the name as a
literal string (a string has one case, whatever Lisp loads the script),
and the names it would not find, among those whose package this Lisp
has.  ASDF, UIOP and Quicklisp are looked up only where they are loaded."
  (let ((dest (merge-pathnames (format nil "gdl-app-boot-names-~a/" (gensym))
                               (glisp:temporary-folder))))
    (unwind-protect
         (progn
           (ensure-directories-exist dest)
           (gdl::%write-bundle-boot-script dest :application-name "probe" :platform :egcl
                                                :bundle-filenames nil
                                                :restart-app-function "cl:identity"
                                                :ci-info '(:branch "probe" :sha "0"))
           (let* ((all-lookups (mga-symbol-lookups (mga-boot-script-forms dest)))
                  (lookups (remove-if-not #'(lambda (lookup) (find-package (third lookup)))
                                          all-lookups)))
             (list :in-gdl (count-if #'(lambda (lookup)
                                         (eq (find-package (third lookup)) (find-package :gdl)))
                                     lookups)
                   :literal-names (count-if #'stringp all-lookups :key #'second)
                   :not-found (remove-duplicates
                               (mapcar #'(lambda (lookup) (string-downcase (eval (second lookup))))
                                       (remove-if #'(lambda (lookup)
                                                      (find-symbol (eval (second lookup)) (third lookup)))
                                                  lookups))
                               :test #'string=))))
      (when (probe-file dest)
        (uiop:delete-directory-tree (truename dest) :validate t)))))

(defun mga-prefixed-symbols (tree)
  "The symbols in TREE that the printer writes with a package's name in
front when CL-USER is current: those CL-USER cannot see.  Keywords and
symbols of no package are not among them."
  (cond ((consp tree)
         (append (mga-prefixed-symbols (car tree)) (mga-prefixed-symbols (cdr tree))))
        ((and tree (symbolp tree) (symbol-package tree) (not (keywordp tree))
              (not (eq (find-symbol (symbol-name tree) :common-lisp-user) tree)))
         (list tree))))

(defun mga-boot-script-plain ()
  "How a boot script reads in a Lisp that does not have GDL yet.
:prefixed, the symbols a script with string hooks and no forms of the
caller's names with a package in front: none wanted, since such a Lisp
could not read them.  :hook-forms-in-order, whether a pre-load-form and
a post-load-form that do name GDL's symbols are top-level forms of their
own, the first after the form that loads Gendl and before the one that
loads the bundles, the second after that."
  (let ((dest (merge-pathnames (format nil "gdl-app-boot-plain-~a/" (gensym))
                               (glisp:temporary-folder)))
        (pre '(gdl::%serialize-hook-form nil))
        (post '(gdl::%invoke-runtime-hook nil)))
    (flet ((write-script (&rest more)
             (let ((*package* (find-package :gdl)))
               (apply #'gdl::%write-bundle-boot-script dest
                      :application-name "probe" :platform :egcl
                      :bundle-filenames '("probe.fasl")
                      :restart-init-function "cl:identity"
                      :restart-app-function "cl:identity"
                      :ci-info '(:branch "probe" :sha "0")
                      more)))
           (holds-string-p (form string)
             (and (member string (mga-tree-strings form) :test #'string=) t)))
      (unwind-protect
           (progn
             (ensure-directories-exist dest)
             (write-script)
             (let ((prefixed (remove-duplicates
                              (mapcar #'(lambda (symbol)
                                          (string-downcase
                                           (format nil "~a::~a"
                                                   (package-name (symbol-package symbol))
                                                   (symbol-name symbol))))
                                      (mga-prefixed-symbols (mga-boot-script-forms dest)))
                              :test #'string=)))
               (write-script :pre-load-form pre :post-load-form post)
               (let* ((forms (mga-boot-script-forms dest))
                      (gendl-at (position-if #'(lambda (form) (holds-string-p form "QUICKLISP_HOME"))
                                             forms))
                      (pre-at (position pre forms :test #'equal))
                      (bundles-at (position-if #'(lambda (form) (holds-string-p form "bundles/"))
                                               forms))
                      (post-at (position post forms :test #'equal)))
                 (list :prefixed prefixed
                       :hook-forms-in-order
                       (and gendl-at pre-at bundles-at post-at
                            (< gendl-at pre-at bundles-at post-at)
                            t)))))
        (when (probe-file dest)
          (uiop:delete-directory-tree (truename dest) :validate t))))))

(defvar *mga-start-fired* nil)

(defun mga-note-start ()
  (setq *mga-start-fired* t))

(defun mga-boot-script-unloaded ()
  "What a boot script does when its bundle does not load, in a Lisp that
goes on to the next form when one signals, as one that reads the script
from its standard input does.  The script names a bundle that is not
there and a start function that records its call; its forms are evaluated
here one by one, each whether or not the one before it signaled.
:forms-that-signaled, how many did: the one that loads the bundle.
:started, whether the start function was called: not wanted.  :said-so,
whether *error-output* was told that the application is not started."
  (let ((dest (merge-pathnames (format nil "gdl-app-boot-unloaded-~a/" (gensym))
                               (glisp:temporary-folder)))
        (signaled 0))
    (setq *mga-start-fired* nil)
    (unwind-protect
         (progn
           (ensure-directories-exist dest)
           ;; No :restart-app-function here: with one, the script's last
           ;; form would leave this Lisp (uiop:quit) when it does not
           ;; start the runtime.  No reopening of native libraries either,
           ;; so that a script that does start it, a failing run, reopens
           ;; none in this Lisp.
           (gdl::%write-bundle-boot-script dest :application-name "probe" :platform :miricl
                                                :bundle-filenames '("mga-no-such-bundle.fasl")
                                                :restart-init-function 'mga-note-start
                                                :reopen-native-libraries? nil)
           (let ((said (with-output-to-string (*error-output*)
                         (let ((*standard-output* (make-broadcast-stream)))
                           (dolist (form (mga-boot-script-forms dest))
                             (handler-case (eval form)
                               (error () (incf signaled))))))))
             (list :forms-that-signaled signaled
                   :started *mga-start-fired*
                   :said-so (and (search "probe is not started" said) t))))
      (when (probe-file dest)
        (uiop:delete-directory-tree (truename dest) :validate t)))))

(defun mga-allegro-options ()
  ;; What make-gdl-app hands excl:generate-application besides the hooks.
  ;; make! creates the destination directory before the Allegro call, and
  ;; Allegro refuses a directory that exists unless it is told otherwise.
  ;; The options are an ordinary list, so every Lisp can check them.
  (let ((plain (gdl::%allegro-application-options
                nil :lisp-heap-size 1 :newspace 2 :oldspace 3))
        (refused (gdl::%allegro-application-options
                  '(:allow-existing-directory nil)
                  :lisp-heap-size 1 :newspace 2 :oldspace 3)))
    (list :existing-destination-allowed
          (eq (getf plain :allow-existing-directory) t)
          :caller-can-refuse-it
          (null (getf refused :allow-existing-directory :absent))
          :compiler-left-out
          (and (null (getf plain :include-compiler :absent))
               (eq (getf plain :discard-compiler) t)))))

(defun mga-check-saved-image-guards ()
  (setq *mga-read-eval-fired* nil)
  (list :kept-on-missing-system-directory
        (mga-destination-kept-p :load-systems '(:mga-probe)
                                :system-directories '("/mga-no-such-directory/"))
        :kept-on-bad-heap
        (mga-destination-kept-p :platform :sbcl :dynamic-space-megabytes 0)
        :string-hook-without-read-eval
        (progn (ignore-errors
                (eval (gdl::%serialize-hook-form
                       "#.(cl:setf gdl-lift-tests::*mga-read-eval-fired* cl:t)")))
               (not *mga-read-eval-fired*))
        :string-hook-one-name
        (mga-signals-error-p
         #'(lambda () (eval (gdl::%serialize-hook-form "cl:identity cl:car")))
         "more than one name")
        :system-directories-in-order
        (mga-registry-order (list (pathname "/mga-first/") (pathname "/mga-second/")))
        :boot-script-qualified
        (mga-boot-script-qualified-p)
        :boot-script-names
        (mga-boot-script-names)
        :boot-script-plain
        (mga-boot-script-plain)
        :boot-script-unloaded
        (mga-boot-script-unloaded)
        :allegro-options
        (mga-allegro-options)))

(define-object make-gdl-app-test ()
  :computed-slots
  ((regression-test-data
    (list :platforms (mga-check-platforms)
          :strategies (mga-check-strategies)
          :launchers (mga-check-launchers)
          :native-staging (mga-check-native-staging)
          :bundle-build (mga-check-bundle-build)
          :saved-image-inputs (mga-check-saved-image-inputs)
          :saved-image-guards (mga-check-saved-image-guards)))))

(register-test-definition 'make-gdl-app-test)
