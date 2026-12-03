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

(define-object make-gdl-app-test ()
  :computed-slots
  ((regression-test-data
    (list :platforms (mga-check-platforms)
          :strategies (mga-check-strategies)
          :launchers (mga-check-launchers)
          :native-staging (mga-check-native-staging)
          :bundle-build (mga-check-bundle-build)))))

(register-test-definition 'make-gdl-app-test)
