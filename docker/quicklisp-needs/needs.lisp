;;;; What Gendl needs from Quicklisp beyond a stock dist: the tool that
;;;; reads manifest.sexp and builds what it declares.  See README.md here.
;;;;
;;;; Portable Common Lisp over UIOP, driving git, curl, tar, patch and
;;;; diff.  Three programs use it: docker/check-quicklisp-needs compares
;;;; the genworks/quicklisp tree with the manifest, the same program
;;;; rebuilds a directory of the tree with MATERIALIZE, and cl-test-grid
;;;; loads this file from the Gendl checkout it is testing and places
;;;; the entries beside it, so all three work from one list.

(defpackage #:quicklisp-needs
  (:use #:cl)
  (:export #:read-manifest #:entries #:entries-for #:materialize #:check-tree #:main))

(in-package #:quicklisp-needs)

(defun read-manifest (file)
  "The plist in FILE, read as data."
  (with-open-file (in file :external-format :utf-8)
    (let ((*read-eval* nil)
          (*package* (find-package '#:keyword)))
      (read in))))

(defun entries (manifest)
  (getf manifest :entries))

(defun entries-for (manifest lisp-name)
  "The entries a run on the lisp named LISP-NAME places beside Gendl:
those it is not excepted from, and not those kept only in the tree."
  (remove-if (lambda (entry)
               (or (getf entry :tree-only)
                   (member lisp-name (getf entry :except) :test #'string-equal)))
             (entries manifest)))

(defun sh (control &rest args)
  "Runs a shell command; its output, or an error when it fails."
  (uiop:run-program (list "sh" "-c" (apply #'format nil control args))
                    :output :string :error-output :output))

(defun q (thing)
  (uiop:escape-sh-token (if (pathnamep thing) (namestring thing) thing)))

(defun fetch-archive (entry cache)
  "The release archive of ENTRY, downloaded once and checked against :MD5."
  (let ((file (merge-pathnames (format nil "~A.tgz" (getf entry :base)) cache)))
    (unless (probe-file file)
      (ensure-directories-exist file)
      (sh "curl -fsSL -o ~A ~A" (q file) (q (getf entry :archive))))
    (let ((md5 (subseq (sh "md5sum ~A" (q file)) 0 32)))
      (unless (string= md5 (getf entry :md5))
        (delete-file file)
        (error "~A: the archive's MD5 is ~A, expected ~A"
               (getf entry :project) md5 (getf entry :md5))))
    file))

(defun fetch-source (entry cache)
  "A clone of ENTRY's :SOURCE holding :COMMIT."
  (let ((clone (merge-pathnames (format nil "~A.git/" (getf entry :project)) cache))
        (commit (getf entry :commit)))
    (if (probe-file clone)
        (sh "git -C ~A cat-file -e ~A^{commit} 2>/dev/null || git -C ~A fetch --quiet --tags origin"
            (q clone) (q commit) (q clone))
        (progn
          (ensure-directories-exist cache)
          (sh "git clone --quiet --bare ~A ~A" (q (getf entry :source)) (q clone))))
    clone))

(defun materialize (entry dest &key cache patches)
  "Builds ENTRY in the directory DEST, which is replaced: the release
archive or the pinned commit, then the patch.  CACHE is a directory that
keeps downloads, PATCHES the directory of the patch files."
  (uiop:delete-directory-tree dest :validate t :if-does-not-exist :ignore)
  (ensure-directories-exist dest)
  (cond ((getf entry :archive)
         (sh "tar -xzf ~A -C ~A --strip-components=1" (q (fetch-archive entry cache)) (q dest)))
        ((getf entry :source)
         (sh "git -C ~A archive ~A | tar -x -C ~A"
             (q (fetch-source entry cache)) (q (getf entry :commit)) (q dest)))
        (t (error "~A has neither :ARCHIVE nor :SOURCE" (getf entry :project))))
  (when (getf entry :patch)
    (sh "patch -s -E -p1 -d ~A -i ~A" (q dest) (q (merge-pathnames (getf entry :patch) patches)))
    ;; a patch that deletes a directory's last file leaves the directory
    (sh "find ~A -mindepth 1 -type d -empty -delete" (q dest)))
  dest)

(defun tree-directory (entry tree)
  (merge-pathnames (format nil "~A~A/"
                           (if (eq (getf entry :in) :dist)
                               "dists/quicklisp/software/"
                               "local-projects/")
                           (getf entry :dir))
                   tree))

(defun differences (a b ignore)
  "What differs between two directories, as diff's brief report."
  (uiop:run-program (list "sh" "-c"
                          (format nil "diff -rq --exclude=system-index.txt --exclude=LOCAL-PATCHES.md --exclude=.gitignore~{ --exclude=~A~} ~A ~A"
                                  (mapcar #'q ignore) (q a) (q b)))
                    :output :string :error-output :output :ignore-error-status t))

(defun check-tree (manifest-file tree &key (cache #p"/tmp/quicklisp-needs/cache/"))
  "Compares the genworks/quicklisp checkout TREE with the manifest;
prints every difference and returns how many entries or directories
do not agree."
  (let* ((manifest (read-manifest manifest-file))
         (patches (merge-pathnames "patches/" (uiop:pathname-directory-pathname manifest-file)))
         (work #p"/tmp/quicklisp-needs/work/")
         (tree (uiop:ensure-directory-pathname tree))
         (bad 0))
    (dolist (entry (entries manifest))
      (let* ((name (getf entry :project))
             (dir (tree-directory entry tree))
             (report (handler-case
                         (if (probe-file dir)
                             (differences (materialize entry work :cache cache :patches patches)
                                          dir (getf entry :ignore))
                             (format nil "not in the tree: ~A~%" dir))
                       (error (e) (format nil "~A~%" e)))))
        (if (zerop (length report))
            (format t "~&ok     ~A~%" name)
            (progn
              (incf bad)
              (format t "~&DRIFT  ~A~%~A~%" name report)))))
    (dolist (dir (uiop:subdirectories (merge-pathnames "local-projects/" tree)))
      (let ((name (car (last (pathname-directory dir)))))
        (unless (find-if (lambda (entry)
                           (and (not (eq (getf entry :in) :dist))
                                (string= name (getf entry :dir))))
                         (entries manifest))
          (incf bad)
          (format t "~&DRIFT  local-projects/~A is not in the manifest~%" name))))
    (format t "~&~D of ~D entries checked; ~D disagreement~:P.~%"
            (- (length (entries manifest)) (min bad (length (entries manifest))))
            (length (entries manifest))
            bad)
    bad))

(defun main (manifest-file tree)
  (uiop:quit (if (zerop (check-tree (pathname manifest-file) tree)) 0 1)))
