(in-package :gdl-user)

;;;
;;; Regenerate every generated .asd file in the gendl tree.
;;;
;;; The dir list used to be hand-maintained here and went stale (it
;;; missed apps/yayao, apps/graphs, apps/legacy/ta2, gendl-asdf and
;;; glisp, among others), which is how gendl.asd and depends-on.sexp
;;; were able to drift apart.  It is now DERIVED by scanning for .asd
;;; files, so a new subsystem is picked up the moment it has one.
;;;
;;; Note that (cl-lite dir :create-asd-file? t) writes exactly ONE
;;; file -- <dir>/<system-name>.asd, where <system-name> defaults to
;;; <dir-name> unless overridden by system-name.sexp or :fasl-output-name.
;;; It does not recurse into subdirectories looking for more .asd files
;;; to rewrite.  That is why
;;; this function has to enumerate the directories itself, and why the
;;; exclusion list below is needed: the scan finds vendored
;;; third-party trees that ship their own .asd (slime's swank.asd), and
;;; running cl-lite on those would fabricate a bogus system for them.
;;;

(defparameter *regen-exclude-patterns*
  (list "/docker/slime")
  "List of namestring substrings. Any directory whose namestring
contains one of these is skipped by REGEN-ASD-FILES.  These are
vendored third-party trees which ship their own .asd files and must
not be regenerated.")

(defun gendl-source-directory ()
  "Best effort at locating the gendl SOURCE tree.  Signals an error
rather than guessing: in a built image both of these are nil (:gendl is
registered as an immutable preloaded system with no source file), and
you should not be regenerating .asd files there anyway -- pass
:gendl-dir explicitly if you know better."
  (or (ignore-errors (asdf:system-source-directory :gendl))
      glisp:*gendl-source-home*
      (error "Could not determine the gendl source directory.~%~
              Pass it explicitly, e.g.~%~
              ~2t(regen-asd-files :gendl-dir \"/path/to/gendl/\")~%")))

(defun gendl-asd-directories (&key (gendl-dir (gendl-source-directory))
                                   (exclude *regen-exclude-patterns*))
  "Sorted, deduplicated list of directories under GENDL-DIR which
contain a .asd file, minus those matching EXCLUDE."
  (let ((dirs (remove-duplicates
               (mapcar #'(lambda (asd)
                           (make-pathname :name nil :type nil :defaults asd))
                       (directory (merge-pathnames "**/*.asd" gendl-dir)))
               :test #'equal)))
    (sort (remove-if #'(lambda (dir)
                         (some #'(lambda (pattern)
                                   (search pattern (namestring dir)))
                               exclude))
                     dirs)
          #'string< :key #'namestring)))

(defun regen-asd-files (&key (gendl-dir (gendl-source-directory))
                             (exclude *regen-exclude-patterns*)
                             dry-run?)
  "Regenerate the .asd file in every gendl subsystem directory.
Returns the list of directories processed.  With DRY-RUN? non-nil,
reports what would be done and writes nothing -- worth using first,
since this rewrites a lot of files at once.

Regeneration is idempotent: running this twice in a row produces
byte-identical output.  If that stops being true, something has drifted
and the diff will tell you what."
  (let ((dirs (gendl-asd-directories :gendl-dir gendl-dir :exclude exclude)))
    (dolist (dir dirs)
      (format t "~&~:[Regenerating~;Would regenerate~] ~a~%" dry-run? dir)
      (unless dry-run? (cl-lite dir :create-asd-file? t)))
    (format t "~&~:[Regenerated~;Would regenerate~] ~a .asd file~:p under ~a.~%"
            dry-run? (length dirs) gendl-dir)
    dirs))
