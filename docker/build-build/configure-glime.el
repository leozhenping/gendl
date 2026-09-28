;;; configure-glime.el --- shipped as gdl/emacs/configure-glime.el in the Gendl images
;;;
;;; Loaded by gdl.el with *gendl-home* bound; names the executable
;;; slime starts.  One file for both images: the CCL executable
;;; wants its initial translations set up, the SBCL one does not.

(defvar slime-lisp-implementations)

(setq slime-lisp-implementations
      (let ((ccl (concat *gendl-home* "program/gdl-ccl"))
            (sbcl (concat *gendl-home* "program/gdl-sbcl")))
        (if (file-exists-p ccl)
            `((gdl (,ccl "--eval" "(ccl::setup-initial-translations)")
                   :env ("EMACS_GDL=true")))
          `((gdl (,sbcl)
                 :env ("EMACS_GDL=true"))))))

(defvar quicklisp-slime-helper)

(setq quicklisp-slime-helper (file-truename (let ((ql-directory (concat *gendl-home* "quicklisp/")))
					      (concat ql-directory "slime-helper.el"))))

(getenv "HOME")
