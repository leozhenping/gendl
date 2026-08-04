;;; -*- mode: lisp; coding: utf-8 -*-
;;;
;;; Regression harness for the yayao documentation data layer.
;;;
;;; Loadable into ALL lisply backends: gendl-ccl (9080), gendl-sbcl (9090),
;;; genworks-gdl-enterprise-smp (9098, modern-mode/:preserve) and
;;; genworks-gdl-enterprise-non-smp (9088, :case-sensitive-lower).
;;; All fixtures are constructed in-image so no check depends on the
;;; readtable case of the host image.  Docstring fixtures are verbatim
;;; string compares; source-expression fixtures are read by the same
;;; reader that read the corpus, so symbol identity holds per-image.
;;;
;;; Usage: (load ...this file...) then (gdl-user::run-yayao-regression)
;;; Returns a plist (:total N :passed N :failed (names...)) which itself
;;; satisfies the yayao print/re-read constraint.

(in-package :gdl-user)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :yayao)
    (funcall (read-from-string "ql:quickload") :yayao)))

(defparameter *yayao-regression-results* nil)

(defmacro yayao-check (name &body body)
  `(push (cons ,name
               (handler-case (if (progn ,@body) :pass :fail)
                 (error (e) (list :error (princ-to-string e)))))
         *yayao-regression-results*))

(defun %yayao-msg (plist name)
  (find name (getf plist :messages) :key (lambda (m) (getf m :name))))

(defun %yayao-equal (a b)
  "Structural equality matching the yayao serialization contract.
Descends conses and simple vectors; for anything else falls back from
CL:EQUAL to comparing printed representations under the sanctioned
printer bindings.  This is the contract stated positively: two values
are the same iff they print identically via docs-plist-string.  Covers
vectors (3d-point literals) and implementation-specific readable
structures such as SBCL's backquote comma objects, both of which
re-read as fresh objects that CL:EQUAL compares by identity."
  (cond ((and (consp a) (consp b))
         (and (%yayao-equal (car a) (car b))
              (%yayao-equal (cdr a) (cdr b))))
        ((and (vectorp a) (vectorp b)
              (not (stringp a)) (not (stringp b)))
         (and (= (length a) (length b))
              (every #'%yayao-equal a b)))
        (t (or (equal a b)
               (equal (yayao:docs-plist-string a)
                      (yayao:docs-plist-string b))))))

(defun %yayao-round-trip? (plist)
  (let ((printed (yayao:docs-plist-string plist)))
    (let ((*package* (find-package :keyword)))
      (%yayao-equal plist (read-from-string printed)))))

(defun run-yayao-regression ()
  (setq *yayao-regression-results* nil)
  (let ((box (yayao:describe-symbol 'geom-base:box)))

    (yayao-check :box-is-object
      (eq (getf box :kind) :object))

    (yayao-check :box-message-count
      (> (length (getf box :messages)) 100))

    (yayao-check :volume-local-computed-slot
      (let ((m (%yayao-msg box :volume)))
        (and m
             (eq (getf m :category) :computed-slot)
             (null (getf m :inherited-from))
             (equal (getf m :doc) "Number. Total volume of the box."))))

    (yayao-check :volume-source-retained
      (let ((m (%yayao-msg box :volume)))
        (equal (getf m :source)
               '(* (the length) (the geom-base::width) (the geom-base::height)))))

    (yayao-check :length-inherited-from-base-object
      (let ((m (%yayao-msg box :length)))
        (and m
             (eq (getf m :inherited-from) 'geom-base:base-object)
             (eq (getf m :category) :defaulted-input-slot))))

    (yayao-check :internal-messages-filtered
      (notany (lambda (m) (char= (char (symbol-name (getf m :name)) 0) #\%))
              (getf box :messages)))

    (yayao-check :internal-messages-includable
      (let ((full (yayao:describe-symbol 'geom-base:box :include-internal? t)))
        (> (length (getf full :messages)) (length (getf box :messages)))))

    (yayao-check :box-round-trip
      (%yayao-round-trip? box))

    (yayao-check :base-html-page-round-trip
      (%yayao-round-trip? (yayao:describe-symbol 'gwl:base-html-page)))

    (yayao-check :round-trip-survives-hostile-printer-bindings
      (let ((*print-level* 3) (*print-length* 4))
        (%yayao-round-trip? box)))

    (yayao-check :non-object-symbol-described
      (let ((plist (yayao:describe-symbol 'yayao:render-markdown)))
        (and (eq (getf plist :kind) :function)
             (stringp (getf plist :doc)))))

    (yayao-check :list-symbols-finds-box
      (member 'geom-base:box (yayao:list-symbols :geom-base)
              :key (lambda (p) (getf p :symbol))))

    (yayao-check :list-symbols-count-sane
      (>= (length (yayao:list-symbols :geom-base)) 40))

    (yayao-check :search-docs-finds-volume
      (let ((hit (find 'geom-base:box (yayao:search-docs "Total volume")
                       :key (lambda (p) (getf p :symbol)))))
        (and hit (eq (getf hit :match-in) :volume))))

    (yayao-check :markdown-renders
      (let ((html (yayao:render-markdown (format nil "# Heading~%~%*emphasis*"))))
        (and (search "<h1" html) (search "<em>" html))))

    ;; Standard CL doc hooks (step 3): after installation, class and
    ;; type documentation come from the gdl :description, and message
    ;; methods carry their message docstrings.  Idempotent; on images
    ;; built after 2026-08-04 the define-object expansion installs
    ;; these at load time.
    (yayao-check :standard-doc-hooks-installed
      (progn
        (yayao:install-standard-documentation :packages (list :geom-base))
        (and (stringp (documentation (find-class 'geom-base:box) t))
             (search "base-object" (documentation 'geom-base:box 'type))
             (let* ((gf (symbol-function (find-symbol (string '#:volume) :gdl-slots)))
                    (m (find-if (lambda (m)
                                  (member (find-class 'geom-base:box)
                                          (glisp:gl-method-specializers m)))
                                (funcall (find-symbol (string '#:generic-function-methods)
                                                      :glisp)
                                         gf))))
               (equal (documentation m t) "Number. Total volume of the box.")))))

    (yayao-check :markdown-html-passthrough
      (search "<tt>legacy</tt>"
              (yayao:render-markdown "Some <tt>legacy</tt> markup.")))

    (let* ((results (reverse *yayao-regression-results*))
           (failed (remove :pass results :key #'cdr)))
      (list :total (length results)
            :passed (- (length results) (length failed))
            :failed (mapcar (lambda (entry)
                              (if (eq (cdr entry) :fail)
                                  (car entry)
                                  (list (car entry) (cdr entry))))
                            failed)))))
