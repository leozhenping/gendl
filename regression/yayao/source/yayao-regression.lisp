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

    (yayao-check :list-symbols-includes-formats-and-functions
      (let ((gb (yayao:list-symbols :geom-base))
            (mm (yayao:list-symbols :manifold-mesh))
            (bt (yayao:list-symbols :batten)))
        (and (find-if (lambda (e) (and (eq (getf e :symbol) 'geom-base:usd)
                                       (eq (getf e :kind) :format)))
                      gb)
             (find-if (lambda (e) (and (eq (getf e :symbol) 'geom-base:write-usd)
                                       (eq (getf e :kind) :function)))
                      gb)
             (find-if (lambda (e) (and (eq (getf e :symbol) 'manifold-mesh:mesh-boolean)
                                       (eq (getf e :kind) :function)))
                      mm)
             (> (length bt) 50))))

    (yayao-check :describe-format-and-markdown
      (let* ((usd-plist (yayao:describe-symbol 'geom-base:usd))
             (usd-md (yayao:describe-symbol-markdown 'geom-base:usd))
             (fn-md (yayao:describe-symbol-markdown 'geom-base:write-usd))
             (mm-md (yayao:describe-symbol-markdown 'manifold-mesh:mesh-boolean)))
        (and (eq (getf usd-plist :kind) :format)
             (getf usd-plist :slots)
             (%yayao-round-trip? usd-plist)
             (search "Format Slots" usd-md)
             (search "write-usd" fn-md)
             (search "mesh-boolean" mm-md))))

    (yayao-check :parse-docstring-sections
      (let ((parsed (yayao:parse-docstring
                     (format nil "Boolean. Return true if valid.~%~%## Arguments~%- `x` -- Input.~%~%## Examples~%```lisp~%(ok? t)~%```"))))
        (and (equal (getf parsed :type-sentence) "Boolean.")
             (search "Return true if valid." (getf parsed :description))
             (search "Input." (getf parsed :arguments))
             (search "(ok? t)" (getf parsed :examples)))))

    (yayao-check :audit-docstrings-structured
      (let* ((audit (yayao:audit-docstrings :packages (list :geom-base :manifold-mesh)))
             (pkgs (getf audit :packages))
             (gb (find :geom-base pkgs :key (lambda (p) (getf p :package))))
             (mm (find :manifold-mesh pkgs :key (lambda (p) (getf p :package)))))
        (and gb mm
             (zerop (getf gb :legacy-html))
             (= (getf mm :documented) (getf mm :total))
             (zerop (getf mm :missing)))))

    (yayao-check :static-site-llms-files
      (let ((dir (merge-pathnames (format nil "yayao-reg-~a/" (get-universal-time))
                                  (glisp:temporary-folder))))
        (unwind-protect
             (let* ((res (yayao:render-static-site :output-directory dir
                                                   :packages (list :manifold-mesh)))
                    (llms (uiop:read-file-string (merge-pathnames "llms.txt" dir)))
                    (full (uiop:read-file-string (merge-pathnames "llms-full.txt" dir))))
               (and (>= (getf res :pages) 4)
                    (search "https://genworks.dev/" llms)
                    (search "llms-full.txt" llms)
                    (search "manifold-mesh" llms)
                    (search "mesh-boolean" full)))
          (ignore-errors (uiop:delete-directory-tree dir :validate t)))))

    (yayao-check :lisply-dynamic-docs-and-instructions
      (let ((doc-list (gendl-lisply:lisply-doc-list))
            (cad (gendl-lisply:fetch-lisply-doc "topic:cad-exchange"))
            (ref-fn (gendl-lisply:fetch-lisply-doc "ref:manifold-mesh:mesh-boolean"))
            (pkg-mm (gendl-lisply:fetch-lisply-doc "pkg:manifold-mesh"))
            (instr (gendl-lisply:lisply-bot-instructions)))
        (and (find "topic:cad-exchange" (cdr (assoc :docs doc-list))
                   :key (lambda (e) (cdr (assoc :id e))) :test #'string=)
             (search "OpenUSD" cad)
             (search "mesh-boolean" ref-fn)
             (search "Manifold" pkg-mm)
             (search "topic:cad-exchange" instr))))

    (let* ((results (reverse *yayao-regression-results*))
           (failed (remove :pass results :key #'cdr)))
      (list :total (length results)
            :passed (- (length results) (length failed))
            :failed (mapcar (lambda (entry)
                              (if (eq (cdr entry) :fail)
                                  (car entry)
                                  (list (car entry) (cdr entry))))
                            failed)))))
