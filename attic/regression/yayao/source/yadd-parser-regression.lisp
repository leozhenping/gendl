;;; -*- mode: lisp; coding: utf-8 -*-
;;;
;;; Parser-fixture harness for the yadd docstring parser -- the step-2
;;; migration guard for the yayao markdown transition ("a yayad: docs
;;; documenter for the documenter").
;;;
;;; Exercises yadd::doc-string-parser-mixin directly -- no live server.
;;; Fixtures: clean docstrings and deliberately malformed ones, each
;;; paired with an expected section-plist shape (or markdown-render
;;; expectation).  When markdown sections replace the keyword-section
;;; DSL, these same fixtures must still pass; checks tagged HAZARD
;;; document behavior the canonicalization pass must account for.
;;;
;;; Seed fixtures per projects.org task "yayao: regression harness for
;;; the docstring parser":
;;;   1. embedded-quote garble        -> validator rejects, string fallback
;;;   2. no-period one-liner          -> nil type, intro intact
;;;   3. slash-misparse               -> even-length garble rejected
;;;   4. blank-line + 4-space indent  -> markdown code-block hazard
;;;   5. empty sections               -> keys present, no error
;;; Plus: clean baselines, the alphanumericp validator fix (40 corpus
;;; sites in geom-base with "3D Point."-style descriptions), <pre>
;;; verbatim handling, ALL-CAPS section headers.
;;;
;;; Case-portability: fixture docstrings and check code go through the
;;; same reader, so section keys match on ANSI and modern-mode images
;;; alike; symbol-name comparisons use string-equal.
;;;
;;; Usage: (load ...this file...) then (gdl-user::run-yadd-parser-regression)
;;; Returns (:total N :passed N :failed (...)).

(in-package :gdl-user)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :yayao)
    (pushnew "/projects/gendl/apps/yayao/"
             (symbol-value (read-from-string "ql:*local-project-directories*"))
             :test 'equal)
    (funcall (read-from-string "ql:register-local-projects"))
    (funcall (read-from-string "ql:quickload") :yayao)))

(defparameter *yadd-parser-results* nil)

(defmacro yadd-parser-check (name &body body)
  `(push (cons ,name
               (handler-case (if (progn ,@body) :pass :fail)
                 (error (e) (list :error (princ-to-string e)))))
         *yadd-parser-results*))

(defun %parse-remark (string)
  "Section-plist from yadd's docstring parser for STRING; no live server."
  (the-object (make-object 'yadd::doc-string-parser-mixin
                           :remark-string string :package :gdl-user)
              section-plist))

(defun run-yadd-parser-regression ()
  (setq *yadd-parser-results* nil)

  (yadd-parser-check :clean-baseline-type-intro-arguments
    (let ((p (%parse-remark (format nil "Number. Total volume of the box.~%~%:arguments (center \"Center of the box, in world coordinates.\")"))))
      (and (equal (getf p :type) "Number")
           (search "Total volume" (getf p :intro))
           (consp (getf p :arguments))
           (string-equal (symbol-name (first (getf p :arguments))) "center")
           (equal (second (getf p :arguments))
                  "Center of the box, in world coordinates."))))

  (yadd-parser-check :clean-key-with-default
    (let* ((p (%parse-remark (format nil "Void. Does a thing.~%~%:&key ((height 10) \"Height of the thing.\")")))
           (v (getf p :&key)))
      (and (consp v)
           (consp (first v))
           (string-equal (symbol-name (first (first v))) "height")
           (eql (second (first v)) 10)
           (equal (second v) "Height of the thing."))))

  ;; The alphanumericp fix: type-first descriptions like "3D Vector. ..."
  ;; must parse (40 live corpus sites, all in geom-base).
  (yadd-parser-check :digit-leading-description-parses
    (let ((p (%parse-remark (format nil "3D Vector. The cross product.~%~%:arguments (vector-1 \"3D Vector. The first vector.\")"))))
      (and (consp (getf p :arguments))
           (equal (second (getf p :arguments)) "3D Vector. The first vector."))))

  ;; Seed 1: unescaped literal quotes inside a description READ
  ;; successfully but into the wrong shape; the validator must reject
  ;; and the section value must remain the raw string.
  (yadd-parser-check :embedded-quote-falls-back-to-string
    (let* ((p (%parse-remark (format nil "Void. Publishes the thing.~%~%:&key ((path \"/\") \"String. The URI path to publish. Defaults to \"/\".\")")))
           (v (getf p :&key)))
      (and (stringp v) (search "URI path" v))))

  ;; Seed 3: the exact trap -- the garble reads as an even-length list
  ;; whose keys are all symbols, so a shape-only check accepts it; only
  ;; the description-content check rejects it.
  (yadd-parser-check :slash-misparse-shape-legal-but-rejected
    (let ((garbled (ignore-errors
                     (read-from-string
                      "((path \"/\") \"String. The URI path to publish. Defaults to \"/\".\")"))))
      (and (consp garbled)
           (evenp (length garbled))
           (not (yadd::%valid-key-arg-plist? garbled)))))

  ;; Documented gap: descriptions opening with punctuation (gdl:the's
  ;; "(&rest). ..." style) still fall back to the raw string.  10 live
  ;; sites, all gdl operator macros; fallback rendering is acceptable.
  (yadd-parser-check :punctuation-leading-description-falls-back
    (let* ((p (%parse-remark (format nil "Symbol. Refers to things.~%~%:arguments (reference-chain \"(&rest). A spliced-in list of symbols.\")")))
           (v (getf p :arguments)))
      (stringp v)))

  ;; Seed 2: one-line docstring with no period -- nothing may be
  ;; swallowed into the type column at the parser level.
  (yadd-parser-check :no-period-one-liner
    (let ((p (%parse-remark "Return the hash of the password")))
      (and (null (getf p :type))
           (search "hash of the password" (getf p :intro)))))

  ;; Seed 5: empty sections produce present keys with whitespace-only
  ;; string values, and signal no error.
  (yadd-parser-check :empty-sections-do-not-error
    (let ((p (%parse-remark (format nil "Number. Something.~%~%:&key~%~%:examples"))))
      (and (stringp (getf p :&key))
           (stringp (getf p :examples)))))

  ;; Seed 4a: outside <pre>, the parser trims leading indentation, so
  ;; the intro keeps the text but NOT the 4-space indent.
  (yadd-parser-check :indented-line-trimmed-into-intro
    (let ((p (%parse-remark (format nil "Number. Something.~%~%    (looks like code)~%More text."))))
      (and (search "(looks like code)" (getf p :intro))
           (not (search "    (looks like code)" (getf p :intro))))))

  ;; <pre> blocks pass through verbatim, indentation preserved, and
  ;; section detection is suppressed inside them.
  (yadd-parser-check :pre-block-preserved-verbatim
    (let ((p (%parse-remark (format nil "Number. Something.~%<pre>~%  (code here)~%:not-a-section~%</pre>~%More."))))
      (and (search "  (code here)" (getf p :intro))
           (search ":not-a-section" (getf p :intro)))))

  ;; Seed 4b HAZARD: once docstrings are rendered as markdown, a blank
  ;; line followed by a 4-space-indented line becomes a code block.
  ;; True markdown behavior -- the canonicalization pass must dedent
  ;; legacy prose to avoid accidental code blocks.
  (yadd-parser-check :markdown-indent-code-block-hazard
    (let ((html (yayao:render-markdown (format nil "Some text.~%~%    indented prose line"))))
      (search "<code>" html)))

  ;; Fenced code blocks behave like <pre>: section detection is
  ;; suppressed inside (canonicalized :examples contain column-0
  ;; keyword lines like :objects that must NOT open sections), and
  ;; interior indentation is preserved.
  (yadd-parser-check :fenced-code-suppresses-sections
    (let ((p (%parse-remark (format nil "Number. Something.~%~%```lisp~%  (generate-sample-drawing~%   :objects (list self)~%   :projection-direction :trimetric)~%```~%After text."))))
      (and (null (loop for (k v) on p by #'cddr
                       thereis (and (string-equal (symbol-name k) "OBJECTS") v)))
           (null (loop for (k v) on p by #'cddr
                       thereis (and (string-equal (symbol-name k) "PROJECTION-DIRECTION") v)))
           (search ":objects (list self)" (getf p :intro)))))

  (yadd-parser-check :fence-interior-indentation-preserved
    (let ((p (%parse-remark (format nil "Number. Something.~%~%```lisp~%  (indented code)~%```"))))
      (search "  (indented code)" (getf p :intro))))

  ;; ALL-CAPS first word (over the length threshold) starts a section.
  (yadd-parser-check :all-caps-section-header
    (let ((p (%parse-remark (format nil "Number. Something.~%~%DEPRECATED use the other one"))))
      (loop for (k v) on p by #'cddr
            thereis (and (string-equal (symbol-name k) "DEPRECATED")
                         (stringp v)))))

  (let* ((results (reverse *yadd-parser-results*))
         (failed (remove :pass results :key #'cdr)))
    (list :total (length results)
          :passed (- (length results) (length failed))
          :failed (mapcar (lambda (entry)
                            (if (eq (cdr entry) :fail)
                                (car entry)
                                (list (car entry) (cdr entry))))
                          failed))))
