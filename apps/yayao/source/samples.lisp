;;
;; Copyright 2026 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;;
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;;

(in-package :yayao)

;;; Sample geometry from :examples docstrings, rendered DECLARATIVELY.
;;;
;;; The legacy convention embeds two things in each :examples block:
;;; a (define-object <x>-sample (<class>) ...) giving sensible inputs,
;;; and a procedural (generate-sample-drawing ...) call (plus sometimes
;;; a base-view :hidden-objects) that produced hardcopy PNG/PDF for the
;;; old yadd docs.  Only the define-object is load-bearing for modern
;;; use: viewport-html-div displays the sample object directly on live
;;; pages, and sample-svg below renders it server-side through a bare
;;; gwl:web-drawing + (with-format (svg ...) (write-the ... cad-output))
;;; -- the same idiom viewport-renderer-svg uses.  No HTTP, no
;;; generate-sample-drawing.  render-sample-svgs is the in-memory batch
;;; \"crawl\" over the whole corpus.

(defvar *sample-class-cache* (make-hash-table)
  "Symbol -> sample class-name (or nil), so example forms are read and
evaluated at most once per session.")

(defun %decode-entities (text)
  (let ((result text))
    (dolist (pair '(("&lt;" . "<") ("&gt;" . ">") ("&amp;" . "&")))
      (let ((out (make-string-output-stream)) (pos 0))
        (loop for hit = (search (car pair) result :start2 pos)
              while hit
              do (write-string result out :start pos :end hit)
                 (write-string (cdr pair) out)
                 (setq pos (+ hit (length (car pair))))
              finally (write-string result out :start pos))
        (setq result (get-output-stream-string out))))
    result))

(defun %example-code-blocks (text)
  "Code-block contents of an :examples docstring: <pre> blocks (legacy)
and markdown fenced blocks (canonical); TEXT itself when neither is
present."
  (let (blocks (pos 0))
    (loop
      (let ((start (search "<pre>" text :start2 pos :test #'char-equal)))
        (unless start (return))
        (let ((end (search "</pre>" text :start2 (+ start 5) :test #'char-equal)))
          (unless end (return))
          (push (%decode-entities (subseq text (+ start 5) end)) blocks)
          (setq pos (+ end 6)))))
    (setq pos 0)
    (loop
      (let ((start (search "```" text :start2 pos)))
        (unless start (return))
        (let ((line-end (position #\Newline text :start start)))
          (unless line-end (return))
          (let ((end (search (format nil "~%```") text :start2 line-end)))
            (unless end (return))
            (push (subseq text (1+ line-end) end) blocks)
            (setq pos (+ end 4))))))
    (or (nreverse blocks) (list text))))

(defun %example-define-object-forms (examples)
  "The define-object forms read (never evaluated here) from an
:examples docstring, in gdl-user just as the examples are written."
  (let ((*package* (find-package :gdl-user))
        (*read-eval* nil)
        (forms nil))
    (dolist (block (%example-code-blocks examples) (nreverse forms))
      (with-input-from-string (s block)
        (handler-case
            (loop for f = (read s nil :%eof)
                  until (eq f :%eof)
                  when (and (consp f) (symbolp (first f))
                            (string-equal (symbol-name (first f)) "DEFINE-OBJECT"))
                  do (push f forms))
          (error () nil))))))

(defun ensure-sample-class (sym)
  "Class name of the evaluated <x>-sample define-object from SYM's
:examples docstring, or nil.  Prefers a form that mixes SYM in
directly, else the last define-object in the examples.  Evaluates
(trusted, in-repo) define-object forms only -- the procedural
generate-sample-drawing calls in legacy examples are never evaluated.
Results (including misses) are cached for the session."
  (multiple-value-bind (cached present?) (gethash sym *sample-class-cache*)
    (if present?
        cached
        (setf (gethash sym *sample-class-cache*)
              (ignore-errors
                (let* ((doc (getf (describe-symbol sym) :doc))
                       (examples (and (consp doc) (getf doc :examples))))
                  (when (stringp examples)
                    (let* ((forms (%example-define-object-forms examples))
                           (best (or (find-if (lambda (f) (member sym (third f))) forms)
                                     (car (last forms)))))
                      (when best
                        (let ((*package* (find-package :gdl-user)))
                          (eval best))
                        (second best))))))))))

(define-object sample-drawing-host ()
  :documentation
  (:description "Minimal declarative host for server-side sample
rendering: supplies the inputs a gwl:web-drawing expects from its
containing viewport (the svg lens consults (the parent
vector-graphics-onclick?)), without any page or HTTP context.")

  :input-slots
  ((sample-type 'geom-base:null-geometric-object)
   (page-width 500)
   (page-length 500)
   (projection-vector (getf *standard-views* :trimetric)))

  :computed-slots
  ((vector-graphics-onclick? nil))

  :objects
  ((sample :type (the sample-type))
   (drawing :type 'gwl:web-drawing
            :object-roots (list (the sample))
            :pass-down (page-width page-length projection-vector))))

(defun sample-svg (class-name &key (width 500) (height 500) (projection :trimetric))
  "SVG string of a bare instance of CLASS-NAME, rendered declaratively
through a `gwl:web-drawing` inside `sample-drawing-host` -- the same
substrate `viewport-html-div` uses, with **no HTTP** and no
`generate-sample-drawing`."
  (let ((host (make-object 'sample-drawing-host
                           :sample-type class-name
                           :page-width width
                           :page-length height
                           :projection-vector (getf *standard-views* projection))))
    (with-output-to-string (ss)
      (with-format (svg ss) (write-the-object (the-object host drawing) cad-output)))))

(defun sample-class (sym)
  "Best sample class for SYM: the :examples-derived sample when one
evaluates, else SYM itself when a bare instance can evaluate geometry,
else nil."
  (or (ensure-sample-class sym)
      (ignore-errors
        (let ((obj (make-object sym)))
          (and (the-object obj leaves)
               (the-object obj bounding-box)
               sym)))))

(defun render-sample-svgs (&key (directory "/tmp/yayao-samples/")
                                (packages (list :gdl :geom-base :surf :gwl)))
  "In-memory batch crawl of the documented corpus (maptree style -- no
HTTP server, no HTML parsing): for every symbol in PACKAGES, determine
a sample class (the :examples sample when available, else the class
itself) and write <package>--<symbol>.svg under DIRECTORY when it
renders.  Returns (:rendered N :skipped symbols)."
  (ensure-directories-exist directory)
  (let ((rendered 0) (skipped nil))
    (dolist (pkg packages)
      (dolist (entry (list-symbols pkg))
        (let ((sym (getf entry :symbol)))
          (handler-case
              (let* ((class (or (ensure-sample-class sym) sym))
                     (svg (sample-svg class)))
                (if (search "<svg" svg :test #'char-equal)
                    (progn
                      (with-open-file
                          (out (merge-pathnames
                                (format nil "~(~a--~a~).svg" pkg sym)
                                directory)
                               :direction :output :if-exists :supersede)
                        (write-string svg out))
                      (incf rendered))
                    (push sym skipped)))
            (error () (push sym skipped))))))
    (list :rendered rendered :skipped (nreverse skipped))))
