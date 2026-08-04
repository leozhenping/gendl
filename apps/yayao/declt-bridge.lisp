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

;;; yayao <-> Declt bridge: render markdown docstrings as proper
;;; Texinfo in Declt-generated manuals.
;;;
;;; Deliberately NOT part of the yayao asdf system: Declt is SBCL-only
;;; and this file redefines one Declt function.  Load it on demand,
;;; after Declt itself:
;;;
;;;   (ql:quickload :net.didierverna.declt)
;;;   (load "/projects/gendl/apps/yayao/declt-bridge.lisp")
;;;   (yayao::generate-reference-manual :yayao)
;;;
;;; Conversion is delegated to pandoc (a solved problem -- also covers
;;; the future markdown->LaTeX path) rather than a hand-written
;;; emitter.  Default binary: /projects/tools/pandoc (static release,
;;; shared across containers).  The quickref batch job on
;;; gitlab.common-lisp.net CI can carry its own pandoc when this
;;; bridge travels there.
;;;
;;; SEAM: Declt's render-docstring (core/src/doc/doc.lisp) is a plain
;;; 4-line function -- (render-text (docstring item)) -- whose
;;; render-text escapes @/{/} for Texinfo.  We redefine it to write
;;; pandoc-converted Texinfo raw, falling back to the stock escaping
;;; path if pandoc is unavailable or fails.  UPSTREAM CANDIDATE:
;;; propose making docstring rendering an exported hook/generic in
;;; Declt so this needs no redefinition.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :net.didierverna.declt)
    (error "Load Declt first: (ql:quickload :net.didierverna.declt)")))

(in-package :yayao)

(defvar *pandoc-program* "/projects/tools/pandoc"
  "Path to the pandoc binary used for markdown conversion.")

(defun markdown->texinfo (markdown)
  "Texinfo fragment for MARKDOWN, converted by pandoc.
Strips the Top-node header pandoc's texinfo writer emits even for
fragments.  Signals an error if pandoc is unavailable."
  (let ((out (uiop:run-program
              (list *pandoc-program* "-f" "markdown" "-t" "texinfo")
              :input (make-string-input-stream markdown)
              :output :string)))
    (with-input-from-string (s out)
      (with-output-to-string (frag)
        (let ((in-preamble t))
          (loop for line = (read-line s nil)
                while line
                do (cond ((and in-preamble
                               (or (string= line "@node Top")
                                   (string= line "@top Top")
                                   (string= line "")))
                          nil)
                         (t (setq in-preamble nil)
                            (write-line line frag)))))))))

(defun net.didierverna.declt::render-docstring (item)
  "Render ITEM's documentation string.
Rendering is done on *standard-output*.
yayao override: docstrings are markdown (see
apps/yayao/DOCSTRING-SPEC.md); convert via pandoc and emit the
resulting Texinfo raw.  Falls back to Declt's stock escaped-text
rendering when conversion is unavailable."
  (let ((docstring (net.didierverna.declt::docstring item)))
    (when docstring
      (handler-case
          (write-string (markdown->texinfo docstring))
        (error ()
          (net.didierverna.declt::render-text docstring))))))

(defun generate-reference-manual (system &key (output-directory
                                               "/projects/gendl/tmp/declt-test/")
                                              (library-name
                                               (string-downcase system))
                                              tagline)
  "Generate SYSTEM's Texinfo reference manual via Declt with markdown
docstrings properly rendered (see the bridge notes at the top of this
file).  Returns the output .texi pathname."
  (ensure-directories-exist output-directory)
  (funcall (find-symbol (string '#:declt) :net.didierverna.declt)
           system
           :library-name library-name
           :tagline tagline
           :license :gpl
           :output-directory output-directory
           :declt-notice nil)
  (merge-pathnames (format nil "~a.texi" library-name) output-directory))
