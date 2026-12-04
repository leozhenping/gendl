;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :yayao)

;;; Declt adapter and pure-Lisp Markdown -> Texinfo converter.
;;; Replaces the legacy external pandoc subprocess with an in-process
;;; converter and detects Declt internals dynamically so both Declt 4.0b2
;;; and newer Quicklisp Declt releases work without hard pinning.

(defvar *markdown->texinfo-fn* nil
  "Function designator or NIL.  Optional custom converter taking a markdown
string and returning a Texinfo string.  When NIL, uses `markdown->texinfo'.")

(defun %texinfo-escape (text)
  "String.  Escape `@', `{', and `}' for Texinfo."
  (with-output-to-string (out)
    (loop for ch across text
          do (case ch
               (#\@ (write-string "@@" out))
               (#\{ (write-string "@{" out))
               (#\} (write-string "@}" out))
               (otherwise (write-char ch out))))))

(defun %inline-boundary-char? (ch)
  (or (null ch)
      (member ch '(#\Space #\Tab #\Newline #\Return #\( #\) #\[ #\] #\, #\. #\: #\; #\! #\? #\" #\'))))

(defun %find-closing-delim (text delim start)
  (let ((dlen (length delim))
        (len (length text)))
    (loop for i from start to (- len dlen)
          when (string= text delim :start1 i :end1 (+ i dlen))
            return i)))

(defun %markdown-inline->texinfo (text)
  "String.  Convert inline markdown constructs (`code`, **strong**, *emph*,
[label](url), <https://...>, and legacy <tt>/<code>) into Texinfo."
  (let ((len (length text))
        (i 0))
    (with-output-to-string (out)
      (labels ((emit-escaped (ch)
                 (case ch
                   (#\@ (write-string "@@" out))
                   (#\{ (write-string "@{" out))
                   (#\} (write-string "@}" out))
                   (otherwise (write-char ch out)))))
        (loop while (< i len)
              do (let ((ch (char text i)))
                   (cond
                     ;; Inline code `...`
                     ((char= ch #\`)
                      (let ((end (position #\` text :start (1+ i))))
                        (if end
                            (progn
                              (format out "@code{~a}" (%texinfo-escape (subseq text (1+ i) end)))
                              (setq i (1+ end)))
                            (progn (emit-escaped ch) (incf i)))))
                     ;; Legacy <tt>...</tt> or <code>...</code>
                     ((and (char= ch #\<)
                           (or (and (<= (+ i 4) len) (string-equal text "<tt>" :start1 i :end1 (+ i 4)))
                               (and (<= (+ i 6) len) (string-equal text "<code>" :start1 i :end1 (+ i 6)))))
                      (let* ((open-len (if (string-equal text "<tt>" :start1 i :end1 (+ i 4)) 4 6))
                             (close-tag (if (= open-len 4) "</tt>" "</code>"))
                             (end (search close-tag text :start2 (+ i open-len) :test #'char-equal)))
                        (if end
                            (progn
                              (format out "@code{~a}" (%texinfo-escape (subseq text (+ i open-len) end)))
                              (setq i (+ end (length close-tag))))
                            (progn (emit-escaped ch) (incf i)))))
                     ;; Autolink <https://...> or <http://...>
                     ((and (char= ch #\<)
                           (let ((gt (position #\> text :start (1+ i))))
                             (and gt
                                  (or (and (<= (+ i 9) gt) (string-equal text "https://" :start1 (1+ i) :end1 (+ i 9)))
                                      (and (<= (+ i 8) gt) (string-equal text "http://" :start1 (1+ i) :end1 (+ i 8)))))))
                      (let* ((gt (position #\> text :start (1+ i)))
                             (url (subseq text (1+ i) gt)))
                        (format out "@uref{~a}" (%texinfo-escape url))
                        (setq i (1+ gt))))
                     ;; Markdown link [label](url)
                     ((char= ch #\[)
                      (let ((rb (position #\] text :start (1+ i))))
                        (if (and rb (< (1+ rb) len) (char= (char text (1+ rb)) #\())
                            (let ((rp (position #\) text :start (+ rb 2))))
                              (if rp
                                  (let ((label (subseq text (1+ i) rb))
                                        (url (string-trim '(#\Space #\Tab) (subseq text (+ rb 2) rp))))
                                    (format out "@uref{~a, ~a}"
                                            (%texinfo-escape url)
                                            (%markdown-inline->texinfo label))
                                    (setq i (1+ rp)))
                                  (progn (emit-escaped ch) (incf i))))
                            (progn (emit-escaped ch) (incf i)))))
                     ;; Strong **...** or __...__
                     ((and (< (1+ i) len)
                           (or (and (char= ch #\*) (char= (char text (1+ i)) #\*))
                               (and (char= ch #\_) (char= (char text (1+ i)) #\_))))
                      (let* ((delim (subseq text i (+ i 2)))
                             (end (%find-closing-delim text delim (+ i 2))))
                        (if (and end (> end (+ i 2)))
                            (progn
                              (format out "@strong{~a}" (%markdown-inline->texinfo (subseq text (+ i 2) end)))
                              (setq i (+ end 2)))
                            (progn (emit-escaped ch) (incf i)))))
                     ;; Emphasis *...* or _..._ (respecting word boundaries for _)
                     ((and (or (char= ch #\*)
                               (and (char= ch #\_)
                                    (%inline-boundary-char? (when (plusp i) (char text (1- i))))))
                           (< (1+ i) len)
                           (not (member (char text (1+ i)) '(#\Space #\Tab))))
                      (let* ((end (position ch text :start (1+ i)))
                             (after-ok? (or (char= ch #\*)
                                            (and end (%inline-boundary-char?
                                                      (when (< (1+ end) len) (char text (1+ end))))))))
                        (if (and end after-ok? (> end (1+ i))
                                 (not (member (char text (1+ i)) '(#\Space #\Tab)))
                                 (not (member (char text (1- end)) '(#\Space #\Tab))))
                            (progn
                              (format out "@emph{~a}" (%markdown-inline->texinfo (subseq text (1+ i) end)))
                              (setq i (1+ end)))
                            (progn (emit-escaped ch) (incf i)))))
                     (t (emit-escaped ch) (incf i)))))))))

(defun %bullet-item-text (trimmed)
  (when (and (>= (length trimmed) 2)
             (or (string= trimmed "- " :end1 2)
                 (string= trimmed "* " :end1 2)))
    (string-trim '(#\Space #\Tab) (subseq trimmed 2))))

(defun %ordered-item-text (trimmed)
  (when (and (> (length trimmed) 2) (digit-char-p (char trimmed 0)))
    (let ((dot (position #\. trimmed)))
      (when (and dot (< dot 5)
                 (every #'digit-char-p (subseq trimmed 0 dot))
                 (< (1+ dot) (length trimmed))
                 (char= (char trimmed (1+ dot)) #\Space))
        (string-trim '(#\Space #\Tab) (subseq trimmed (+ dot 2)))))))

(defun %heading-parts (trimmed)
  (when (and (plusp (length trimmed)) (char= (char trimmed 0) #\#))
    (let ((level (position-if-not (lambda (c) (char= c #\#)) trimmed)))
      (when (and level (<= 1 level 6) (< level (length trimmed)) (char= (char trimmed level) #\Space))
        (values level (string-trim '(#\Space #\Tab #\#) (subseq trimmed (1+ level))))))))

(defun markdown->texinfo (markdown)
  "String.  Convert MARKDOWN in-process to a Texinfo fragment supporting
headings, inline `@code', `@emph'/`@strong', `@itemize'/`@enumerate' lists,
fenced `@example' blocks, `@uref' links, and `@'/`{'/`}' escaping."
  (if (not (stringp markdown))
      ""
      (let ((lines (gdl::%split-docstring-lines markdown))
            (in-fence? nil)
            (fence-marker nil)
            (in-pre? nil)
            (list-mode nil)
            (para nil))
        (with-output-to-string (out)
          (labels ((flush-para ()
                     (when para
                       (format out "~a~%"
                               (%markdown-inline->texinfo
                                (format nil "~{~a~^ ~}" (nreverse para))))
                       (setq para nil)))
                   (close-list ()
                     (when list-mode
                       (format out "@end ~(~a~)~%" list-mode)
                       (setq list-mode nil))))
            (dolist (raw lines)
              (let ((trimmed (string-trim '(#\Space #\Tab) raw)))
                (cond
                  ;; Closing or opening code fence (``` or ~~~)
                  ((or (and (>= (length trimmed) 3) (string= trimmed "```" :end1 3))
                       (and (>= (length trimmed) 3) (string= trimmed "~~~" :end1 3)))
                   (let ((marker (subseq trimmed 0 3)))
                     (cond ((not in-fence?)
                            (flush-para)
                            (close-list)
                            (setq in-fence? t fence-marker marker)
                            (format out "@example~%"))
                           ((string= marker fence-marker)
                            (setq in-fence? nil fence-marker nil)
                            (format out "@end example~%"))
                           (t (format out "~a~%" (%texinfo-escape raw))))))
                  ;; Inside fenced code or <pre>
                  ((or in-fence? in-pre?)
                   (cond ((and in-pre? (search "</pre>" trimmed :test #'char-equal))
                          (let ((pos (search "</pre>" raw :test #'char-equal)))
                            (when (plusp pos)
                              (format out "~a~%" (%texinfo-escape (subseq raw 0 pos)))))
                          (setq in-pre? nil)
                          (format out "@end example~%"))
                         (t (format out "~a~%" (%texinfo-escape raw)))))
                  ;; Single-line or opening <pre>
                  ((search "<pre>" trimmed :test #'char-equal)
                   (flush-para)
                   (close-list)
                   (let* ((start (+ (search "<pre>" trimmed :test #'char-equal) 5))
                          (end (search "</pre>" trimmed :start2 start :test #'char-equal)))
                     (format out "@example~%")
                     (if end
                         (progn
                           (when (> end start)
                             (format out "~a~%" (%texinfo-escape (subseq trimmed start end))))
                           (format out "@end example~%"))
                         (progn
                           (when (< start (length trimmed))
                             (format out "~a~%" (%texinfo-escape (subseq trimmed start))))
                           (setq in-pre? t)))))
                  ;; Blank line
                  ((zerop (length trimmed))
                   (flush-para)
                   (close-list)
                   (terpri out))
                  ;; Heading
                  ((%heading-parts trimmed)
                   (multiple-value-bind (level title) (%heading-parts trimmed)
                     (flush-para)
                     (close-list)
                     (format out "@~a ~a~%"
                             (cond ((= level 1) "heading")
                                   ((= level 2) "subheading")
                                   (t "subsubheading"))
                             (%markdown-inline->texinfo title))))
                  ;; Bullet list item
                  ((%bullet-item-text trimmed)
                   (flush-para)
                   (unless (eq list-mode :itemize)
                     (close-list)
                     (format out "@itemize @bullet~%")
                     (setq list-mode :itemize))
                   (format out "@item ~a~%" (%markdown-inline->texinfo (%bullet-item-text trimmed))))
                  ;; Ordered list item
                  ((%ordered-item-text trimmed)
                   (flush-para)
                   (unless (eq list-mode :enumerate)
                     (close-list)
                     (format out "@enumerate~%")
                     (setq list-mode :enumerate))
                   (format out "@item ~a~%" (%markdown-inline->texinfo (%ordered-item-text trimmed))))
                  ;; Ordinary prose line
                  (t
                   (close-list)
                   (push trimmed para)))))
            (flush-para)
            (close-list)
            (when (or in-fence? in-pre?)
              (format out "@end example~%")))))))

(defun %find-declt-symbol (name)
  (loop for pkg-name in '("NET.DIDIERVERNA.DECLT"
                          "NET.DIDIERVERNA.DECLT.TEXI"
                          "NET.DIDIERVERNA.DECLT.EXPORT"
                          "NET.DIDIERVERNA.DECLT.ASSESS")
        for pkg = (find-package pkg-name)
        for sym = (and pkg (find-symbol (string-upcase name) pkg))
        when sym return sym))

(defun install-declt-markdown-hook ()
  "Boolean.  Install the in-process Markdown->Texinfo docstring renderer into
Declt when loaded, compatible with Declt 4.0b2 and newer Quicklisp Declt releases."
  (let ((render-sym (%find-declt-symbol "RENDER-DOCSTRING"))
        (docstring-sym (%find-declt-symbol "DOCSTRING"))
        (render-text-sym (%find-declt-symbol "RENDER-TEXT"))
        (escape-sym (%find-declt-symbol "ESCAPE")))
    (when (and render-sym docstring-sym (fboundp docstring-sym))
      (glisp:without-redefinition-warnings
        (setf (symbol-function render-sym)
              (lambda (item)
                (let ((doc (funcall docstring-sym item)))
                  (when doc
                    (handler-case
                        (write-string (funcall (or *markdown->texinfo-fn* #'markdown->texinfo) doc))
                      (error ()
                        (cond ((and render-text-sym (fboundp render-text-sym))
                               (funcall render-text-sym doc))
                              ((and escape-sym (fboundp escape-sym))
                               (write-string (funcall escape-sym doc)))
                              (t (write-string doc))))))))))
      t)))

(when (find-package :net.didierverna.declt)
  (install-declt-markdown-hook))

(defun %declt-license-keyword (system)
  (let* ((sys (ignore-errors (asdf:find-system system nil)))
         (raw (and sys (ignore-errors (asdf:system-license sys))))
         (lic-sym (%find-declt-symbol "*LICENSES*"))
         (known (and lic-sym (boundp lic-sym) (mapcar #'car (symbol-value lic-sym)))))
    (flet ((pick (kw)
             (if (or (null known) (member kw known)) kw :gpl)))
      (cond ((not (stringp raw)) (pick :gpl))
            ((search "MIT" raw :test #'char-equal) (pick :mit))
            ((search "BSD" raw :test #'char-equal) (pick :bsd))
            ((search "LGPL" raw :test #'char-equal) (pick :lgpl))
            ((search "Boost" raw :test #'char-equal) (pick :boost))
            ((search "Microsoft" raw :test #'char-equal) (pick :ms-pl))
            ((search "Affero" raw :test #'char-equal) (pick :agpl))
            (t (pick :gpl))))))

(defun generate-reference-manual (system &key (output-directory
                                               (merge-pathnames "yayao-declt/" (glisp:temporary-folder)))
                                              (library-name
                                               (string-downcase system))
                                              tagline
                                              (license nil license-supplied?))
  "Pathname.  Generate SYSTEM's Texinfo reference manual via Declt with markdown
docstrings rendered in-process (no external pandoc subprocess).  Loads Declt via
Quicklisp if needed and returns the output `.texi' pathname."
  (unless (find-package :net.didierverna.declt)
    (let ((ql (find-symbol (string '#:quickload) :ql)))
      (unless ql (error "Declt is not loaded and Quicklisp is unavailable."))
      (funcall ql :net.didierverna.declt :silent t)))
  (install-declt-markdown-hook)
  (ensure-directories-exist output-directory)
  (let ((declt-fn (%find-declt-symbol "DECLT"))
        (resolved-license (if license-supplied? license (%declt-license-keyword system))))
    (unless (and declt-fn (fboundp declt-fn))
      (error "Could not locate DECLT entry point in loaded Declt package."))
    (apply declt-fn
           system
           :library-name library-name
           :tagline tagline
           :output-directory output-directory
           :declt-notice nil
           (when resolved-license (list :license resolved-license)))
    (merge-pathnames (format nil "~a.texi" library-name) output-directory)))
