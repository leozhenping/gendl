;;; -*- mode: lisp; coding: utf-8 -*-
;;;
;;; Corpus markdown canonicalization -- step 2b of the yayao plan.
;;; Authored by Claude (overnight session 2026-08-03).
;;;
;;; Collects every corpus docstring (object doc plists, message docs at
;;; their definition site, function/variable docs) in packages gdl, gwl,
;;; geom-base, surf that carries legacy HTML markup or TeX residue;
;;; computes a canonical markdown version; GATES each conversion on
;;; render-equivalence (tag-stripped, whitespace-normalized text of the
;;; old HTML-passthrough render must equal that of the new markdown
;;; render); locates the exact string literal in the source tree and
;;; rewrites it; verifies by deep-reading each file before and after --
;;; every form must be identical except strings, and every changed
;;; string must be exactly an (old -> canonical) pair from the plan.
;;;
;;; Usage:
;;;   (load "/projects/gendl/tmp/canonicalize-docstrings.lisp")
;;;   (gdl-user::canon-plan)          ; dry run: counts + flags
;;;   (gdl-user::canon-apply!)        ; rewrite source files
;;;
;;; Conversions: <pre> -> fenced code (lisp tag when content starts
;;; with an open-paren; entities decoded); <ul>/<ol>/<li> -> markdown
;;; lists; <dl>/<dt>/<dd> -> 3bmd definition-list syntax; <tt> -> `..`;
;;; <strong>/<b> -> **..**; <em>/<i> -> *..*; TeX ``x'' -> \"x\".

(in-package :gdl-user)

(defparameter *canon-dq* (string (code-char 34)) "A one-character string: double-quote.")

(defun %canon-replace-all (text old new)
  (let ((out (make-string-output-stream)) (pos 0))
    (loop for hit = (search old text :start2 pos :test #'char-equal)
          while hit
          do (write-string text out :start pos :end hit)
             (write-string new out)
             (setq pos (+ hit (length old)))
          finally (write-string text out :start pos))
    (get-output-stream-string out)))

(defun %canon-target? (s)
  (or (search "<tt>" s :test #'char-equal)
      (search "<pre>" s :test #'char-equal)
      (search "<ul>" s :test #'char-equal)
      (search "<ol>" s :test #'char-equal)
      (search "<li>" s :test #'char-equal)
      (search "<dl>" s :test #'char-equal)
      (search "<strong>" s :test #'char-equal)
      (search "<em>" s :test #'char-equal)
      (search "<b>" s :test #'char-equal)
      (search "<i>" s :test #'char-equal)
      (and (search "``" s) (search "''" s))))

(defun %canon-segment-pre (text)
  "List of (:text . s) and (:pre . s) segments."
  (let ((segs nil) (pos 0))
    (loop
      (let ((start (search "<pre>" text :start2 pos :test #'char-equal)))
        (unless start
          (push (cons :text (subseq text pos)) segs)
          (return (nreverse segs)))
        (let ((end (search "</pre>" text :start2 (+ start 5) :test #'char-equal)))
          (unless end
            (push (cons :text (subseq text pos)) segs)
            (return (nreverse segs)))
          (push (cons :text (subseq text pos start)) segs)
          (push (cons :pre (subseq text (+ start 5) end)) segs)
          (setq pos (+ end 6)))))))

(defun %canon-convert-pre (content)
  (let* ((decoded (%canon-replace-all
                   (%canon-replace-all
                    (%canon-replace-all content "&lt;" "<")
                    "&gt;" ">")
                   "&amp;" "&"))
         (trimmed (string-trim (list #\Newline #\Return) decoded))
         (peek (string-left-trim (list #\Space #\Tab #\Newline #\Return) trimmed))
         (lang (if (and (plusp (length peek)) (char= (char peek 0) #\()) "lisp" "")))
    (format nil "~2%```~a~%~a~%```~2%" lang trimmed)))

(defun %canon-convert-tag-pair (text open close left right)
  "Replace open..close spans with left+content+right (newlines in content
become spaces -- markdown inline spans are single-line).  Second value
nil when unbalanced."
  (let ((out (make-string-output-stream)) (pos 0))
    (loop
      (let ((start (search open text :start2 pos :test #'char-equal)))
        (unless start
          (write-string text out :start pos)
          (let ((result (get-output-stream-string out)))
            (return (values result
                            (not (search close result :test #'char-equal))))))
        (let ((end (search close text :start2 (+ start (length open)) :test #'char-equal)))
          (unless end (return (values text nil)))
          (write-string text out :start pos :end start)
          (write-string left out)
          (let ((content (subseq text (+ start (length open)) end)))
            (write-string (string-trim (list #\Space)
                                        (%canon-replace-all
                                         (%canon-replace-all content (format nil "~%") " ")
                                         "  " " "))
                          out))
          (write-string right out)
          (setq pos (+ end (length close))))))))

(defun %canon-convert-lists (text)
  (setq text (%canon-replace-all text "<ul>" (format nil "~2%")))
  (setq text (%canon-replace-all text "</ul>" (format nil "~2%")))
  (setq text (%canon-replace-all text "<ol>" (format nil "~2%")))
  (setq text (%canon-replace-all text "</ol>" (format nil "~2%")))
  (setq text (%canon-replace-all text "<li>" (format nil "~%- ")))
  (setq text (%canon-replace-all text "</li>" ""))
  (setq text (%canon-replace-all text "<dl>" (format nil "~2%")))
  (setq text (%canon-replace-all text "</dl>" (format nil "~2%")))
  (setq text (%canon-replace-all text "<dt>" (format nil "~%")))
  (setq text (%canon-replace-all text "</dt>" ""))
  (setq text (%canon-replace-all text "<dd>" (format nil "~%: ")))
  (setq text (%canon-replace-all text "</dd>" ""))
  (%canon-fix-empty-list-markers text))

(defun %canon-fix-empty-list-markers (text)
  "Join a bare list marker line with its following non-blank line
(produced by <li> with content on the next line)."
  (let ((lines (uiop:split-string text :separator (string #\Newline))) (out nil))
    (loop while lines
          do (let ((line (pop lines)))
               (if (string= (string-trim (list #\Space #\Tab) line) "-")
                   (progn
                     (loop while (and lines
                                      (string= (string-trim (list #\Space #\Tab)
                                                            (first lines))
                                               ""))
                           do (pop lines))
                     (push (concatenate 'string "- "
                                        (string-left-trim (list #\Space #\Tab)
                                                          (or (pop lines) "")))
                           out))
                   (push line out))))
    (format nil "~{~a~^~%~}" (nreverse out))))

(defun %canon-convert-tex (text)
  (loop
    (let ((start (search "``" text)))
      (unless start (return text))
      (let ((end (search "''" text :start2 (+ start 2))))
        (unless end (return text))
        (setq text (concatenate 'string
                                (subseq text 0 start) *canon-dq*
                                (subseq text (+ start 2) end) *canon-dq*
                                (subseq text (+ end 2))))))))

(defun %canon-convert-inline (text)
  (let ((ok t))
    (dolist (spec (list (list "<tt>" "</tt>" "`" "`")
                        (list "<strong>" "</strong>" "**" "**")
                        (list "<b>" "</b>" "**" "**")
                        (list "<em>" "</em>" "*" "*")
                        (list "<i>" "</i>" "*" "*")))
      (multiple-value-bind (new this-ok)
          (%canon-convert-tag-pair text (first spec) (second spec)
                                   (third spec) (fourth spec))
        (setq text new)
        (unless this-ok (setq ok nil))))
    (values text ok)))

(defun %canon-backtick-earmuffs-line (line)
  "Wrap bare earmuffed names (*foo*) in backticks, outside inline code."
  (let ((out (make-string-output-stream)) (i 0) (n (length line)) (in-code nil))
    (loop while (< i n)
          do (let ((ch (char line i)))
               (cond ((char= ch #\`)
                      (setq in-code (not in-code))
                      (write-char ch out) (incf i))
                     ((and (not in-code) (char= ch #\*)
                           (or (zerop i)
                               (member (char line (1- i))
                                       (list #\Space #\Tab #\())))
                      (let ((close (position #\* line :start (1+ i))))
                        (if (and close (> close (1+ i))
                                 (or (= (1+ close) n)
                                     (member (char line (1+ close))
                                             (list #\Space #\Tab #\. #\, #\; #\: #\) #\')))
                                 (loop for j from (1+ i) below close
                                       always (not (member (char line j)
                                                           (list #\Space #\Tab #\`)))))
                            (progn (write-char #\` out)
                                   (write-string line out :start i :end (1+ close))
                                   (write-char #\` out)
                                   (setq i (1+ close)))
                            (progn (write-char ch out) (incf i)))))
                     (t (write-char ch out) (incf i)))))
    (get-output-stream-string out)))

(defun %canon-backtick-earmuffs (text)
  "Line-wise earmuff backticking: skipped inside code fences and from
the first colon-leading line onward (DSL sections and converted
definition lists -- conservative, correctness-gated anyway)."
  (let ((in-dsl nil) (in-fence nil))
    (format nil "~{~a~^~%~}"
            (mapcar (lambda (line)
                      (let ((trimmed (string-left-trim (list #\Space #\Tab) line)))
                        (when (and (>= (length trimmed) 3)
                                   (string= (subseq trimmed 0 3) "```"))
                          (setq in-fence (not in-fence)))
                        (when (and (not in-fence) (plusp (length trimmed))
                                   (char= (char trimmed 0) #\:))
                          (setq in-dsl t))
                        (if (or in-dsl in-fence)
                            line
                            (%canon-backtick-earmuffs-line line))))
                    (uiop:split-string text :separator (string #\Newline))))))

(defparameter *canon-pre-repairs*
  '(("</t> is nil" . "</tt> is nil")
    ("<tt><ul>" . "<ul>") ("</ul></tt>" . "</ul>")
    ("<tt><ol>" . "<ol>") ("</ol></tt>" . "</ol>"))
  "Exact-substring typo repairs applied before conversion.")

(defun canonicalize-docstring (s)
  "Canonical markdown version of docstring S.  Second value nil if the
conversion hit unbalanced markup."
  (let ((out (make-string-output-stream)) (ok t))
    (dolist (repair *canon-pre-repairs*)
      (setq s (%canon-replace-all s (car repair) (cdr repair))))
    (dolist (seg (%canon-segment-pre s))
      (ecase (car seg)
        (:pre (write-string (%canon-convert-pre (cdr seg)) out))
        (:text
         (let ((text (cdr seg)))
           (setq text (%canon-convert-lists text))
           (multiple-value-bind (new this-ok) (%canon-convert-inline text)
             (unless this-ok (setq ok nil))
             (setq text new))
           (setq text (%canon-convert-tex text))
           (write-string text out)))))
    (values (%canon-backtick-earmuffs (get-output-stream-string out)) ok)))

(defun %canon-strip-html (html)
  (let ((out (make-string-output-stream)) (in-tag nil))
    (loop for ch across html
          do (cond (in-tag (when (char= ch #\>) (setq in-tag nil)))
                   ((char= ch #\<) (setq in-tag t))
                   (t (write-char ch out))))
    (get-output-stream-string out)))

(defun %canon-normalize-ws (s)
  (string-trim (list #\Space)
               (with-output-to-string (o)
                 (let ((prev-space t))
                   (loop for ch across s
                         do (if (member ch (list #\Space #\Tab #\Newline #\Return #\Page))
                                (unless prev-space
                                  (write-char #\Space o)
                                  (setq prev-space t))
                                (progn (write-char ch o)
                                       (setq prev-space nil))))))))

(defun %canon-render-text (s)
  "Tag-stripped, entity-decoded, whitespace- and quote-normalized text
of the markdown render of S."
  (let ((text (%canon-strip-html (yayao:render-markdown (%canon-convert-tex s)))))
    (dolist (pair (list (list "&amp;" "&") (list "&lt;" "<") (list "&gt;" ">")
                        (list "&quot;" *canon-dq*) (list "&#39;" "'")
                        (list "&nbsp;" " ") (list "*" "")
                        (list "``" *canon-dq*) (list "''" *canon-dq*)))
      (setq text (%canon-replace-all text (first pair) (second pair))))
    (%canon-normalize-ws text)))

(defparameter *canon-packages* (list :gdl :gwl :geom-base :surf))

(defun canon-collect ()
  "Plists (:string s :symbol sym :where w) for every distinct corpus
docstring needing canonicalization."
  (let ((seen (make-hash-table :test 'equal)) (hits nil))
    (flet ((consider (s sym where)
             (when (and (stringp s) (%canon-target? s) (not (gethash s seen)))
               (setf (gethash s seen) t)
               (push (list :string s :symbol sym :where where) hits))))
      (dolist (pkg *canon-packages*)
        (dolist (entry (yayao:list-symbols pkg))
          (let* ((sym (getf entry :symbol))
                 (full (yayao:describe-symbol sym :include-internal? t)))
            (let ((docplist (getf full :doc)))
              (when (consp docplist)
                (loop for (k v) on docplist by #'cddr
                      do (consider v sym k))))
            (dolist (m (getf full :messages))
              (unless (or (getf m :inherited-from) (getf m :doc-from))
                (consider (getf m :doc) sym (getf m :name))))))
        (do-external-symbols (sym (find-package pkg))
          (consider (documentation sym 'function) sym :function-doc)
          (consider (documentation sym 'variable) sym :variable-doc))))
    (nreverse hits)))

(defparameter *canon-accept-anyway*
  '((gdl::vanilla-mixin* :message-list)
    (geom-base::translate :function-doc))
  "Sites manually inspected and accepted despite a render-text diff --
both differ only by a trailing space before an in-string escaped
quote, introduced by list/span conversion inside DSL section values.")

(defparameter *canon-plan* nil
  "After canon-plan: plist (:convert ((old new sym where)...) :flagged ((sym where reason)...))")

(defun canon-plan ()
  (let ((convert nil) (flagged nil))
    (dolist (hit (canon-collect))
      (let ((old (getf hit :string))
            (sym (getf hit :symbol))
            (where (getf hit :where)))
        (multiple-value-bind (new ok) (canonicalize-docstring old)
          (cond ((not ok)
                 (push (list sym where :unbalanced-markup) flagged))
                ((%canon-target? new)
                 (push (list sym where :residual-markup) flagged))
                ((and (not (equal (%canon-render-text old) (%canon-render-text new)))
                      (not (member (list sym where) *canon-accept-anyway*
                                   :test #'equal)))
                 (push (list sym where :render-text-mismatch) flagged))
                (t (push (list old new sym where) convert))))))
    (setq *canon-plan* (list :convert (nreverse convert) :flagged (nreverse flagged)))
    (list :convertible (length (getf *canon-plan* :convert))
          :flagged (getf *canon-plan* :flagged))))

;; ---------------- source location and rewrite ----------------

(defparameter *canon-source-roots*
  (list "/projects/gendl/base/" "/projects/gendl/gwl/"
        "/projects/gendl/gwl-graphics/"
        "/projects/gendl/geom-base/" "/projects/gendl/surf/"))

(defun %canon-lisp-files ()
  (labels ((walk (dir)
             (append (remove-if-not (lambda (p) (equal (pathname-type p) "lisp"))
                                    (uiop:directory-files dir))
                     (loop for sub in (uiop:subdirectories dir)
                           unless (search "static" (namestring sub))
                           append (walk sub)))))
    (loop for root in *canon-source-roots* append (walk root))))

(defun %canon-source-literal (s)
  "S escaped as it appears inside a source string literal, quotes included."
  (with-output-to-string (o)
    (write-char (code-char 34) o)
    (loop for ch across s
          do (when (or (char= ch (code-char 34)) (char= ch (code-char 92)))
               (write-char (code-char 92) o))
             (write-char ch o))
    (write-char (code-char 34) o)))

(defun %canon-escape-col0-parens (lit)
  "Variant of a source literal with column-0 open parens escaped as
backslash-paren (the old Emacs defun-guard convention).  Reads back
identically."
  (%canon-replace-all lit (format nil "~%(")
                      (concatenate 'string (string #\Newline)
                                   (string (code-char 92)) "(")))

(defun %canon-read-all-forms (text)
  "All forms of TEXT read with *read-eval* nil in a scratch package.
A read error terminates the list with (:%read-error msg)."
  (let ((*read-eval* nil)
        (*package* (or (find-package :canon-scratch)
                       (make-package :canon-scratch :use (list :common-lisp)))))
    (with-input-from-string (s text)
      (let ((eof (list :eof)))
        (loop for f = (handler-case (read s nil eof)
                        (error (e) (list :%read-error (princ-to-string e))))
              until (eq f eof)
              collect f
              when (and (consp f) (eq (first f) :%read-error))
              do (loop-finish))))))

(defun %canon-diff-ok? (a b pairs)
  "T when trees A and B are identical except for string leaves whose
(old new) pairing appears in PAIRS (an equal-hash old->new)."
  (cond ((and (stringp a) (stringp b))
         (or (string= a b) (equal (gethash a pairs) b)))
        ((and (consp a) (consp b))
         (and (%canon-diff-ok? (car a) (car b) pairs)
              (%canon-diff-ok? (cdr a) (cdr b) pairs)))
        ((and (symbolp a) (symbolp b))
         (or (eq a b)
             (and (null (symbol-package a)) (null (symbol-package b))
                  (string= (symbol-name a) (symbol-name b)))))
        ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
         (and (= (length a) (length b))
              (every (lambda (x y) (%canon-diff-ok? x y pairs)) a b)))
        (t (or (eql a b)
               (equal a b)
               (let ((*print-array* t) (*print-level* nil)
                     (*print-length* nil) (*print-circle* t)
                     (*print-readably* nil))
                 (string= (prin1-to-string a) (prin1-to-string b)))))))

(defun canon-apply! (&key dry-run)
  "Rewrite source files per *canon-plan*.  Returns a report plist."
  (assert *canon-plan* () "Run canon-plan first.")
  (let ((pairs (make-hash-table :test 'equal))
        (files-changed nil) (replaced 0) (not-found nil) (verify-failed nil))
    (dolist (entry (getf *canon-plan* :convert))
      (setf (gethash (first entry) pairs) (second entry)))
    (let ((files (mapcar (lambda (p) (cons p (uiop:read-file-string p)))
                         (%canon-lisp-files))))
      ;; locate and rewrite
      (dolist (entry (getf *canon-plan* :convert))
        (destructuring-bind (old new sym where) entry
          (let* ((lit-old (%canon-source-literal old))
                 (lit-new (%canon-source-literal new))
                 (lit-old2 (%canon-escape-col0-parens lit-old))
                 (lit-new2 (%canon-escape-col0-parens lit-new))
                 (found nil))
            (dolist (fc files)
              (cond ((search lit-old (cdr fc))
                     (setq found t)
                     (setf (cdr fc) (%canon-replace-all (cdr fc) lit-old lit-new))
                     (incf replaced)
                     (pushnew (car fc) files-changed :test #'equal))
                    ((search lit-old2 (cdr fc))
                     (setq found t)
                     (setf (cdr fc) (%canon-replace-all (cdr fc) lit-old2 lit-new2))
                     (incf replaced)
                     (pushnew (car fc) files-changed :test #'equal))))
            (unless found (push (list sym where) not-found)))))
      ;; verify and write
      (dolist (fc files)
        (when (member (car fc) files-changed :test #'equal)
          (let ((before (%canon-read-all-forms (uiop:read-file-string (car fc))))
                (after (%canon-read-all-forms (cdr fc))))
            (cond ((not (%canon-diff-ok? before after pairs))
                   (push (namestring (car fc)) verify-failed))
                  ((not dry-run)
                   (with-open-file (out (car fc) :direction :output
                                        :if-exists :supersede
                                        :external-format :utf-8)
                     (write-string (cdr fc) out)))))))
      (list :files-changed (length files-changed)
            :strings-replaced replaced
            :not-found not-found
            :verify-failed verify-failed
            :dry-run dry-run))))
