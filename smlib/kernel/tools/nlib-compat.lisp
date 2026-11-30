;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; nlib-compat.lisp -- generate nlib-compat.cpp from NVIDIA's open-source
;;; SMLib (usd-brep, Apache License 2.0).
;;;
;;; SMLib 10 keeps a few hundred NLib routines in its source that it does
;;; not compile: they sit inside `#if NLIB_UNUSED' (or `#ifdef NLIB_UNUSED')
;;; in source/SMLib/src/NL_*.cpp, and the kernel is built with NLIB_UNUSED
;;; undefined.  The Lisp side still calls some of them.  This program lifts
;;; the ones named in *WANTED*, with whatever they need that the kernel's
;;; library does not export, into one file that is compiled beside the
;;; kernel.
;;;
;;; It reads nothing but the directory it is given, so its output is derived
;;; from that source alone.
;;;
;;; Any ANSI Common Lisp, no libraries:
;;;
;;;   sbcl --non-interactive --load tools/nlib-compat.lisp \
;;;        --eval '(nlib-compat:generate "<usd-brep>/source/SMLib/" "nlib-compat.cpp")'
;;;
;;; or `make nlib-compat' in this file's parent directory.
;;;
;;; What is lifted, starting from *WANTED*:
;;;   - a routine another lifted routine names, when it is itself fenced
;;;     (the kernel's library has every routine that is not);
;;;   - a file-private (static) routine of the same source file that a
;;;     lifted routine names, fenced or not, because nothing outside that
;;;     file can reach it;
;;;   - the file-scope variables and macros (NL_PRIVATE ..., #define ...) of
;;;     the same source file that the lifted text names.
;;; Each source file's share is written in the order it has in that file,
;;; and a macro taken from a file is undefined again at the end of its share.

(defpackage :nlib-compat
  (:use :common-lisp)
  (:export #:generate #:*wanted* #:*fixes*))

(in-package :nlib-compat)

(defparameter *wanted*
  '("N_ApproxArcWithCrv" "N_ApproxConeWithSrf" "N_ApproxRevolvedSrfWithSrf"
    "N_ApproxSphereWithSrf" "N_ApproxTorusWithSrf" "N_BasisSplitLongestSpan"
    "N_BasisSplitNLongestSpans" "N_CreateBoundedCircArc" "N_CreateCubicSemiCircle"
    "N_CreateRuledSrfBetweenCrvAndPt" "N_CreateRuledSrfFromBoundaryCrvs"
    "N_CreateSphere" "N_CreateSweepSrf" "N_CreateTorus" "N_CrvAlign"
    "N_CrvBasisIEval" "N_CrvDegenFromPt" "N_CrvExtendToPt" "N_CrvFromCrvTranslation"
    "N_CrvFuncDegreeElevate" "N_CrvFuncEvalRatBasis" "N_CrvFuncMultiplyConstant"
    "N_CrvFuncSumDiffCrvFunc" "N_CrvGetRatSecondDeriv" "N_CrvInverseKnotInsert"
    "N_CrvRatBasisIEval" "N_CrvRemoveAllKnotsArcLen" "N_CrvShapeBend"
    "N_CrvShapeFlatten" "N_CrvShapeModifyCPts" "N_CrvShapeRemoveKnots"
    "N_CrvShapeWarp" "N_CrvSumDiffVector" "N_FitArcToPts" "N_FitConicToPts"
    "N_FitCrvConics" "N_FitCrvPtsNormals" "N_InvertTangentSrfCrv"
    "N_IsectCrvShapeLineCrv" "N_IsectLinePolygon" "N_NetGetClosestLegIndex"
    "N_PolygonGetClosestLegIndex" "N_PtIsContainedByEPolygon" "N_PtsAreInPolygon"
    "N_PtsAreInPolygonGravityField" "N_SrfBasisIEval" "N_SrfExtendToCrv"
    "N_SrfFuncEvalRatBasis" "N_SrfInsertKnotPt" "N_SrfProjectOntoPlane"
    "N_SrfRatBasisIEval" "N_SrfShapeFlatten" "N_SrfShapeModifyCPts"
    "N_SrfShapePolylineWarp" "N_SrfShapeRegionWarp" "N_SrfShapeRemoveKnots"
    "N_SumDiffSrfVector")
  "The fenced NLib routines the generated file must define: those the Lisp
side (source/calls.lisp) or the C glue (lisp-wrappers.cpp) calls and the
kernel's library does not export.  Take a name out when its last caller
goes.")

(defparameter *fixes* '()
  "Repairs to the fenced source, which NVIDIA does not compile and which has
fallen behind the rest in places.  Each is applied only where its text is
found exactly as given, and each one that touched lifted text is listed in
the generated file's header.  The forms:

  (:line FILE OLD NEW WHY)
      the one line of FILE that reads OLD is read as NEW;
  (:tokens FILE ((OLD . NEW) ...) WHY)
      in routines lifted from FILE, each identifier OLD is written NEW;
  (:text FILE ROUTINE OLD NEW WHY)
      in ROUTINE lifted from FILE, the one occurrence of OLD is written NEW.")

;;;
;;; Reading and writing: bytes, so that the result does not depend on the
;;; Lisp's default encoding.  Each byte is the character of that code.
;;;

(defun read-lines (path)
  "The lines of the file at PATH as a vector of strings, line ends removed."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let* ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8)))
           (count (read-sequence bytes in))
           (lines '())
           (start 0))
      (flet ((take (end)
               (let* ((end (if (and (> end start) (= (aref bytes (1- end)) 13)) (1- end) end))
                      (line (make-string (- end start))))
                 (dotimes (i (- end start))
                   (setf (char line i) (code-char (aref bytes (+ start i)))))
                 (push line lines))))
        (dotimes (i count)
          (when (= (aref bytes i) 10)
            (take i)
            (setq start (1+ i))))
        (when (< start count) (take count)))
      (coerce (nreverse lines) 'simple-vector))))

(defun write-text (path text)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence (map '(vector (unsigned-byte 8)) #'char-code text) out))
  path)

;;;
;;; Small text helpers.
;;;

(defun whitespace-p (char) (member char '(#\Space #\Tab)))

(defun identifier-start-p (char) (or (alpha-char-p char) (char= char #\_)))

(defun identifier-char-p (char) (or (alphanumericp char) (char= char #\_)))

(defun starts-with (prefix string)
  (and (>= (length string) (length prefix))
       (string= prefix string :end2 (length prefix))))

(defun trim (string) (string-trim '(#\Space #\Tab) string))

(defun join-lines (lines)
  (with-output-to-string (out)
    (let ((first t))
      (dolist (line lines)
        (unless first (terpri out))
        (setq first nil)
        (write-string line out)))))

(defun code-only (text)
  "TEXT with its comments and its string and character literals blanked out,
so that a name is looked for in code alone."
  (let ((out (copy-seq text))
        (state :code)
        (n (length text)))
    (do ((i 0 (1+ i))) ((>= i n) out)
      (let ((char (char text i))
            (next (if (< (1+ i) n) (char text (1+ i)) #\Nul)))
        (ecase state
          (:code
           (cond ((and (char= char #\/) (char= next #\*))
                  (setf (char out i) #\Space (char out (1+ i)) #\Space)
                  (incf i)
                  (setq state :block))
                 ((and (char= char #\/) (char= next #\/))
                  (setf (char out i) #\Space)
                  (setq state :line))
                 ((char= char #\") (setq state :string))
                 ((char= char #\') (setq state :char))))
          (:block
           (cond ((and (char= char #\*) (char= next #\/))
                  (setf (char out i) #\Space (char out (1+ i)) #\Space)
                  (incf i)
                  (setq state :code))
                 ((char/= char #\Newline) (setf (char out i) #\Space))))
          (:line
           (if (char= char #\Newline)
               (setq state :code)
               (setf (char out i) #\Space)))
          ((:string :char)
           (cond ((char= char #\\)
                  (setf (char out i) #\Space)
                  (when (< (1+ i) n) (setf (char out (1+ i)) #\Space))
                  (incf i))
                 ((char= char (if (eq state :string) #\" #\'))
                  (setq state :code))
                 ((char/= char #\Newline) (setf (char out i) #\Space)))))))))

(defun map-identifiers (function text)
  "Call FUNCTION on the start and end of each identifier in TEXT, which is
code alone (see CODE-ONLY)."
  (let ((n (length text)) (i 0))
    (do () ((>= i n))
      (let ((char (char text i)))
        (cond ((identifier-start-p char)
               (let ((end (or (position-if-not #'identifier-char-p text :start i) n)))
                 (funcall function i end)
                 (setq i end)))
              ((digit-char-p char)
               ;; a number, with any suffix or exponent letters
               (setq i (or (position-if-not #'(lambda (c) (or (identifier-char-p c) (char= c #\.)))
                                            text :start i)
                           n)))
              (t (incf i)))))))

(defun identifiers (text)
  "The identifiers in TEXT's code, as a table."
  (let ((table (make-hash-table :test #'equal))
        (code (code-only text)))
    (map-identifiers #'(lambda (start end) (setf (gethash (subseq code start end) table) t))
                     code)
    table))

(defun rename-identifiers (text renames)
  "TEXT with each identifier that is a key of the alist RENAMES written as its
value, in code only; the number of identifiers renamed as a second value."
  (let ((code (code-only text))
        (pieces '())
        (last 0)
        (count 0))
    (map-identifiers #'(lambda (start end)
                         (let ((new (cdr (assoc (subseq code start end) renames :test #'string=))))
                           (when new
                             (push (subseq text last start) pieces)
                             (push new pieces)
                             (setq last end)
                             (incf count))))
                     code)
    (push (subseq text last) pieces)
    (values (apply #'concatenate 'string (nreverse pieces)) count)))

(defun count-occurrences (needle text)
  (do ((count 0 (1+ count))
       (at (search needle text) (search needle text :start2 (+ at (length needle)))))
      ((null at) count)))

;;;
;;; A source file: which lines are compiled, where its routines are.
;;;

(defun directive (line)
  "For a preprocessor line, its directive (\"if\", \"endif\" ...) and the rest
of the line; else nil."
  (let ((hash (position-if-not #'whitespace-p line)))
    (when (and hash (char= (char line hash) #\#))
      (let ((start (position-if-not #'whitespace-p line :start (1+ hash))))
        (when start
          (let ((end (or (position-if-not #'alpha-char-p line :start start) (length line))))
            (values (subseq line start end) (trim (subseq line end)))))))))

(defun first-word (string)
  (subseq string 0 (or (position-if-not #'identifier-char-p string) (length string))))

(defun line-states (lines)
  "A vector with one entry a line: :dead inside `#if 0', :fenced inside a
conditional on NLIB_UNUSED, otherwise :live."
  (let ((states (make-array (length lines)))
        (stack '()))
    (dotimes (i (length lines) states)
      (multiple-value-bind (word rest) (directive (aref lines i))
        (cond ((member word '("if" "ifdef" "ifndef") :test #'equal)
               (push (cond ((and (string= word "if") (string= (first-word rest) "0")) :dead)
                           ((and (member word '("if" "ifdef") :test #'equal)
                                 (string= (first-word rest) "NLIB_UNUSED"))
                            :fenced)
                           (t :live))
                     stack))
              ((member word '("else" "elif") :test #'equal)
               ;; the other branch of `#if 0' or of the fence is compiled
               (when stack (setf (first stack) :live)))
              ((equal word "endif") (pop stack))))
      (setf (aref states i)
            (cond ((member :dead stack) :dead)
                  ((member :fenced stack) :fenced)
                  (t :live))))))

(defstruct routine
  name file line end static fenced text)

(defun definition-head (line)
  "If a function definition or prototype can start on LINE, its name, and
whether it is static.  NLib starts each at the left margin with the return
type and the name."
  (when (and (plusp (length line)) (identifier-start-p (char line 0)))
    (let* ((paren (position #\( line))
           (after (and paren (position-if-not #'whitespace-p line :start (1+ paren)))))
      ;; `(*' after the type is a pointer to a function, a variable
      (when (and paren (not (and after (char= (char line after) #\*))))
        (let ((before (subseq line 0 paren)))
          (when (every #'(lambda (char)
                           (or (identifier-char-p char) (whitespace-p char) (char= char #\*)))
                       before)
            (let ((words '()) (start nil))
              (dotimes (i (1+ (length before)))
                (let ((in-word (and (< i (length before))
                                    (identifier-char-p (char before i)))))
                  (cond ((and in-word (null start)) (setq start i))
                        ((and (not in-word) start)
                         (push (subseq before start i) words)
                         (setq start nil)))))
              (setq words (nreverse words))
              (when (and (>= (length words) 2)
                         (not (member (first (last words))
                                      '("if" "while" "for" "switch" "return" "sizeof")
                                      :test #'string=)))
                (values (first (last words))
                        (and (member (first words) '("static" "NL_PRIVATE") :test #'string=)
                             t))))))))))

(defun definition-end (lines start)
  "The index of the line that closes the definition starting at line START
(NLib closes each with a brace at the left margin), or nil if what starts
there is a prototype."
  (let ((opened nil))
    (do ((j start (1+ j))) ((>= j (length lines)) nil)
      (let ((line (aref lines j)))
        (when (and (plusp (length line)) (char= (char line 0) #\}))
          (return (and opened j)))
        (when (find #\{ (code-only line)) (setq opened t))
        (let ((bare (string-right-trim '(#\Space #\Tab) line)))
          (when (and (not opened)
                     (plusp (length bare))
                     (char= (char bare (1- (length bare))) #\;))
            (return nil)))))))

(defun file-routines (file lines states)
  "The routines defined in FILE, in order, leaving out those in `#if 0'.  A
routine is file-private when its definition says static, or when a static
prototype of it stands anywhere in the file: C gives the definition the
linkage of that first declaration."
  (let ((routines '())
        (static-prototypes '())
        (n (length lines)))
    (do ((i 0)) ((>= i n))
      (multiple-value-bind (name static) (definition-head (aref lines i))
        (let ((end (and name (definition-end lines i))))
          (cond (end
                 (unless (eq (aref states i) :dead)
                   (push (make-routine
                          :name name :file file :line i :end end :static static
                          :fenced (eq (aref states i) :fenced)
                          :text (join-lines (coerce (subseq lines i (1+ end)) 'list)))
                         routines))
                 (setq i (1+ end)))
                (t
                 (when (and name static) (push name static-prototypes))
                 (incf i))))))
    (dolist (routine routines)
      (when (member (routine-name routine) static-prototypes :test #'string=)
        (setf (routine-static routine) t)))
    (nreverse routines)))

(defun routine-prototype (routine)
  "A declaration of ROUTINE made from its own definition."
  (let* ((text (routine-text routine))
         (brace (position #\{ (code-only text)))
         (head (string-right-trim '(#\Space #\Tab #\Newline) (subseq text 0 brace))))
    ;; a file-private routine whose definition leaves `static' to its
    ;; prototype in the source file gets it here
    (concatenate 'string
                 (if (and (routine-static routine)
                          (not (starts-with "static" head))
                          (not (starts-with "NL_PRIVATE" head)))
                     "static "
                     "")
                 head ";")))

;;;
;;; File scope: the variables and macros a file's routines share.
;;;

(defstruct item
  names file line end text macro)

(defun declarator-names (declaration)
  "The names declared by DECLARATION, the text of a variable declaration
after its storage class, as in `NL_REAL *u, *v, vs[4] = {0};'."
  (let ((names '())
        (depth 0)
        (start 0)
        (code (code-only declaration)))
    (flet ((take (end)
             (let* ((piece (subseq code start end))
                    (pointer (search "(*" piece))
                    (stop (cond (pointer nil)
                                (t (or (position-if #'(lambda (c) (member c '(#\[ #\=))) piece)
                                       (length piece)))))
                    (name (if pointer
                              (first-word (trim (subseq piece (+ pointer 2))))
                              (let* ((end (position-if #'identifier-char-p piece
                                                       :end stop :from-end t))
                                     (begin (and end
                                                 (position-if-not #'identifier-char-p piece
                                                                  :end (1+ end) :from-end t))))
                                (and end (subseq piece (if begin (1+ begin) 0) (1+ end)))))))
               (when (and name (plusp (length name))) (push name names)))))
      (dotimes (i (length code))
        (case (char code i)
          ((#\( #\{ #\[) (incf depth))
          ((#\) #\} #\]) (decf depth))
          (#\, (when (zerop depth) (take i) (setq start (1+ i))))
          (#\; (when (zerop depth) (take i) (setq start (length code)) (return)))))
      (when (< start (length code)) (take (length code))))
    (nreverse names)))

(defun file-items (file lines states routines)
  "The file-scope variables and macros of FILE, in order: lines at the left
margin, outside every routine, that start NL_PRIVATE ... or #define ... ."
  (let ((inside (make-array (length lines) :initial-element nil))
        (items '())
        (n (length lines)))
    (dolist (routine routines)
      (do ((i (routine-line routine) (1+ i))) ((> i (routine-end routine)))
        (setf (aref inside i) t)))
    (do ((i 0)) ((>= i n) (nreverse items))
      (let ((line (aref lines i)))
        (cond ((or (aref inside i) (eq (aref states i) :dead)
                   (definition-head line)) ; a prototype
               (incf i))
              ((or (starts-with "NL_PRIVATE " line) (starts-with "NL_PRIVATE_TLS " line))
               ;; to the line that ends the declaration
               (let ((end (or (position-if #'(lambda (l) (find #\; (code-only l)))
                                           lines :start i)
                              i)))
                 (let ((text (join-lines (coerce (subseq lines i (1+ end)) 'list))))
                   (push (make-item :names (declarator-names
                                            (subseq text (1+ (position #\Space text))))
                                    :file file :line i :end end :text text)
                         items))
                 (setq i (1+ end))))
              ((and (starts-with "#" line) (equal (directive line) "define"))
               ;; with its continuation lines
               (let ((end i))
                 (do () ((not (and (< end (1- n))
                                   (let ((l (aref lines end)))
                                     (and (plusp (length l))
                                          (char= (char l (1- (length l))) #\\))))))
                   (incf end))
                 (push (make-item :names (list (first-word (nth-value 1 (directive line))))
                                  :file file :line i :end end :macro t
                                  :text (join-lines (coerce (subseq lines i (1+ end)) 'list)))
                       items)
                 (setq i (1+ end))))
              (t (incf i)))))))

;;;
;;; The fixes.
;;;

(defun apply-line-fixes (file lines used)
  "LINES with each :line fix for FILE applied; the fixed line's index is
noted in the table USED under the fix."
  (dolist (fix *fixes* lines)
    (when (and (eq (first fix) :line) (string= (second fix) file))
      (destructuring-bind (old new why) (cddr fix)
        (declare (ignore why))
        (let ((places (loop for i from 0 below (length lines)
                            when (string= (aref lines i) old) collect i)))
          (unless (= (length places) 1)
            (error "~a: the line ~s is there ~d times, not once" file old (length places)))
          (setf (aref lines (first places)) new
                (gethash fix used) (list :line (first places))))))))

(defun fixed-text (routine used)
  "ROUTINE's text with the :tokens and :text fixes for it applied."
  (let ((text (routine-text routine)))
    (dolist (fix *fixes* text)
      (when (string= (second fix) (routine-file routine))
        (ecase (first fix)
          (:line)
          (:tokens
           (multiple-value-bind (new count) (rename-identifiers text (third fix))
             (when (plusp count)
               (setq text new)
               (setf (gethash fix used) (list :count (+ count (or (second (gethash fix used)) 0)))))))
          (:text
           (destructuring-bind (name old new why) (cddr fix)
             (declare (ignore why))
             (when (string= name (routine-name routine))
               (unless (= (count-occurrences old text) 1)
                 (error "~a, ~a: ~s is there ~d times, not once"
                        (routine-file routine) name old (count-occurrences old text)))
               (let ((at (search old text)))
                 (setq text (concatenate 'string (subseq text 0 at) new
                                         (subseq text (+ at (length old)))))
                 (setf (gethash fix used) (list :done)))))))))))

;;;
;;; The whole.
;;;

(defun nlib-files (source-directory)
  "The names of the NL_*.cpp files in SOURCE-DIRECTORY's src/, sorted."
  (sort (mapcar #'file-namestring
                (directory (merge-pathnames "src/NL_*.cpp" source-directory)))
        #'string<))

(defun notice-lines (lines)
  "The comment lines at the head of a source file: its copyright and license notice."
  (let ((end (or (position-if-not #'(lambda (line) (starts-with "//" line)) lines)
                 (length lines))))
    (coerce (subseq lines 0 end) 'list)))

(defun generate (source-directory out-file
                 &key (origin "NVIDIA usd-brep, https://github.com/NVIDIA-Omniverse/usd-brep")
                      (wanted *wanted*))
  "Write OUT-FILE from the SMLib source in SOURCE-DIRECTORY, the directory
that holds src/ and inc/.  ORIGIN names the release, for the header.
Returns the names of the routines written."
  (let ((source-directory (pathname source-directory))
        (lines-of (make-hash-table :test #'equal))
        (routines-of (make-hash-table :test #'equal))
        (items-of (make-hash-table :test #'equal))
        (global (make-hash-table :test #'equal))   ; name -> routine
        (private (make-hash-table :test #'equal))  ; (file . name) -> routine
        (used-fixes (make-hash-table :test #'eq))
        (files (nlib-files source-directory))
        (lifted '())
        (notice nil))
    (when (null files)
      (error "no src/NL_*.cpp under ~a" source-directory))
    (dolist (file files)
      (let* ((lines (apply-line-fixes
                     file (read-lines (merge-pathnames (concatenate 'string "src/" file)
                                                       source-directory))
                     used-fixes))
             (states (line-states lines))
             (routines (file-routines file lines states)))
        (setf (gethash file lines-of) lines
              (gethash file routines-of) routines
              (gethash file items-of) (file-items file lines states routines))
        (dolist (routine routines)
          (if (routine-static routine)
              (setf (gethash (cons file (routine-name routine)) private) routine)
              (unless (gethash (routine-name routine) global)
                (setf (gethash (routine-name routine) global) routine))))))
    ;; the closure
    (let ((stack '()))
      (dolist (name (reverse wanted))
        (let ((routine (gethash name global)))
          (cond ((null routine)
                 (error "~a: no definition found under ~a" name source-directory))
                ((not (routine-fenced routine))
                 (error "~a is not fenced: the kernel's library has it" name))
                (t (push routine stack)))))
      (do () ((null stack))
        (let ((routine (pop stack)))
          (unless (member routine lifted)
            (push routine lifted)
            (setf (routine-text routine) (fixed-text routine used-fixes))
            (let ((names (identifiers (routine-text routine))))
              (maphash #'(lambda (name ignore)
                           (declare (ignore ignore))
                           (let ((same-file (gethash (cons (routine-file routine) name) private))
                                 (other (gethash name global)))
                             (cond (same-file (push same-file stack))
                                   ((and other (routine-fenced other)) (push other stack)))))
                       names))))))
    ;; one share a source file, each in the file's own order
    (let* ((shares '())
           (seen-items (make-hash-table :test #'equal))    ; name -> text
           (seen-private (make-hash-table :test #'equal))  ; name -> file
           (lifted-files (remove-if-not #'(lambda (file)
                                            (find file lifted :key #'routine-file :test #'string=))
                                        files)))
      (dolist (file lifted-files)
        (let* ((routines (sort (remove file lifted :key #'routine-file :test-not #'string=)
                               #'< :key #'routine-line))
               (names (make-hash-table :test #'equal))
               (items '()))
          (unless notice (setq notice (notice-lines (gethash file lines-of))))
          (unless (equal notice (notice-lines (gethash file lines-of)))
            (error "~a carries a different notice from ~a" file (first lifted-files)))
          (dolist (routine routines)
            (when (routine-static routine)
              (let ((before (gethash (routine-name routine) seen-private)))
                (when before
                  (error "static ~a is lifted from both ~a and ~a"
                         (routine-name routine) before file))
                (setf (gethash (routine-name routine) seen-private) file)))
            (maphash #'(lambda (name ignore) (declare (ignore ignore)) (setf (gethash name names) t))
                     (identifiers (routine-text routine))))
          ;; file-scope names the routines use, and what those use in turn
          (do ((changed t)) ((not changed))
            (setq changed nil)
            (dolist (item (gethash file items-of))
              (when (and (not (member item items))
                         (some #'(lambda (name) (gethash name names)) (item-names item)))
                (push item items)
                (setq changed t)
                (maphash #'(lambda (name ignore) (declare (ignore ignore))
                             (setf (gethash name names) t))
                         (identifiers (item-text item))))))
          ;; a variable two files define alike is written once; unlike, refused
          (setq items
                (remove-if #'(lambda (item)
                               (and (not (item-macro item))
                                    (let ((before (gethash (first (item-names item)) seen-items)))
                                      (cond ((null before)
                                             (dolist (name (item-names item))
                                               (setf (gethash name seen-items) (item-text item)))
                                             nil)
                                            ((string= before (item-text item)) t)
                                            (t (error "~a defines ~a unlike an earlier file:~%  ~a~%  ~a"
                                                      file (first (item-names item))
                                                      (item-text item) before))))))
                           (sort items #'< :key #'item-line)))
          (push (list file routines items) shares)))
      (setq shares (nreverse shares))
      ;; which :line fixes reached the output
      (maphash #'(lambda (fix how)
                   (when (eq (first how) :line)
                     (let ((share (assoc (second fix) shares :test #'string=)))
                       (unless (and share
                                    (or (find (second how) (third share) :key #'item-line)
                                        (find-if #'(lambda (routine)
                                                     (<= (routine-line routine) (second how)
                                                         (routine-end routine)))
                                                 (second share))))
                         (remhash fix used-fixes)))))
               used-fixes)
      (let ((count (length lifted))
            (statics (count-if #'routine-static lifted)))
        (write-text
         out-file
         (with-output-to-string (out)
           (format out "~{~a~%~}~%" notice)
           (format out "/* nlib-compat.cpp -- NLib routines that NVIDIA's open-source SMLib 10 keeps in
   its source and does not compile, for the callers that still use them.

   GENERATED by tools/nlib-compat.lisp: do not edit, regenerate.

   Source: ~a,
   source/SMLib/src/NL_*.cpp, under the Apache License, Version 2.0.  Every
   routine here is in that source inside a conditional on NLIB_UNUSED, or is a
   file-private helper of one that is.  The kernel is built with NLIB_UNUSED
   undefined, so its library lacks them; this file is compiled beside the
   kernel, against the kernel's own headers.

   This file is a modified part of that work.  The changes:
     - ~d routines (~d of them file-private) and the file-scope variables and
       macros they use are taken out of ~d source files and put in this one,
       each file's in its own order, inside extern \"C\", after declarations
       made from the routines' own definitions; a macro is undefined again
       after the last routine of its file;~%"
                   origin count statics (length shares))
           (dolist (fix *fixes*)
             (when (gethash fix used-fixes)
               (format out "     - ~a: ~a;~%" (second fix) (first (last fix)))))
           (format out "   and nothing else.  Each routine's text is otherwise as NVIDIA published it. */

#include <nurbs.h>
#include <NL_Globals.h>

extern \"C\" {

")
           (dolist (share shares)
             (dolist (routine (second share))
               (format out "~a~%" (routine-prototype routine))))
           (terpri out)
           (dolist (share shares)
             (destructuring-bind (file routines items) share
               (format out "/* ---- from ~a ---- */~%~%" file)
               (dolist (thing (sort (append (copy-list routines) (copy-list items)) #'<
                                    :key #'(lambda (thing)
                                             (if (routine-p thing) (routine-line thing) (item-line thing)))))
                 (if (routine-p thing)
                     (format out "/* ~a -- ~a, line ~d */~%~a~%~%"
                             (routine-name thing) file (1+ (routine-line thing)) (routine-text thing))
                     (format out "~a~%~%" (item-text thing))))
               (dolist (item items)
                 (when (item-macro item)
                   (format out "#undef ~a~%" (first (item-names item)))))
               (when (some #'item-macro items) (terpri out))))
           (format out "} /* extern \"C\" */~%")))
        (format t "~&~a: ~d routines (~d static) from ~d files; fixes applied: ~d~%"
                out-file count statics (length shares) (hash-table-count used-fixes))
        (sort (mapcar #'routine-name lifted) #'string<)))))
