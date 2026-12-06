;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :surf)


;;
;; FLAG -- remove this package definition and move all low-level stuff to smlib layer. 
;;
(eval-when (:compile-toplevel :load-toplevel :execute) (defpackage :smlib (:use)))


(define-format nurbs (base-format)
  :slots ((assembly? nil)
	  (%assembly% nil)
	  ;; the kernel writing an assembly file; see ASSEMBLY-WRITING-KERNEL
	  (%kernel% nil)))

(defun plist-objects (entity-plist)
  "The objects of ENTITY-PLIST, a writer's plist of lists of objects by kind."
  (loop for (nil objects) on entity-plist by #'cddr append objects))

(defun check-step-assembly-writer (kernel)
  "The error no-file-translator, which says KERNEL has no STEP translator, unless the process has
the function the step format writes an assembly with.  That function comes
with a kernel's STEP translator; without it the assembly output would stop
on an undefined function, or on the first assembly operation the kernel
lacks, and neither says what is missing."
  (unless (fboundp 'smlib::write-hw-file-assembly)
    (error 'no-file-translator :format :step :kernel kernel :assembly? t)))

(defun assembly-writing-kernel (&optional root)
  "The geometry kernel writing the assembly file under way.  It is chosen
once, by writing-kernel from the leaves of ROOT, the object the output
starts at, and kept in the format; later calls answer the kept one.  With
no ROOT and none kept, the global kernel.  When the file is a STEP file
and the process has nothing to write one with, choosing the kernel is
where the error comes, before any assembly is built."
  (or (format-slot %kernel%)
      (let ((kernel (writing-kernel (and root (the-object root leaves)))))
        (when (typep *%format%* 'step) (check-step-assembly-writer kernel))
        (set-format-slot %kernel% kernel)
        kernel)))


(define-format stl (nurbs)
  :slots ((tolerance nil) (breps-format :brep) 
          (units *output-units-default*) 
          (units-scale 1) 
          (analytic-curves? t)
          (objects nil))
  
  :functions
  ((objects-output
    ()
    (format *stream* "solid STL file created by Genworks GDL~%")
  
    (with-format-slots (objects)
        (dolist (object objects)
          (let ((buffer-file (namestring (glisp:temporary-file :extension "stl"))))
            (multiple-value-bind (result error)
                (ignore-errors (the-object object (write-stl-file buffer-file)))
              (declare (ignore result))
              (if (typep error 'error)
		  (warn "Could not write STL output for ~s (~s), skipping (error was ~a)..." 
			object (the-object object root-path) error)
                (progn
                  (with-open-file (in buffer-file)
                    (do ((line (read-line in nil nil) (read-line in nil nil)))
                        ((null line))
                      (unless (or (search "solid" line)
                                  (search "endsolid" line))
                        (write-string line *stream*)
                        (format *stream* "~%"))))
                  (delete-file buffer-file))))))
        
        (format *stream* "endsolid STL file created by Genworks GDL")))
   
   
   (finalize-output
    ()
    (write-env (objects-output))
    ;;(write-env (newline-out))
    )))
   
   
  
  
  

(define-format iges (nurbs)

  :slots ((tolerance nil) (breps-format :breps) (units *output-units-default*) (units-scale 1) (analytic-curves? t)
          (objects nil))

  :functions
  ((objects-output
    ()
    (with-format-slots (tolerance breps-format units units-scale analytic-curves? objects)
      (let ((leaves (reverse (ensure-list objects))))
        (let (entity-plist)
          (dolist (leaf leaves)
            
            (cond ((or (typep leaf 'trimmed-surface)(typep leaf 'face)) 
                   (push leaf (getf entity-plist :trimmed-surfaces)))
                  ((and (typep leaf 'brep) (member breps-format '(:surfaces :trimmed-surfaces)))
                   (push leaf (getf entity-plist :trimmed-surfaces)))
                  ((typep leaf 'surface) (push leaf (getf entity-plist :surfaces)))
                  ((typep leaf 'curve) (push leaf (getf entity-plist :curves)))
                  ((typep leaf 'point) (push leaf (getf entity-plist :points)))
                  ((and (typep leaf 'brep) (member breps-format '(:breps :solids))) 
                   (push leaf (getf entity-plist :solids)))
                  (t (let ((nurbs-reps (ensure-list (write-the-object leaf nurbs-reps))))
                       (dolist (nurbs nurbs-reps) 
                         (cond ((typep nurbs 'surface) (push nurbs (getf entity-plist :surfaces)))
                               ((typep nurbs 'curve) (push nurbs (getf entity-plist :curves)))
                               ((typep nurbs 'point) (push nurbs (getf entity-plist :points)))
                               (t (error "~s is an unrecognized NURBS representation.~%" nurbs))))))))
          (setq entity-plist (list :points (nreverse (getf entity-plist :points))
                                   :curves (nreverse (getf entity-plist :curves))
                                   :surfaces (nreverse (getf entity-plist :surfaces))
                                   :trimmed-surfaces (nreverse (getf entity-plist :trimmed-surfaces))
                                   :solids (nreverse (getf entity-plist :solids))))

          
          (let ((buffer-file (namestring (glisp:temporary-file))))
            (apply #'write-iges-file* (writing-kernel (plist-objects entity-plist)) buffer-file 
                   :quiet? t :units units :units-scale units-scale :tolerance tolerance 
                   :write-analytic-curves? analytic-curves? entity-plist)
            (let ((buffer (make-string 4096)))
              ;; the kernel writes ASCII; copy it as characters, which every Lisp's
                ;; character stream takes (an octet vector on a character stream
                ;; passes on Allegro only)
                (with-open-file (in buffer-file)
                (do ((count (read-sequence buffer in) (read-sequence buffer in)))
                    ((<= count 0))
                  (write-sequence buffer *stream* :end count))))
            (delete-file buffer-file))))))

   (finalize-output
    ()
    (write-env (objects-output))
    ;;(write-env (a "%Finalized Output"))
    (write-env (newline-out)))))

;;
;; STEP products that say what they are (assembly mode)
;;
;; The kernel's STEP writer names each product and colors it, and stops
;; there: it has no entities for attributes.  So what a part says about
;; itself is added to the file here, as text, once the writer is done.
;; While the nurbs lens builds the assembly (views.lisp) it names every
;; product with a token (STEP-PRODUCT-NAME) and keeps the GDL object
;; beside it in the format's %products% slot.  STEP-FINISH-ASSEMBLY-TEXT
;; then gives each token's PRODUCT the part's own id, name and
;; description, hangs the part's attributes on its PRODUCT_DEFINITION as
;; user defined attributes in the CAx-IF manner (a property definition
;; whose representation holds one DESCRIPTIVE_REPRESENTATION_ITEM per
;; name and value), and corrects two things the assembly writer gets
;; wrong: it declares every length in meters whatever the model's units,
;; and writes the radian without its PLANE_ANGLE_UNIT part.  A part used
;; more than once under one explicit part number is written once, as one
;; PRODUCT placed at each of its occurrences (STEP-MERGE-REUSED-PARTS).
;;
;; An object gives its metadata through optional messages, each read only
;; when the object's type defines it:
;;
;;   step-attributes   a plist or an alist of names and values: the part's
;;                     user defined attributes.  A name is a string, kept
;;                     as written, or a symbol, written in lower case.
;;   step-part-number  the PRODUCT's id (by default its name).
;;   step-description  the PRODUCT's description.
;;
;; The format's include-inputs? slot adds each product object's own input
;; slots, those its define-object declares, as attributes too, so a part
;; carries the parameters it was generated from.  parts-as-products?
;; makes every solid a product of its own, so that a leaf part has a
;; PRODUCT_DEFINITION to carry its attributes; otherwise only objects
;; with children become products.
;;

(defparameter *step-product-token-prefix* "gdl-step-product-"
  "Names a product while the kernel writes the file; replaced in the finished text.")

(defparameter *step-uda-general-property-name* "user defined attributes"
  "The GENERAL_PROPERTY name that marks a property definition as a set of
user defined attributes (CAx-IF recommended practice).")

(defparameter *step-length-units*
  '((:meters :si nil) (:millimeters :si ".MILLI.") (:centimeters :si ".CENTI.")
    (:kilometers :si ".KILO.") (:microns :si ".MICRO.")
    (:inches :conversion "INCH" 0.0254d0) (:feet :conversion "FOOT" 0.3048d0)
    (:mils :conversion "MIL" 2.54d-5) (:miles :conversion "MILE" 1609.344d0)
    (:microinches :conversion "MICROINCH" 2.54d-8)
    (:no-units-specified :none))
  "How each of the kernel's length units is declared in STEP: an SI unit
with its prefix, a unit converted from the meter by a factor, or, for
:no-units-specified, left as the kernel wrote it.")

(defparameter *p21-whitespace* '(#\Space #\Tab #\Newline #\Return #\Linefeed))


(defun step-product-name (object)
  "The name to give the product made for OBJECT: a token, recorded in the
format's %products% slot, when a step format is writing, else OBJECT's
display name."
  (if (typep *%format%* 'step)
      (let* ((products (format-slot %products%))
             (token (format nil "~a~d" *step-product-token-prefix* (length products))))
        (set-format-slot %products% (cons (cons token object) products))
        token)
      (the-object object strings-for-display)))


(defun step-add-brep (assembly-instance object native-brep)
  "Add NATIVE-BREP, which is OBJECT's, to ASSEMBLY-INSTANCE, named and
colored as OBJECT is: in a product of its own under ASSEMBLY-INSTANCE when
a step format is writing parts as products."
  (let* ((color (lookup-color (getf (the-object object display-controls) :color)))
         (own-product? (and (typep *%format%* 'step) (format-slot parts-as-products?)))
         (target (if own-product?
                     (make-tx-assembly-instance (assembly-writing-kernel) :name (step-product-name object))
                     assembly-instance)))
    (tx-assembly-add-brep (assembly-writing-kernel) target native-brep
                          :name (the-object object strings-for-display)
                          :red (get-x color) :green (get-y color) :blue (get-z color))
    (when own-product?
      (tx-assembly-add-subassembly (assembly-writing-kernel) assembly-instance target))))


(defun step-object-message (object message)
  "OBJECT's MESSAGE when OBJECT's type defines it, else nil."
  (when (member message (the-object object (message-list)))
    (the-object object (evaluate message))))


(defun step-attribute-name (name)
  (if (symbolp name) (string-downcase (symbol-name name)) (princ-to-string name)))


(defun step-attribute-text (value)
  "VALUE as the text of an attribute: strings as they are, symbols in lower
case, t and nil as true and false, numbers as Lisp reads them back without
a float exponent marker, sequences as their elements separated by spaces."
  (typecase value
    (string value)
    (null "false")
    ((eql t) "true")
    (symbol (string-downcase (symbol-name value)))
    (integer (princ-to-string value))
    (rational (step-attribute-text (float value 1d0)))
    (float (let ((*read-default-float-format* (type-of value)))
             (princ-to-string value)))
    (sequence (format nil "~{~a~^ ~}" (map 'list #'step-attribute-text value)))
    (t (princ-to-string value))))


(defun step-attribute-value-p (value)
  "True when VALUE reads well as an attribute: numbers, strings, symbols,
and lists or vectors of those (a point, a list of keywords)."
  (flet ((plain-p (v) (typep v '(or number string symbol))))
    (or (plain-p value)
        (and (listp value) (every #'plain-p value))
        (and (vectorp value) (every #'plain-p value)))))


(defparameter *step-input-categories*
  '(:required-input-slots :optional-input-slots :settable-optional-input-slots
    :defaulted-input-slots :settable-defaulted-input-slots))

(defparameter *step-metadata-messages* '(:step-attributes :step-part-number :step-description))


(defun step-attribute-pairs (object include-inputs?)
  "OBJECT's user defined attributes, a list of (name . text): its
step-attributes, then, with INCLUDE-INPUTS?, the input slots its own
define-object declares, each name once."
  (let* ((given (step-object-message object :step-attributes))
         (pairs (if (consp (first given))
                    (mapcar #'(lambda(pair) (cons (step-attribute-name (car pair)) (cdr pair))) given)
                    (loop for (name value) on given by #'cddr
                          collect (cons (step-attribute-name name) value)))))
    (when include-inputs?
      (dolist (category *step-input-categories*)
        (dolist (slot (the-object object (message-list :category category :message-type :local)))
          (let ((name (step-attribute-name slot)))
            (unless (or (member slot *step-metadata-messages*)
                        (assoc name pairs :test #'string=))
              (let ((value (the-object object (evaluate slot))))
                (when (step-attribute-value-p value)
                  (setq pairs (append pairs (list (cons name value)))))))))))
    (mapcar #'(lambda(pair) (cons (car pair) (step-attribute-text (cdr pair)))) pairs)))


(defun step-object-frame (object)
  "OBJECT's placement as (origin x-axis z-axis), each a list of three
numbers in the model's coordinates, or nil for an object without one."
  (when (typep object 'base-object)
    (flet ((triple (v) (list (get-x v) (get-y v) (get-z v))))
      (list (triple (the-object object center))
            (triple (the-object object (face-normal-vector :right)))
            (triple (the-object object (face-normal-vector :top)))))))


(defun step-product-records (products include-inputs?)
  "The plists STEP-FINISH-ASSEMBLY-TEXT takes, one for each (token . object)
of PRODUCTS, the root first.  A part number the object gives
(step-part-number) is used as it is, and marked :explicit-id? so that
parts sharing it can be merged; an id that is only the display name is
made distinct, since parts that merely share a name are different parts."
  (let ((used (make-hash-table :test #'equal)))
    (mapcar #'(lambda(entry)
                (destructuring-bind (token . object) entry
                  (let* ((name (step-attribute-text (the-object object strings-for-display)))
                         (explicit (step-object-message object :step-part-number))
                         (id (if explicit
                                 (step-attribute-text explicit)
                                 (do ((candidate name (format nil "~a (~d)" name n))
                                      (n 2 (1+ n)))
                                     ((not (gethash candidate used)) candidate)))))
                    (setf (gethash id used) t)
                    (list :token token :name name :id id :explicit-id? (and explicit t)
                          :description (let ((text (step-object-message object :step-description)))
                                         (if text (step-attribute-text text) ""))
                          :attributes (step-attribute-pairs object include-inputs?)
                          :frame (step-object-frame object)
                          :volume (when (and explicit (typep object 'brep))
                                    (handler-case (the-object object volume)
                                      (error () nil)))))))
            (reverse products))))


;;
;; Part 21 text: just enough of it to edit what the kernel wrote.
;;

(defun p21-string (text)
  "TEXT as a Part 21 string literal, quotes included."
  (with-output-to-string (out)
    (write-char #\' out)
    (loop for ch across text
          for code = (char-code ch)
          do (cond ((char= ch #\') (write-string "''" out))
                   ((char= ch #\\) (write-string "\\\\" out))
                   ((<= 32 code 126) (write-char ch out))
                   ;; Part 21 hex digits are upper case; ~X follows the
                   ;; printer, which writes them in lower case on some Lisps
                   ((< code #x10000)
                    (format out "\\X2\\~a\\X0\\" (string-upcase (format nil "~4,'0X" code))))
                   (t (format out "\\X4\\~a\\X0\\" (string-upcase (format nil "~8,'0X" code))))))
    (write-char #\' out)))


(defun p21-real (number)
  "NUMBER as a Part 21 REAL: a decimal point, and an upper-case E if any."
  (let ((text (let ((*read-default-float-format* 'double-float))
                (string-upcase (princ-to-string (float number 1d0))))))
    (if (find #\. text) text (concatenate 'string text ".0"))))


(defun p21-excerpt (text start)
  (let ((end (min (length text) (+ start 100))))
    (concatenate 'string (subseq text start end) (if (< end (length text)) "..." ""))))


(defun p21-records (text start end)
  "The records of TEXT from START to END: each statement up to its
semicolon, outside string literals, trimmed and without the semicolon.
Text that does not split cleanly is an error naming where it goes wrong,
never a shorter list: a string literal left open (an apostrophe the
writer did not double) would otherwise swallow every record after it."
  (let ((records nil) (in-string? nil) (string-start nil) (from start))
    (loop for i from start below end
          for ch = (char text i)
          do (cond ((char= ch #\')
                    (setq in-string? (not in-string?))
                    (when in-string? (setq string-start i)))
                   ((and (char= ch #\;) (not in-string?))
                    (let ((record (string-trim *p21-whitespace* (subseq text from i))))
                      (when (plusp (length record)) (push record records)))
                    (setq from (1+ i)))))
    (when in-string?
      (error "STEP text: the string literal opened at character ~d is never closed, ~
so nothing from this record on can be read: ~s"
             string-start (p21-excerpt text from)))
    (unless (zerop (length (string-trim *p21-whitespace* (subseq text from end))))
      (error "STEP text: a record has no closing semicolon: ~s" (p21-excerpt text from)))
    (nreverse records)))


(defun p21-entity-name (body)
  "The entity name a simple instance BODY starts with, nil for a complex one."
  (unless (char= (char body 0) #\()
    (string-trim *p21-whitespace* (subseq body 0 (position #\( body)))))


(defun p21-arguments (body)
  "The top-level arguments of the simple instance BODY, as text."
  (let ((open (position #\( body)) (depth 0) (in-string? nil) (from nil) (args nil))
    (setq from (1+ open))
    (loop for i from open below (length body)
          for ch = (char body i)
          do (cond ((char= ch #\') (setq in-string? (not in-string?)))
                   (in-string?)
                   ((char= ch #\() (incf depth))
                   ((char= ch #\))
                    (decf depth)
                    (when (zerop depth)
                      (push (string-trim *p21-whitespace* (subseq body from i)) args)
                      (return)))
                   ((and (char= ch #\,) (= depth 1))
                    (push (string-trim *p21-whitespace* (subseq body from i)) args)
                    (setq from (1+ i)))))
    (nreverse args)))


(defun p21-reference-id (arg)
  "The instance number of a reference argument such as #12, else nil."
  (when (and (plusp (length arg)) (char= (char arg 0) #\#))
    (parse-integer arg :start 1 :junk-allowed t)))


(defun p21-replace-references (body map)
  "BODY with each reference #N, outside string literals, for which the
hash table MAP has an instance number, made a reference to that one."
  (if (not (find #\# body))
      body
      (let ((in-string? nil))
        (with-output-to-string (out)
          (do ((i 0)) ((>= i (length body)))
            (let ((ch (char body i)))
              (cond ((char= ch #\')
                     (setq in-string? (not in-string?)) (write-char ch out) (incf i))
                    ((and (not in-string?) (char= ch #\#))
                     (let ((end (or (position-if-not #'digit-char-p body :start (1+ i)) (length body))))
                       (let* ((old (when (> end (1+ i)) (parse-integer body :start (1+ i) :end end)))
                              (new (when old (gethash old map))))
                         (write-char #\# out)
                         (format out "~d" (or new old ""))
                         (setq i end))))
                    (t (write-char ch out) (incf i)))))))))


(defun p21-replace-all (text old new)
  (with-output-to-string (out)
    (do ((start 0) (hit (search old text) (search old text :start2 start)))
        ((null hit) (write-string text out :start start))
      (write-string text out :start start :end hit)
      (write-string new out)
      (setq start (+ hit (length old))))))


(defun p21-references (body)
  "The instance numbers BODY refers to, outside string literals, in order."
  (let ((refs nil) (in-string? nil) (i 0) (n (length body)))
    (loop while (< i n)
          do (let ((ch (char body i)))
               (cond ((char= ch #\') (setq in-string? (not in-string?)) (incf i))
                     ((and (not in-string?) (char= ch #\#))
                      (let ((end (or (position-if-not #'digit-char-p body :start (1+ i)) n)))
                        (when (> end (1+ i)) (push (parse-integer body :start (1+ i) :end end) refs))
                        (setq i (max end (1+ i)))))
                     (t (incf i)))))
    (nreverse refs)))


(defun p21-compact (body)
  "BODY without the whitespace outside its string literals."
  (let ((in-string? nil))
    (with-output-to-string (out)
      (loop for ch across body
            do (cond ((char= ch #\') (setq in-string? (not in-string?)) (write-char ch out))
                     ((and (not in-string?) (member ch *p21-whitespace*)))
                     (t (write-char ch out)))))))


(defun p21-matching-paren (text open)
  (let ((depth 0) (in-string? nil))
    (loop for i from open below (length text)
          for ch = (char text i)
          do (cond ((char= ch #\') (setq in-string? (not in-string?)))
                   (in-string?)
                   ((char= ch #\() (incf depth))
                   ((char= ch #\))
                    (decf depth)
                    (when (zerop depth) (return-from p21-matching-paren i)))))
    (error "STEP text: unbalanced parentheses in ~s" (p21-excerpt text 0))))


(defun p21-complex-parts (body)
  "The partial entities of the complex instance BODY, a list of (NAME .
ARGUMENTS), ARGUMENTS the text inside that part's parentheses.  Spacing
outside string literals is dropped, so a part is matched by what it is,
not by how the writer spaced it."
  (let* ((text (p21-compact body)) (i 1) (n (length text)) (parts nil))
    (loop
      (when (or (>= i n) (char= (char text i) #\))) (return (nreverse parts)))
      (let* ((open (or (position #\( text :start i)
                       (error "STEP text: a part without arguments in ~s" (p21-excerpt text 0))))
             (close (p21-matching-paren text open)))
        (push (cons (subseq text i open) (subseq text (1+ open) close)) parts)
        (setq i (1+ close))))))


(defun p21-complex-text (parts)
  "A complex instance made of PARTS, (NAME . ARGUMENTS), in the
alphabetical order Part 21 requires."
  (format nil "(~{~%   ~a~}~%)"
          (mapcar #'(lambda(part) (format nil "~a (~a)" (car part) (cdr part)))
                  (sort (copy-list parts) #'string< :key #'car))))


(defun p21-part (parts name) (assoc name parts :test #'string=))


(defun step-meter-length-unit-p (body)
  "True when BODY is the kernel's meter: a complex LENGTH_UNIT that is the
SI meter, however it is spaced."
  (and (null (p21-entity-name body))
       (let ((parts (p21-complex-parts body)))
         (and (p21-part parts "LENGTH_UNIT")
              (equal (cdr (p21-part parts "SI_UNIT")) "$,.METRE.")
              (not (p21-part parts "CONVERSION_BASED_UNIT"))))))


(defun step-bare-radian-p (body)
  "True when BODY is the SI radian written without its PLANE_ANGLE_UNIT part."
  (and (null (p21-entity-name body))
       (let ((parts (p21-complex-parts body)))
         (and (p21-part parts "NAMED_UNIT")
              (equal (cdr (p21-part parts "SI_UNIT")) "$,.RADIAN.")
              (not (p21-part parts "PLANE_ANGLE_UNIT"))))))


(defun p21-without-references (body deleted)
  "BODY with every reference to an id DELETED (a hash table) dropped from
the aggregates it is listed in.  The second value is true when BODY must
be deleted too: it is a complex instance that refers to a deleted one, it
refers to one outside an aggregate, or one of its aggregates is left empty."
  (let ((name (p21-entity-name body)))
    (if (null name)
        (values body t)
        (let* ((delete? nil)
               (gone-p #'(lambda(arg) (let ((id (p21-reference-id arg))) (and id (gethash id deleted)))))
               (args (mapcar #'(lambda(arg)
                                 (cond ((funcall gone-p arg) (setq delete? t) arg)
                                       ((and (plusp (length arg)) (char= (char arg 0) #\())
                                        (let* ((members (p21-arguments (concatenate 'string "L" arg)))
                                               (kept (remove-if gone-p members)))
                                          (when (and (find-if gone-p members) (null kept)) (setq delete? t))
                                          (when (some #'(lambda(member)
                                                          (some #'(lambda(id) (gethash id deleted))
                                                                (p21-references member)))
                                                      kept)
                                            (setq delete? t))
                                          (format nil "(~{~a~^, ~})" kept)))
                                       ((some #'(lambda(id) (gethash id deleted)) (p21-references arg))
                                        (setq delete? t) arg)
                                       (t arg)))
                             (p21-arguments body))))
          (values (format nil "~a (~{~a~^, ~})" name args) delete?)))))


(defun p21-delete-records (records seeds referenced)
  "RECORDS, (id . body) conses, without the ids SEEDS and what goes with
them: a record that refers to a deleted one is deleted, or loses it from an
aggregate (P21-WITHOUT-REFERENCES); and a record REFERENCED (a hash table
of ids something referred to before the edit) that nothing remaining refers
to is deleted.  The remaining bodies are edited in place."
  (let ((cells (make-hash-table)) (referrers (make-hash-table))
        (deleted (make-hash-table)) (queue (copy-list seeds)))
    (dolist (record records)
      (setf (gethash (car record) cells) record)
      (dolist (ref (remove-duplicates (p21-references (cdr record))))
        (push (car record) (gethash ref referrers))))
    (loop while queue
          do (let ((id (pop queue)))
               (unless (gethash id deleted)
                 (setf (gethash id deleted) t)
                 (dolist (referrer (gethash id referrers))
                   (let ((cell (gethash referrer cells)))
                     (unless (or (null cell) (gethash referrer deleted))
                       (multiple-value-bind (body delete?) (p21-without-references (cdr cell) deleted)
                         (if delete? (push referrer queue) (setf (cdr cell) body)))))))))
    (let ((alive (make-hash-table)) (changed? t))
      (dolist (record records)
        (unless (gethash (car record) deleted)
          (dolist (ref (remove-duplicates (p21-references (cdr record))))
            (incf (gethash ref alive 0)))))
      (loop while changed?
            do (setq changed? nil)
               (dolist (record records)
                 (let ((id (car record)))
                   (when (and (not (gethash id deleted)) (gethash id referenced)
                              (zerop (gethash id alive 0)))
                     (setf (gethash id deleted) t changed? t)
                     (dolist (ref (remove-duplicates (p21-references (cdr record))))
                       (decf (gethash ref alive 0))))))))
    (remove-if #'(lambda(record) (gethash (car record) deleted)) records)))


;;
;; Rigid placements, (rows . origin): three rows of a rotation whose
;; columns are the placement's x, y and z axes, and its origin.
;;

(defun rigid-apply (rotation vector)
  (mapcar #'(lambda(row) (reduce #'+ (mapcar #'* row vector))) rotation))

(defun rigid-compose (a b)
  "The placement that applies B, then A."
  (destructuring-bind (ra . ta) a
    (destructuring-bind (rb . tb) b
      (cons (mapcar #'(lambda(row)
                        (loop for j below 3
                              collect (loop for k below 3 sum (* (nth k row) (nth j (nth k rb))))))
                    ra)
            (mapcar #'+ (rigid-apply ra tb) ta)))))

(defun rigid-inverse (a)
  (destructuring-bind (r . tr) a
    (let ((transposed (loop for j below 3 collect (mapcar #'(lambda(row) (nth j row)) r))))
      (cons transposed (mapcar #'- (rigid-apply transposed tr))))))

(defun rigid-from-axes (origin z-axis x-axis)
  "The placement at ORIGIN with axes Z-AXIS and X-AXIS, as AXIS2_PLACEMENT_3D
reads them: Z-AXIS normalized, X-AXIS made perpendicular to it."
  (flet ((unit (v) (let ((len (sqrt (reduce #'+ (mapcar #'* v v))))) (mapcar #'(lambda(c) (/ c len)) v)))
         (cross (a b) (list (- (* (second a) (third b)) (* (third a) (second b)))
                            (- (* (third a) (first b)) (* (first a) (third b)))
                            (- (* (first a) (second b)) (* (second a) (first b))))))
    (let* ((z (unit z-axis))
           (x (unit (let ((d (reduce #'+ (mapcar #'* x-axis z))))
                      (mapcar #'(lambda(xc zc) (- xc (* d zc))) x-axis z))))
           (y (cross z x)))
      (cons (loop for i below 3 collect (list (nth i x) (nth i y) (nth i z)))
            origin))))

(defun p21-number-list (arg)
  "The numbers of a Part 21 list such as (0., 1.5, -2.E-3), as double floats."
  (let ((*read-default-float-format* 'double-float) (*read-eval* nil))
    (mapcar #'(lambda(item) (float (read-from-string item) 1d0))
            (p21-arguments (concatenate 'string "L" arg)))))

(defun p21-placement (cells id)
  "The AXIS2_PLACEMENT_3D numbered ID, a rigid placement, or nil."
  (let ((body (cdr (gethash id cells))))
    (when (and body (equal (p21-entity-name body) "AXIS2_PLACEMENT_3D"))
      (flet ((triple (arg default)
               (let ((ref (p21-reference-id arg)))
                 (if ref (p21-number-list (second (p21-arguments (cdr (gethash ref cells))))) default))))
        (let ((args (p21-arguments body)))
          (rigid-from-axes (triple (second args) nil)
                           (triple (third args) '(0d0 0d0 1d0))
                           (triple (fourth args) '(1d0 0d0 0d0))))))))

(defun p21-coordinate (number)
  (p21-real (if (< (abs number) 1d-12) 0d0 number)))


(defun step-merge-reused-parts (records product-of add)
  "RECORDS with each leaf product that shares an explicit part number with
an earlier one merged into it: its occurrence refers to the first part's
PRODUCT_DEFINITION and shape, placed where this part stands, and its own
product, shape and geometry are deleted.  PRODUCT-OF maps a PRODUCT's id
to its plist from STEP-PRODUCT-RECORDS; ADD makes a new record from a body
and returns its id.  The kernel writes every part's geometry where it
stands in the model, so the placement of an occurrence is the rigid motion
from the first part's frame to its own (:frame), applied on top of the
placement the kernel gave it.  A part that cannot be merged (no frame, a
different volume, not one plain occurrence) is warned about and written as
a product of its own."
  (let ((cells (make-hash-table)) (referenced (make-hash-table))
        (formation-product (make-hash-table)) (definition-formation (make-hash-table))
        (shape-of-definition (make-hash-table)) (shape-of-occurrence (make-hash-table))
        (representation-of-shape (make-hash-table)) (relation-of-shape (make-hash-table))
        (parents (make-hash-table)) (occurrences-of (make-hash-table))
        (breps-of-representation (make-hash-table)) (definitions nil))
    (dolist (record records)
      (setf (gethash (car record) cells) record)
      (dolist (ref (p21-references (cdr record))) (setf (gethash ref referenced) t)))
    (dolist (record records)
      (destructuring-bind (id . body) record
        (let* ((name (p21-entity-name body)) (args (and name (p21-arguments body))))
          (cond ((null name))
                ((eql 0 (search "PRODUCT_DEFINITION_FORMATION" name))
                 (setf (gethash id formation-product) (p21-reference-id (third args))))
                ((equal name "PRODUCT_DEFINITION")
                 (setf (gethash id definition-formation) (p21-reference-id (third args)))
                 (push id definitions))
                ((equal name "PRODUCT_DEFINITION_SHAPE")
                 (let ((of (p21-reference-id (third args))))
                   (setf (gethash of shape-of-definition) id (gethash of shape-of-occurrence) id)))
                ((equal name "SHAPE_DEFINITION_REPRESENTATION")
                 (setf (gethash (p21-reference-id (first args)) representation-of-shape)
                       (p21-reference-id (second args))))
                ((equal name "CONTEXT_DEPENDENT_SHAPE_REPRESENTATION")
                 (setf (gethash (p21-reference-id (second args)) relation-of-shape)
                       (p21-reference-id (first args))))
                ((equal name "NEXT_ASSEMBLY_USAGE_OCCURRENCE")
                 (setf (gethash (p21-reference-id (fourth args)) parents) t)
                 (push id (gethash (p21-reference-id (fifth args)) occurrences-of)))
                ((equal name "SHAPE_REPRESENTATION_RELATIONSHIP")
                 (let ((brep-representation (cdr (gethash (p21-reference-id (fourth args)) cells))))
                   (when brep-representation
                     (setf (gethash (p21-reference-id (third args)) breps-of-representation)
                           (p21-references (second (p21-arguments brep-representation)))))))))))
    (let ((groups nil) (seeds nil))
      ;; leaf definitions whose product carries an explicit part number, by part number
      (dolist (definition (reverse definitions))
        (let* ((product-id (gethash (gethash definition definition-formation) formation-product))
               (product (gethash product-id product-of)))
          (when (and product (getf product :explicit-id?) (not (gethash definition parents)))
            (let ((group (assoc (getf product :id) groups :test #'string=)))
              (if group
                  (nconc group (list (list definition product-id product)))
                  (push (list (getf product :id) (list definition product-id product)) groups))))))
      (dolist (group (reverse groups))
        (destructuring-bind (part-number first-member &rest others) group
          ;; each member merges into the first earlier one of the same volume; a
          ;; member of another volume starts a shape of its own, said once
          (let ((keepers (list first-member)))
            (dolist (other others)
              (destructuring-bind (definition product-id product) other
                (let ((keeper (find-if #'(lambda(keeper)
                                           (let ((v (getf product :volume)) (v0 (getf (third keeper) :volume)))
                                             (or (not (numberp v)) (not (numberp v0))
                                                 (<= (abs (- v v0)) (* 1d-4 (max 1d0 (abs v0)))))))
                                       keepers)))
                  (if (null keeper)
                      (progn
                        (warn "STEP: ~a shares part number ~s with ~a, but its volume ~,6f differs from ~,6f; ~
written as a part of its own, so two different PRODUCTs carry that part number."
                              (getf product :name) part-number (getf (third (first keepers)) :name)
                              (getf product :volume) (getf (third (first keepers)) :volume))
                        (setq keepers (append keepers (list other))))
                      (destructuring-bind (definition-0 product-id-0 product-0) keeper
                        (declare (ignore product-id-0))
                        (let* ((occurrences (gethash definition occurrences-of))
                               (occurrence (first occurrences))
                               (relation (gethash (gethash occurrence shape-of-occurrence) relation-of-shape))
                               (parts (and relation (null (p21-entity-name (cdr (gethash relation cells))))
                                           (p21-complex-parts (cdr (gethash relation cells)))))
                               (representations (and parts (mapcar #'p21-reference-id
                                                                   (nthcdr 2 (p21-arguments
                                                                              (format nil "R(~a)" (cdr (p21-part parts "REPRESENTATION_RELATIONSHIP"))))))))
                               (transformation (and parts (p21-reference-id (cdr (p21-part parts "REPRESENTATION_RELATIONSHIP_WITH_TRANSFORMATION")))))
                               (shape (gethash (gethash definition shape-of-definition) representation-of-shape))
                               (shape-0 (gethash (gethash definition-0 shape-of-definition) representation-of-shape))
                               (parent-shape (find-if #'(lambda(id) (not (eql id shape))) representations))
                               (transform-items (and transformation (gethash transformation cells)
                                                     (mapcar #'p21-reference-id
                                                             (nthcdr 2 (p21-arguments (cdr (gethash transformation cells)))))))
                               (shape-items (and shape (p21-references (second (p21-arguments (cdr (gethash shape cells)))))))
                               (child-item (find-if #'(lambda(id) (member id shape-items)) transform-items))
                               (parent-item (find-if #'(lambda(id) (not (eql id child-item))) transform-items))
                               (item-0 (and shape-0 (find-if #'(lambda(id) (p21-placement cells id))
                                                             (p21-references (second (p21-arguments (cdr (gethash shape-0 cells))))))))
                               (problem
                                 (cond ((not (and (getf product :frame) (getf product-0 :frame))) "it has no placement")
                                       ((not (and (numberp (getf product :volume)) (numberp (getf product-0 :volume))))
                                        "its volume is unknown")
                                       ((/= (length occurrences) 1) "it is not used exactly once")
                                       ((not (and relation representations transformation shape shape-0 parent-shape
                                                  (= (length transform-items) 2) child-item parent-item item-0
                                                  (member shape representations)))
                                        "the kernel's text for it is not in the expected form"))))
                          (if problem
                              (warn "STEP: ~a shares part number ~s with ~a, but ~a; written as a part of its own."
                                    (getf product :name) part-number (getf product-0 :name) problem)
                              (let* ((frame (getf product :frame)) (frame-0 (getf product-0 :frame))
                                     (motion (rigid-compose (rigid-from-axes (first frame) (third frame) (second frame))
                                                            (rigid-inverse (rigid-from-axes (first frame-0) (third frame-0) (second frame-0)))))
                                     (given (rigid-compose (p21-placement cells parent-item)
                                                           (rigid-inverse (p21-placement cells child-item))))
                                     (placement (rigid-compose given (rigid-compose motion (p21-placement cells item-0))))
                                     (rotation (car placement))
                                     (point (funcall add (format nil "CARTESIAN_POINT ('', (~{~a~^, ~}))"
                                                                 (mapcar #'p21-coordinate (cdr placement)))))
                                     (z-axis (funcall add (format nil "DIRECTION ('', (~{~a~^, ~}))"
                                                                  (mapcar #'(lambda(row) (p21-coordinate (third row))) rotation))))
                                     (x-axis (funcall add (format nil "DIRECTION ('', (~{~a~^, ~}))"
                                                                  (mapcar #'(lambda(row) (p21-coordinate (first row))) rotation))))
                                     (new-item (funcall add (format nil "AXIS2_PLACEMENT_3D ('', #~d, #~d, #~d)" point z-axis x-axis))))
                                (flet ((repoint! (id &rest pairs)
                                         (let ((map (make-hash-table)))
                                           (loop for (old new) on pairs by #'cddr do (setf (gethash old map) new))
                                           (setf (cdr (gethash id cells)) (p21-replace-references (cdr (gethash id cells)) map)))))
                                  (repoint! occurrence definition definition-0)
                                  (repoint! relation shape shape-0)
                                  (repoint! transformation child-item item-0 parent-item new-item)
                                  (repoint! parent-shape parent-item new-item))
                                (setq seeds (append seeds
                                                    (list product-id (gethash definition definition-formation) definition
                                                          (gethash definition shape-of-definition) shape)
                                                    (gethash shape breps-of-representation))))))))))))))
      (if seeds (p21-delete-records records seeds referenced) records))))


(defun step-finish-assembly-text (text &key products units author organization
                                            (attribute-set-name "attributes")
                                            (general-property? t))
  "The Part 21 TEXT the kernel's assembly writer made, finished: each
product of PRODUCTS (plists of :token :id :name :description :attributes,
from STEP-PRODUCT-RECORDS) given its id, name and description and its
attributes, the length unit declared as UNITS (a key of
*step-length-units*), the radian given its PLANE_ANGLE_UNIT, and the
header's FILE_NAME given the root product's name, AUTHOR, ORGANIZATION and
GDL as the originating system.  GENERAL-PROPERTY? nil leaves out the
GENERAL_PROPERTY that marks attributes as user defined, for an
application protocol without it."
  (let* ((data-mark (or (search "DATA;" text) (error "No DATA section in the STEP text.")))
         (data-start (+ data-mark (length "DATA;")))
         (data-end (or (search "ENDSEC;" text :start2 data-start)
                       (error "No end to the DATA section in the STEP text.")))
         (records (mapcar #'(lambda(record)
                              (cons (p21-record-id record)
                                    (string-trim *p21-whitespace*
                                                 (subseq record (1+ (position #\= record))))))
                          (p21-records text data-start data-end)))
         (next-id (1+ (reduce #'max records :key #'car :initial-value 0)))
         (added nil)
         (cells (let ((table (make-hash-table)))
                  (dolist (record records table) (setf (gethash (car record) table) record))))
         (by-token (make-hash-table :test #'equal))
         (product-of (make-hash-table))
         (formation-of (make-hash-table)))
    (labels ((add! (body) (prog1 next-id (push (cons next-id body) added) (incf next-id)))
             (set-body! (id body) (setf (cdr (gethash id cells)) body)))
      (dolist (product products) (setf (gethash (p21-string (getf product :token)) by-token) product))

      ;; Products: the token's PRODUCT takes the part's id, name and description.
      (dolist (record records)
        (destructuring-bind (id . body) record
          (when (equal (p21-entity-name body) "PRODUCT")
            (let* ((args (p21-arguments body))
                   (product (gethash (first args) by-token)))
              (when product
                (setf (gethash id product-of) product)
                (set-body! id (format nil "PRODUCT (~a, ~a, ~a~{, ~a~})"
                                      (p21-string (getf product :id))
                                      (p21-string (getf product :name))
                                      (p21-string (getf product :description))
                                      (nthcdr 3 args))))))))
      ;; A part used again under the same part number is one PRODUCT.
      (setq records (step-merge-reused-parts records product-of #'add!))
      (clrhash cells)
      (dolist (record records) (setf (gethash (car record) cells) record))
      ;; ... and is found again through its formation and its definition.
      (dolist (record records)
        (destructuring-bind (id . body) record
          (let ((name (p21-entity-name body)))
            (when (and name (eql 0 (search "PRODUCT_DEFINITION_FORMATION" name)))
              (let ((product (gethash (p21-reference-id (third (p21-arguments body))) product-of)))
                (when product (setf (gethash id formation-of) product)))))))
      (let ((context nil) (general-property nil))
        (dolist (record records)
          (destructuring-bind (id . body) record
            (when (equal (p21-entity-name body) "PRODUCT_DEFINITION")
              (let ((product (gethash (p21-reference-id (third (p21-arguments body))) formation-of)))
                (when (and product (getf product :attributes))
                  (unless context (setq context (add! "REPRESENTATION_CONTEXT ('', '')")))
                  (when (and general-property? (null general-property))
                    (setq general-property
                          (add! (format nil "GENERAL_PROPERTY ('', ~a, $)"
                                        (p21-string *step-uda-general-property-name*)))))
                  (let* ((items (mapcar #'(lambda(pair)
                                            (add! (format nil "DESCRIPTIVE_REPRESENTATION_ITEM (~a, ~a)"
                                                          (p21-string (car pair)) (p21-string (cdr pair)))))
                                        (getf product :attributes)))
                         (representation (add! (format nil "REPRESENTATION (~a, (~{#~d~^, ~}), #~d)"
                                                       (p21-string attribute-set-name) items context)))
                         (property (add! (format nil "PROPERTY_DEFINITION (~a, '', #~d)"
                                                 (p21-string attribute-set-name) id))))
                    (add! (format nil "PROPERTY_DEFINITION_REPRESENTATION (#~d, #~d)" property representation))
                    (when general-property
                      (add! (format nil "GENERAL_PROPERTY_ASSOCIATION ('', '', #~d, #~d)"
                                    general-property property))))))))))

      ;; Units: the writer declares meters; say what the model is in.  The
      ;; kernel's units are found by what they are, whatever their spacing,
      ;; and a conversion that finds nothing to convert says so.
      (let* ((spec (rest (assoc units *step-length-units*)))
             (bases (let (ids)
                      (dolist (record records ids)
                        (when (equal (p21-entity-name (cdr record)) "LENGTH_MEASURE_WITH_UNIT")
                          (push (p21-reference-id (second (p21-arguments (cdr record)))) ids)))))
             (meters (remove-if-not #'(lambda(record)
                                        (and (not (member (car record) bases))
                                             (step-meter-length-unit-p (cdr record))))
                                    records)))
        (cond ((null units))
              ((null spec)
               (warn "STEP: no declaration known for units ~s; the file's lengths are left as the kernel declared them." units))
              ((eq (first spec) :none))
              ((and (eq (first spec) :si) (null (second spec))))
              ((null meters)
               (warn "STEP: no meter length unit found in the kernel's text, so the file's lengths ~
are not declared as ~(~a~); they stand as the kernel declared them." units))
              (t
               (let ((converted (make-hash-table)))
                 (dolist (record meters)
                   (destructuring-bind (id . body) record
                     (ecase (first spec)
                       (:si (set-body! id (p21-complex-text
                                           (mapcar #'(lambda(part)
                                                       (if (string= (car part) "SI_UNIT")
                                                           (cons "SI_UNIT" (format nil "~a, .METRE." (second spec)))
                                                           part))
                                                   (p21-complex-parts body)))))
                       (:conversion
                        ;; the meter stays, as the base the converted unit is measured in
                        (let* ((measure (add! (format nil "LENGTH_MEASURE_WITH_UNIT (LENGTH_MEASURE(~a), #~d)"
                                                      (p21-real (third spec)) id)))
                               (exponents (add! "DIMENSIONAL_EXPONENTS (1., 0., 0., 0., 0., 0., 0.)")))
                          (setf (gethash id converted)
                                (add! (format nil "(~%   CONVERSION_BASED_UNIT (~a, #~d)~%   LENGTH_UNIT ()~%   NAMED_UNIT (#~d)~%)"
                                              (p21-string (second spec)) measure exponents))))))))
                 ;; what used the meter (the contexts, their uncertainty) uses the new unit
                 (when (plusp (hash-table-count converted))
                   (dolist (record records)
                     (setf (cdr record) (p21-replace-references (cdr record) converted)))))))

        ;; The radian: a NAMED_UNIT that is an SI_UNIT is a PLANE_ANGLE_UNIT too.
        (dolist (record records)
          (when (step-bare-radian-p (cdr record))
            (setf (cdr record)
                  (p21-complex-text (cons (cons "PLANE_ANGLE_UNIT" "")
                                          (p21-complex-parts (cdr record))))))))

      ;; Every other place a token stands (an occurrence's name) takes the part's name.
      (dolist (record records)
        (when (search *step-product-token-prefix* (cdr record))
          (maphash #'(lambda(token product)
                       (when (search token (cdr record))
                         (setf (cdr record) (p21-replace-all (cdr record) token (p21-string (getf product :name))))))
                   by-token)))

      ;; The header: the file is named for its root product.
      (let* ((header-end (search "ENDSEC;" text))
             (header (subseq text 0 (min header-end data-mark)))
             (file-name (find-if #'(lambda(record) (eql 0 (search "FILE_NAME" record)))
                                 (p21-records header 0 (length header))))
             (root (first products)))
        (when (and file-name root)
          (let ((args (p21-arguments file-name)))
            (setq header (p21-replace-all
                          header file-name
                          (format nil "FILE_NAME (~a, ~a, ~a, ~a, ~a, ~a, ~a)"
                                  (p21-string (getf root :name)) (second args)
                                  (if author (format nil "(~a)" (p21-string author)) (third args))
                                  (if organization (format nil "(~a)" (p21-string organization)) (fourth args))
                                  (fifth args) (p21-string "Genworks GDL") (seventh args))))))
        (with-output-to-string (out)
          (write-string header out)
          (write-string (subseq text header-end data-mark) out)
          (format out "DATA;~%")
          (dolist (record (append records (reverse added)))
            (format out "#~d = ~a;~%" (car record) (cdr record)))
          (write-string (subseq text data-end) out))))))


(defun p21-record-id (record)
  (parse-integer record :start 1 :junk-allowed t))


(define-format step (nurbs)

  :slots ((tolerance nil)
          (breps-format :breps)
          (units *output-units-default*)
          (units-scale 1)
          (analytic-curves? t)
	  (step-ap :ap203)
          (objects nil)
          ;; assembly mode only; see STEP-FINISH-ASSEMBLY-TEXT above
          (parts-as-products? nil)
          (include-inputs? nil)
          (author nil)
          (organization nil)
          (attribute-set-name "attributes")
          (%products% nil))

  :functions
  ((assembly-output
    ()
    (let ((buffer-file (namestring (glisp:temporary-file))))

      (with-format-slots (%assembly% step-ap)
	(smlib::write-hw-file-assembly (assembly-writing-kernel) buffer-file %assembly% :step-ap step-ap))

      ;; the kernel writes ASCII, so the file's length is its length in characters
      (let ((text (with-open-file (in buffer-file)
                    (let* ((text (make-string (file-length in)))
                           (count (read-sequence text in)))
                      (subseq text 0 count)))))
        (delete-file buffer-file)
        (with-format-slots (%products% units include-inputs? author organization
                                       attribute-set-name step-ap)
          (write-string (step-finish-assembly-text
                         text
                         :products (step-product-records %products% include-inputs?)
                         :units units :author author :organization organization
                         :attribute-set-name attribute-set-name
                         :general-property? (eql step-ap :ap242))
                        *stream*)))))


   (objects-output
    ()
    (with-format-slots (tolerance breps-format units 
                                  units-scale analytic-curves? 
                                  objects step-ap)
      (let ((leaves (reverse (ensure-list objects))))
        (let (entity-plist)
          (dolist (leaf leaves)
            (cond ((or (typep leaf 'trimmed-surface)(typep leaf 'face)) 
                   (push leaf (getf entity-plist :trimmed-surfaces)))
                  ((and (typep leaf 'brep) 
                        (member breps-format 
                                '(:surfaces :trimmed-surfaces)))
                   (push leaf (getf entity-plist :trimmed-surfaces)))
                  ((typep leaf 'surface) 
                   (push leaf (getf entity-plist :surfaces)))
                  ((typep leaf 'curve) 
                   (push leaf (getf entity-plist :curves)))
                  ((typep leaf 'point) 
                   (push leaf (getf entity-plist :points)))
                  ((and (typep leaf 'brep) 
                        (member breps-format '(:breps :solids))) 
                   (push leaf (getf entity-plist :solids)))
                  (t (let ((nurbs-reps 
                            (ensure-list 
                             (write-the-object leaf nurbs-reps))))
                       (dolist (nurbs nurbs-reps) 
                         (cond ((typep nurbs 'surface) 
                                (push nurbs 
                                      (getf entity-plist :surfaces)))
                               ((typep nurbs 'curve) 
                                (push nurbs 
                                      (getf entity-plist :curves)))
                               ((typep nurbs 'point) 
                                (push nurbs 
                                      (getf entity-plist :points)))
                               (t (error "~s is an unrecognized NURBS representation.~%" nurbs))))))))
          (setq entity-plist 
            (list :points (nreverse (getf entity-plist :points))
                  :curves (nreverse (getf entity-plist :curves))
                  :surfaces (nreverse (getf entity-plist :surfaces))
                  :trimmed-surfaces (nreverse 
                                     (getf entity-plist 
                                           :trimmed-surfaces))
                  :solids (nreverse (getf entity-plist :solids))))

          (let ((buffer-file (namestring (glisp:temporary-file))))
            (apply #'write-step-file* (writing-kernel (plist-objects entity-plist)) buffer-file
		   :step-ap step-ap
                   :quiet? t :units units 
                   :units-scale units-scale :tolerance tolerance 
                   :write-analytic-curves? analytic-curves? 
                   entity-plist)
            (let ((buffer (make-string 4096)))
              ;; the kernel writes ASCII; copy it as characters, which every Lisp's
                ;; character stream takes (an octet vector on a character stream
                ;; passes on Allegro only)
                (with-open-file (in buffer-file)
                (do ((count (read-sequence buffer in) 
                            (read-sequence buffer in)))
                    ((<= count 0))
                  (write-sequence buffer *stream* :end count))))
            (delete-file buffer-file))))))

   (finalize-output
    ()
    (with-format-slots (assembly?)
      (if assembly?
	  (write-env (assembly-output))
	  (progn
	    (write-env (:objects-output))
	    ;;(write-env (a "%Finalized Output"))
	    (write-env (:newline-out))))))))



;;
;; The native format is the geometry kernel's own part file, which the
;; kernel writes to a file of its own; the format copies that file's bytes
;; to the stream, unchanged, for :file-type :ascii (text) and :binary
;; alike.  A file named in with-format is opened with a single-byte
;; encoding, so that a character is a byte there (the external-format
;; slot); a stream given takes the bytes as bytes when it takes bytes, and
;; otherwise as characters, one a byte.  A text file is followed by the
;; line "// Finalized Output", as it always has been, which the kernel's
;; reader passes over; a binary file is the kernel's bytes and nothing
;; more.  Until 2026-12-06 the file was copied as characters read in the
;; Lisp's default encoding, which the text survived and the binary file
;; did not: SBCL signaled an error at its first byte that is not UTF-8,
;; and CCL wrote other bytes than the kernel's.
;;

(defparameter *native-file-external-format*
  #+ccl :latin1
  #+sbcl :latin-1
  #+(or egcl dotcl ecl) :latin-1
  #+(and allegro mswindows) :octets
  #+(and allegro unix) :latin1
  #-(or allegro ccl sbcl egcl dotcl ecl) :default
  "The external format a file of the native format is written with, and the
native-reader's file of its smlib-string: one byte a character, nothing done
to line ends.")

(defun file-octets (file-name)
  "The bytes of the file FILE-NAME, a vector of (unsigned-byte 8)."
  (with-open-file (in file-name :element-type '(unsigned-byte 8))
    (let* ((octets (make-array (file-length in) :element-type '(unsigned-byte 8)))
           (count (read-sequence octets in)))
      (if (= count (length octets)) octets (subseq octets 0 count)))))

(defun write-native-octets (octets stream)
  "Write OCTETS, a file of the geometry kernel's, to STREAM: as bytes when
the stream takes them, else as characters, one a byte.  A string stream
always takes characters.  Bytes above 127 (a binary file) cannot go to a
character stream that declares an encoding of more than one byte for some
characters, and that is an error."
  (cond ((and (not (typep stream 'string-stream))
              #+allegro (not (typep stream 'excl:string-output-simple-stream))
              (geom-base::octet-capable-stream-p stream))
         (write-sequence octets stream))
        ((and (find-if #'(lambda (byte) (> byte 127)) octets)
              (geom-base::multi-byte-external-format-p stream))
         (error "The native format cannot write the kernel's binary file to ~s: it is a character ~
stream with the multi-byte external format ~s.  Open the target as a binary stream, or as a character ~
stream with a single-byte encoding, or name a file in with-format."
                stream (stream-external-format stream)))
        (t (let ((string (make-string (length octets))))
             (dotimes (i (length octets))
               (setf (char string i) (code-char (aref octets i))))
             (write-string string stream))))
  (values))

(define-format native (nurbs)

  :slots ((file-type :ascii) (objects nil)
          (external-format *native-file-external-format*))

  :functions ((finalize-output
               ()
               (write-env (:objects-output))
               (with-format-slots (file-type)
                 (unless (eq file-type :binary)
                   (write-native-octets (map '(vector (unsigned-byte 8)) #'char-code
                                             (format nil "// Finalized Output~%"))
                                        *stream*))))
              
              (objects-output
               ()
               (with-format-slots (file-type objects)
                 (let ((leaves (ensure-list objects)))
                   (let (entity-plist)
                     (dolist (leaf leaves)
                       (cond ((typep leaf 'brep) (push leaf (getf entity-plist :breps)))
                             ((typep leaf 'surface) (push leaf (getf entity-plist :surfaces)))
                             ((typep leaf 'curve) (push leaf (getf entity-plist :curves)))
                  
                             (t (let ((nurbs-reps (ensure-list (write-the-object leaf nurbs-reps))))
                                  (dolist (nurbs nurbs-reps) 
                                    (cond ((typep nurbs 'surface) (push nurbs (getf entity-plist :surfaces)))
                                          ((typep nurbs 'curve) (push nurbs (getf entity-plist :curves)))
                                          (t (error "~s is an unrecognized NURBS representation.~%" nurbs))))))))
                     (setq entity-plist (list :curves (nreverse (getf entity-plist :curves))
                                              :surfaces (nreverse (getf entity-plist :surfaces))
                                              :breps (nreverse (getf entity-plist :breps))))

                     (let ((buffer-file (namestring (glisp:temporary-file))))
                       (unwind-protect
                            (progn
                              (apply #'write-native-file (writing-kernel (plist-objects entity-plist))
                                     buffer-file :quiet? t :file-type file-type entity-plist)
                              (write-native-octets (file-octets buffer-file) *stream*))
                         (when (probe-file buffer-file) (delete-file buffer-file))))))))))



#+nil
(defmethod encode-for-http ((self geometry-kernel-object-mixin))
  (if (typep (the %parent%) 'remote-object)
      (call-next-method)
    (construct-object-for-http :gdl-geometry-kernel-instance
                               (list :smlib-string (with-output-to-string(ss)(with-format (native ss) (write-the cad-output)))))))



