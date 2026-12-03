;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;
;; Pure Common Lisp OpenUSD (.usda) lexer, recursive-descent parser,
;; transform composer, mesh-solid importer, and minimal SysML v2 textual
;; subset parser (zero OpenUSD C++ dependencies).

(in-package :geom-base)

;;; ---------------------------------------------------------------------------
;;; Lexer for OpenUSD ASCII (.usda)
;;; ---------------------------------------------------------------------------

(defstruct (%usd-lexer (:conc-name %ul-))
  (src "" :type string)
  (pos 0 :type fixnum)
  (len 0 :type fixnum)
  (peek nil))

(defun %ul-whitespace-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab) (char= ch #\Newline) (char= ch #\Return)))

(defun %ul-ident-start-p (ch)
  (or (alpha-char-p ch) (char= ch #\_)))

(defun %ul-ident-char-p (ch)
  (or (alphanumericp ch) (char= ch #\_) (char= ch #\:) (char= ch #\.) (char= ch #\-)))

(defun %ul-skip-ws-and-comments (lex)
  (let ((src (%ul-src lex))
        (pos (%ul-pos lex))
        (len (%ul-len lex)))
    (loop
      (loop while (and (< pos len) (%ul-whitespace-p (char src pos)))
            do (incf pos))
      (if (and (< pos len) (char= (char src pos) #\#))
          (loop while (and (< pos len) (not (char= (char src pos) #\Newline)))
                do (incf pos))
          (return)))
    (setf (%ul-pos lex) pos)))

(defun %ul-read-quoted-string (lex)
  (let* ((src (%ul-src lex))
         (pos (%ul-pos lex))
         (len (%ul-len lex)))
    ;; Check triple-quoted string """..."""
    (if (and (<= (+ pos 3) len)
             (char= (char src pos) #\")
             (char= (char src (+ pos 1)) #\")
             (char= (char src (+ pos 2)) #\"))
        (let ((start (+ pos 3))
              (end nil))
          (loop for i from start below (- len 2)
                when (and (char= (char src i) #\")
                          (char= (char src (+ i 1)) #\")
                          (char= (char src (+ i 2)) #\"))
                do (setq end i) (return))
          (unless end (error "parse-usd: unterminated triple-quoted string."))
          (setf (%ul-pos lex) (+ end 3))
          (cons :string (subseq src start end)))
        (let ((out (make-array 32 :element-type 'character :adjustable t :fill-pointer 0)))
          (incf pos) ; skip opening quote
          (loop while (< pos len)
                do (let ((ch (char src pos)))
                     (cond
                       ((char= ch #\")
                        (incf pos)
                        (setf (%ul-pos lex) pos)
                        (return-from %ul-read-quoted-string
                          (cons :string (coerce out 'simple-string))))
                       ((and (char= ch #\\) (< (1+ pos) len))
                        (incf pos)
                        (let ((esc (char src pos)))
                          (vector-push-extend
                           (case esc
                             (#\n #\Newline)
                             (#\r #\Return)
                             (#\t #\Tab)
                             (otherwise esc))
                           out)
                          (incf pos)))
                       (t
                        (vector-push-extend ch out)
                        (incf pos)))))
          (error "parse-usd: unterminated string literal.")))))

(defun %ul-read-delimited (lex close-char kind)
  (let* ((src (%ul-src lex))
         (pos (1+ (%ul-pos lex)))
         (len (%ul-len lex))
         (start pos))
    (loop while (and (< pos len) (not (char= (char src pos) close-char)))
          do (incf pos))
    (unless (< pos len)
      (error "parse-usd: unterminated ~a literal." kind))
    (setf (%ul-pos lex) (1+ pos))
    (cons kind (subseq src start pos))))

(defun %ul-parse-number-string (str)
  (let ((len (length str))
        (is-float nil))
    (dotimes (i len)
      (let ((c (char str i)))
        (when (or (char= c #\.) (char= c #\e) (char= c #\E))
          (setq is-float t)
          (return))))
    (if (not is-float)
        (parse-integer str)
        (let* ((epos (or (position #\e str) (position #\E str)))
               (fixed (if epos
                          (concatenate 'string (subseq str 0 epos) "d" (subseq str (1+ epos)))
                          (concatenate 'string str "d0"))))
          (let ((*read-default-float-format* 'double-float))
            (coerce (read-from-string fixed) 'double-float))))))

(defun %ul-read-number (lex)
  (let* ((src (%ul-src lex))
         (start (%ul-pos lex))
         (pos start)
         (len (%ul-len lex)))
    (when (and (< pos len) (or (char= (char src pos) #\-) (char= (char src pos) #\+)))
      (incf pos))
    ;; Handle -inf / +inf
    (when (and (<= (+ pos 3) len)
               (string-equal src "inf" :start1 pos :end1 (+ pos 3))
               (or (= (+ pos 3) len) (not (%ul-ident-char-p (char src (+ pos 3))))))
      (setf (%ul-pos lex) (+ pos 3))
      (return-from %ul-read-number
        (cons :number (if (char= (char src start) #\-) -1d308 1d308))))
    (loop while (and (< pos len) (digit-char-p (char src pos)))
          do (incf pos))
    (when (and (< pos len) (char= (char src pos) #\.))
      (incf pos)
      (loop while (and (< pos len) (digit-char-p (char src pos)))
            do (incf pos)))
    (when (and (< pos len) (or (char= (char src pos) #\e) (char= (char src pos) #\E)))
      (incf pos)
      (when (and (< pos len) (or (char= (char src pos) #\-) (char= (char src pos) #\+)))
        (incf pos))
      (loop while (and (< pos len) (digit-char-p (char src pos)))
            do (incf pos)))
    (setf (%ul-pos lex) pos)
    (cons :number (%ul-parse-number-string (subseq src start pos)))))

(defun %ul-read-next-raw (lex)
  (%ul-skip-ws-and-comments lex)
  (let* ((src (%ul-src lex))
         (pos (%ul-pos lex))
         (len (%ul-len lex)))
    (when (>= pos len)
      (return-from %ul-read-next-raw (cons :eof nil)))
    (let ((ch (char src pos)))
      (cond
        ((char= ch #\{) (setf (%ul-pos lex) (1+ pos)) (cons :lbrace "{"))
        ((char= ch #\}) (setf (%ul-pos lex) (1+ pos)) (cons :rbrace "}"))
        ((char= ch #\() (setf (%ul-pos lex) (1+ pos)) (cons :lparen "("))
        ((char= ch #\)) (setf (%ul-pos lex) (1+ pos)) (cons :rparen ")"))
        ((char= ch #\[) (setf (%ul-pos lex) (1+ pos)) (cons :lbrack "["))
        ((char= ch #\]) (setf (%ul-pos lex) (1+ pos)) (cons :rbrack "]"))
        ((char= ch #\=) (setf (%ul-pos lex) (1+ pos)) (cons :equals "="))
        ((char= ch #\,) (setf (%ul-pos lex) (1+ pos)) (cons :comma ","))
        ((char= ch #\;) (setf (%ul-pos lex) (1+ pos)) (cons :semi ";"))
        ((char= ch #\") (%ul-read-quoted-string lex))
        ((char= ch #\@) (%ul-read-delimited lex #\@ :asset))
        ((char= ch #\<) (%ul-read-delimited lex #\> :path))
        ((or (digit-char-p ch)
             (and (or (char= ch #\-) (char= ch #\+))
                  (< (1+ pos) len)
                  (let ((nx (char src (1+ pos))))
                    (or (digit-char-p nx) (char= nx #\.) (char-equal nx #\i)))))
         (%ul-read-number lex))
        ((%ul-ident-start-p ch)
         (let ((start pos))
           (incf pos)
           (loop while (and (< pos len) (%ul-ident-char-p (char src pos)))
                 do (incf pos))
           ;; Consume trailing [] for array type names like double[] or point3d[]
           (when (and (<= (+ pos 2) len)
                      (char= (char src pos) #\[)
                      (char= (char src (1+ pos)) #\]))
             (incf pos 2))
           (setf (%ul-pos lex) pos)
           (let ((id (subseq src start pos)))
             (cond
               ((string= id "true") (cons :bool t))
               ((string= id "false") (cons :bool nil))
               ((string-equal id "inf") (cons :number 1d308))
               ((string-equal id "nan") (cons :number 0d0))
               (t (cons :ident id))))))
        (t
         ;; Unknown punctuation: advance safely
         (setf (%ul-pos lex) (1+ pos))
         (cons :punct (string ch)))))))

(defun %ul-peek-token (lex)
  (or (%ul-peek lex)
      (setf (%ul-peek lex) (%ul-read-next-raw lex))))

(defun %ul-next-token (lex)
  (let ((tok (%ul-peek-token lex)))
    (setf (%ul-peek lex) nil)
    tok))

(defun %ul-expect (lex kind)
  (let ((tok (%ul-next-token lex)))
    (unless (eq (car tok) kind)
      (error "parse-usd: expected ~a, got ~s near pos ~d." kind tok (%ul-pos lex)))
    (cdr tok)))

;;; ---------------------------------------------------------------------------
;;; Recursive-descent parser for OpenUSD ASCII (.usda)
;;; ---------------------------------------------------------------------------

(defun %usd-parse-value (lex)
  (let ((tok (%ul-peek-token lex)))
    (case (car tok)
      (:number (cdr (%ul-next-token lex)))
      (:string (cdr (%ul-next-token lex)))
      (:bool   (cdr (%ul-next-token lex)))
      (:asset  (list :asset (cdr (%ul-next-token lex))))
      (:path   (list :path (cdr (%ul-next-token lex))))
      (:ident  (cdr (%ul-next-token lex)))
      (:lparen (%usd-parse-tuple lex))
      (:lbrack (%usd-parse-array lex))
      (:lbrace (%usd-parse-dict lex))
      (otherwise
       (error "parse-usd: unexpected token ~s in value near pos ~d." tok (%ul-pos lex))))))

(defun %usd-parse-tuple (lex)
  (%ul-expect lex :lparen)
  (let ((items nil))
    (loop until (eq (car (%ul-peek-token lex)) :rparen)
          do (push (%usd-parse-value lex) items)
             (when (eq (car (%ul-peek-token lex)) :comma)
               (%ul-next-token lex)))
    (%ul-expect lex :rparen)
    (nreverse items)))

(defun %usd-parse-array (lex)
  (%ul-expect lex :lbrack)
  (let ((items nil))
    (loop until (eq (car (%ul-peek-token lex)) :rbrack)
          do (push (%usd-parse-value lex) items)
             (when (eq (car (%ul-peek-token lex)) :comma)
               (%ul-next-token lex)))
    (%ul-expect lex :rbrack)
    (nreverse items)))

(defun %usd-parse-dict (lex)
  (%ul-expect lex :lbrace)
  (let ((entries nil))
    (loop until (eq (car (%ul-peek-token lex)) :rbrace)
          do (let ((tok (%ul-peek-token lex)))
               (cond
                 ((eq (car tok) :semi) (%ul-next-token lex))
                 ((or (eq (car tok) :ident) (eq (car tok) :string))
                  (let ((t1 (cdr (%ul-next-token lex)))
                        (k nil)
                        (v nil))
                    ;; Dict entries may be: [type] key = value
                    (if (eq (car (%ul-peek-token lex)) :equals)
                        (setq k t1)
                        (let ((t2 (cdr (%ul-next-token lex))))
                          (setq k t2)))
                    (when (eq (car (%ul-peek-token lex)) :equals)
                      (%ul-next-token lex)
                      (setq v (%usd-parse-value lex)))
                    (push (cons k v) entries)))
                 (t (%ul-next-token lex)))))
    (%ul-expect lex :rbrace)
    (nreverse entries)))

(defun %usd-parse-metadata (lex)
  (%ul-expect lex :lparen)
  (let ((entries nil))
    (loop until (eq (car (%ul-peek-token lex)) :rparen)
          do (let ((tok (%ul-peek-token lex)))
               (cond
                 ((or (eq (car tok) :comma) (eq (car tok) :semi))
                  (%ul-next-token lex))
                 ((eq (car tok) :string)
                  ;; Bare doc string inside metadata
                  (push (cons "doc" (cdr (%ul-next-token lex))) entries))
                 ((eq (car tok) :ident)
                  (let ((w1 (cdr (%ul-next-token lex)))
                        (key nil)
                        (val nil))
                    ;; Handle list-op prefix: prepend / append / delete / add
                    (if (member w1 '("prepend" "append" "delete" "add") :test #'string=)
                        (setq key (cdr (%ul-next-token lex)))
                        (setq key w1))
                    (when (eq (car (%ul-peek-token lex)) :equals)
                      (%ul-next-token lex)
                      (setq val (%usd-parse-value lex))
                      ;; Optional target path right after asset ref: @file.usda@</Path>
                      (when (and (consp val) (eq (car val) :asset)
                                 (eq (car (%ul-peek-token lex)) :path))
                        (setq val (list :asset-ref (second val) (cdr (%ul-next-token lex))))))
                    (push (cons key val) entries)))
                 (t (%ul-next-token lex)))))
    (%ul-expect lex :rparen)
    (nreverse entries)))

(defun %usd-parse-statement-in-prim (lex parent-path)
  (let ((tok (%ul-peek-token lex)))
    (cond
      ((eq (car tok) :semi)
       (%ul-next-token lex)
       nil)
      ((and (eq (car tok) :ident)
            (member (cdr tok) '("def" "over" "class") :test #'string=))
       (list :child (%usd-parse-prim lex parent-path)))
      ((and (eq (car tok) :ident) (string= (cdr tok) "variantSet"))
       (%ul-next-token lex)
       (let ((set-name (%ul-expect lex :string))
             (variants nil))
         (%ul-expect lex :equals)
         (%ul-expect lex :lbrace)
         (loop until (eq (car (%ul-peek-token lex)) :rbrace)
               do (let ((choice-name (%ul-expect lex :string))
                        (choice-meta nil)
                        (choice-children nil)
                        (choice-attrs nil)
                        (choice-vsets nil))
                    (when (eq (car (%ul-peek-token lex)) :lparen)
                      (setq choice-meta (%usd-parse-metadata lex)))
                    (%ul-expect lex :lbrace)
                    (loop until (eq (car (%ul-peek-token lex)) :rbrace)
                          do (let ((stmt (%usd-parse-statement-in-prim lex parent-path)))
                               (when stmt
                                 (ecase (car stmt)
                                   (:child (push (second stmt) choice-children))
                                   (:attr  (push (second stmt) choice-attrs))
                                   (:vset  (push (second stmt) choice-vsets))))))
                    (%ul-expect lex :rbrace)
                    (push (list :name choice-name
                                :metadata choice-meta
                                :attributes (nreverse choice-attrs)
                                :children (nreverse choice-children)
                                :variant-sets (nreverse choice-vsets))
                          variants)))
         (%ul-expect lex :rbrace)
         (list :vset (list :name set-name :choices (nreverse variants)))))
      ((eq (car tok) :ident)
       ;; Attribute or relationship statement:
       ;; [prepend|append|delete|add] [custom] [uniform|varying] [rel | type] name [= value] [(meta)]
       (let ((words nil)
             (val nil)
             (meta nil))
         (loop while (eq (car (%ul-peek-token lex)) :ident)
               do (push (cdr (%ul-next-token lex)) words))
         (setq words (nreverse words))
         (when (eq (car (%ul-peek-token lex)) :equals)
           (%ul-next-token lex)
           (setq val (%usd-parse-value lex)))
         (when (eq (car (%ul-peek-token lex)) :lparen)
           (setq meta (%usd-parse-metadata lex)))
         (when (eq (car (%ul-peek-token lex)) :semi)
           (%ul-next-token lex))
         (let* ((attr-name (car (last words)))
                (type-name (when (>= (length words) 2)
                             (nth (- (length words) 2) words))))
           (when attr-name
             (list :attr (list :name attr-name :type type-name :value val :metadata meta))))))
      (t
       (%ul-next-token lex)
       nil))))

(defun %usd-parse-prim (lex parent-path)
  (let* ((spec (cdr (%ul-next-token lex)))
         (type-name nil)
         (prim-name nil)
         (meta nil)
         (attrs nil)
         (children nil)
         (vsets nil))
    (if (eq (car (%ul-peek-token lex)) :ident)
        (progn
          (setq type-name (cdr (%ul-next-token lex)))
          (setq prim-name (%ul-expect lex :string)))
        (setq prim-name (%ul-expect lex :string)))
    (when (eq (car (%ul-peek-token lex)) :lparen)
      (setq meta (%usd-parse-metadata lex)))
    (let ((path (if (or (null parent-path) (string= parent-path ""))
                    (concatenate 'string "/" prim-name)
                    (concatenate 'string parent-path "/" prim-name))))
      (%ul-expect lex :lbrace)
      (loop until (eq (car (%ul-peek-token lex)) :rbrace)
            do (let ((stmt (%usd-parse-statement-in-prim lex path)))
                 (when stmt
                   (ecase (car stmt)
                     (:child (push (second stmt) children))
                     (:attr  (push (second stmt) attrs))
                     (:vset  (push (second stmt) vsets))))))
      (%ul-expect lex :rbrace)
      (list :specifier spec
            :type type-name
            :name prim-name
            :path path
            :metadata meta
            :attributes (nreverse attrs)
            :children (nreverse children)
            :variant-sets (nreverse vsets)))))

;;; ---------------------------------------------------------------------------
;;; 4x4 USD Row-Vector Transform Composition
;;; ---------------------------------------------------------------------------

(defun %usd-mat4-identity ()
  (make-array 16 :element-type 'double-float
                 :initial-contents '(1d0 0d0 0d0 0d0
                                     0d0 1d0 0d0 0d0
                                     0d0 0d0 1d0 0d0
                                     0d0 0d0 0d0 1d0)))

(defun %usd-mat4-mul (a b)
  "Multiply two 16-element row-major 4x4 double-float matrices A * B."
  (let ((out (make-array 16 :element-type 'double-float :initial-element 0d0)))
    (dotimes (r 4 out)
      (dotimes (c 4)
        (let ((sum 0d0))
          (dotimes (k 4)
            (incf sum (* (aref a (+ (* r 4) k)) (aref b (+ (* k 4) c)))))
          (setf (aref out (+ (* r 4) c)) sum))))))

(defun %usd-mat4-translate (tx ty tz)
  (let ((m (%usd-mat4-identity)))
    (setf (aref m 12) (coerce tx 'double-float)
          (aref m 13) (coerce ty 'double-float)
          (aref m 14) (coerce tz 'double-float))
    m))

(defun %usd-mat4-scale (sx sy sz)
  (let ((m (%usd-mat4-identity)))
    (setf (aref m 0) (coerce sx 'double-float)
          (aref m 5) (coerce sy 'double-float)
          (aref m 10) (coerce sz 'double-float))
    m))

(defun %usd-mat4-rot-x (deg)
  (let* ((rad (* (coerce deg 'double-float) (/ pi 180d0)))
         (c (cos rad)) (s (sin rad))
         (m (%usd-mat4-identity)))
    ;; Row-vector convention: [0 1 0] * RotX(+90) = [0 0 1]
    (setf (aref m 5) c (aref m 6) s
          (aref m 9) (- s) (aref m 10) c)
    m))

(defun %usd-mat4-rot-y (deg)
  (let* ((rad (* (coerce deg 'double-float) (/ pi 180d0)))
         (c (cos rad)) (s (sin rad))
         (m (%usd-mat4-identity)))
    (setf (aref m 0) c (aref m 2) (- s)
          (aref m 8) s (aref m 10) c)
    m))

(defun %usd-mat4-rot-z (deg)
  (let* ((rad (* (coerce deg 'double-float) (/ pi 180d0)))
         (c (cos rad)) (s (sin rad))
         (m (%usd-mat4-identity)))
    (setf (aref m 0) c (aref m 1) s
          (aref m 4) (- s) (aref m 5) c)
    m))

(defun %usd-find-attr (prim name)
  (find name (getf prim :attributes) :key #'(lambda (a) (getf a :name)) :test #'string=))

(defun %usd-attr-val (prim name)
  (let ((a (%usd-find-attr prim name)))
    (when a (getf a :value))))

(defun %usd-op-matrix (prim op-name)
  (let ((val (%usd-attr-val prim op-name)))
    (cond
      ((null val) (%usd-mat4-identity))
      ((and (<= 17 (length op-name)) (string= op-name "xformOp:transform" :end1 17))
       (let ((m (make-array 16 :element-type 'double-float))
             (idx 0))
         (dolist (row val m)
           (dolist (el row)
             (setf (aref m idx) (coerce el 'double-float))
             (incf idx)))))
      ((and (<= 17 (length op-name)) (string= op-name "xformOp:translate" :end1 17))
       (%usd-mat4-translate (first val) (second val) (third val)))
      ((and (<= 13 (length op-name)) (string= op-name "xformOp:scale" :end1 13))
       (%usd-mat4-scale (first val) (second val) (third val)))
      ((and (<= 17 (length op-name)) (string= op-name "xformOp:rotateXYZ" :end1 17))
       (%usd-mat4-mul (%usd-mat4-rot-x (first val))
                      (%usd-mat4-mul (%usd-mat4-rot-y (second val))
                                     (%usd-mat4-rot-z (third val)))))
      ((and (<= 15 (length op-name)) (string= op-name "xformOp:rotateX" :end1 15))
       (%usd-mat4-rot-x val))
      ((and (<= 15 (length op-name)) (string= op-name "xformOp:rotateY" :end1 15))
       (%usd-mat4-rot-y val))
      ((and (<= 15 (length op-name)) (string= op-name "xformOp:rotateZ" :end1 15))
       (%usd-mat4-rot-z val))
      (t (%usd-mat4-identity)))))

(defun %usd-prim-local-xform (prim)
  (let ((order (%usd-attr-val prim "xformOpOrder")))
    (if (null order)
        (if (%usd-find-attr prim "xformOp:transform")
            (%usd-op-matrix prim "xformOp:transform")
            (%usd-mat4-identity))
        ;; In USD row-vector convention, ops listed in xformOpOrder are
        ;; applied right-to-left: M = M_last * ... * M_first.
        (let ((acc (%usd-mat4-identity)))
          (dolist (op (reverse order) acc)
            (setq acc (%usd-mat4-mul acc (%usd-op-matrix prim op))))))))

(defun usd-compose-xforms (prim &optional (parent-xform (%usd-mat4-identity)))
  "Return a copy of PRIM with :world-xform (16-element double-float row-major
USD matrix4d) attached to PRIM and recursively to all descendants and variantSets."
  (let* ((local (%usd-prim-local-xform prim))
         (world (%usd-mat4-mul local parent-xform))
         (copy (copy-list prim)))
    (setf (getf copy :world-xform) world)
    (setf (getf copy :children)
          (mapcar #'(lambda (c) (usd-compose-xforms c world))
                  (getf prim :children)))
    (when (getf prim :variant-sets)
      (setf (getf copy :variant-sets)
            (mapcar #'(lambda (vs)
                        (list :name (getf vs :name)
                              :choices (mapcar #'(lambda (ch)
                                                   (let ((ch2 (copy-list ch)))
                                                     (setf (getf ch2 :children)
                                                           (mapcar #'(lambda (c) (usd-compose-xforms c world))
                                                                   (getf ch :children)))
                                                     ch2))
                                               (getf vs :choices))))
                    (getf prim :variant-sets))))
    copy))

(defun %usd-transform-point3 (x y z mat)
  (let ((dx (coerce x 'double-float))
        (dy (coerce y 'double-float))
        (dz (coerce z 'double-float)))
    (make-point (+ (* dx (aref mat 0)) (* dy (aref mat 4)) (* dz (aref mat 8))  (aref mat 12))
                (+ (* dx (aref mat 1)) (* dy (aref mat 5)) (* dz (aref mat 9))  (aref mat 13))
                (+ (* dx (aref mat 2)) (* dy (aref mat 6)) (* dz (aref mat 10)) (aref mat 14)))))

;;; ---------------------------------------------------------------------------
;;; Public .usda / .usdz Stage Parsers & Mesh Reconstructor
;;; ---------------------------------------------------------------------------

(defun parse-usd-string (text)
  "Parse an OpenUSD ASCII (.usda) stage string in pure Common Lisp.
Returns a plist with :metadata, :up-axis, :meters-per-unit, :default-prim,
:prims (list of prim plists with composed :world-xform), and :custom-attributes."
  (let* ((lex (make-%usd-lexer :src text :pos 0 :len (length text)))
         (stage-meta nil)
         (prims nil))
    (when (eq (car (%ul-peek-token lex)) :lparen)
      (setq stage-meta (%usd-parse-metadata lex)))
    (loop until (eq (car (%ul-peek-token lex)) :eof)
          do (let ((tok (%ul-peek-token lex)))
               (if (and (eq (car tok) :ident)
                        (member (cdr tok) '("def" "over" "class") :test #'string=))
                   (push (usd-compose-xforms (%usd-parse-prim lex "")) prims)
                   (%ul-next-token lex))))
    (let ((up-axis (or (cdr (assoc "upAxis" stage-meta :test #'string=)) "Y"))
          (mpu (or (cdr (assoc "metersPerUnit" stage-meta :test #'string=)) 0.01d0))
          (default-prim (cdr (assoc "defaultPrim" stage-meta :test #'string=))))
      (list :metadata stage-meta
            :up-axis up-axis
            :meters-per-unit mpu
            :default-prim default-prim
            :prims (nreverse prims)))))

(defun parse-usd-file (pathname)
  "Parse an OpenUSD ASCII (.usda) file at PATHNAME in pure Common Lisp."
  (with-open-file (in pathname :direction :input :external-format :utf-8)
    (let* ((len (file-length in))
           (buf (make-string len))
           (n (read-sequence buf in)))
      (parse-usd-string (if (= n len) buf (subseq buf 0 n))))))

(defun usd-parse-usdz (source &key (verify-crc? t))
  "Unpack a USDZ archive SOURCE (pathname or byte vector) and parse its root
.usda layer in pure Common Lisp."
  (multiple-value-bind (usda-text entry-name entries)
      (read-usdz-root-layer source :verify-crc? verify-crc?)
    (let ((stage (parse-usd-string usda-text)))
      (list* :usdz-entry entry-name
             :usdz-entry-count (length entries)
             stage))))

(defun %usd-index-prototypes (stage)
  (let ((tbl (make-hash-table :test #'equal)))
    (labels ((idx (p)
               (setf (gethash (getf p :path) tbl) p)
               (dolist (c (getf p :children))
                 (idx c))))
      (dolist (root (getf stage :prims))
        (when (string= (getf root :specifier) "class")
          (idx root))))
    tbl))

(defun usd-collect-prims (stage &key type (skip-prototypes? t) variant-selections)
  "Collect all prim plists in STAGE (recursively), optionally filtered by TYPE
string (e.g., \"BrepArray\" or \"Mesh\").  Resolves active variantSet choices
and _Prototypes instance references with composed world transforms."
  (let ((acc nil)
        (protos (%usd-index-prototypes stage)))
    (labels ((walk (p)
               (unless (and skip-prototypes?
                            (string= (getf p :specifier) "class"))
                 (when (or (null type)
                           (and (getf p :type) (string= (getf p :type) type)))
                   (push p acc))
                 ;; Resolve prototype reference if present
                 (let* ((ref (cdr (assoc "references" (getf p :metadata) :test #'string=)))
                        (ref-path (when (and (consp ref) (eq (car ref) :path)) (second ref)))
                        (proto (when ref-path (gethash ref-path protos))))
                   (when proto
                     (let ((wxf (or (getf p :world-xform) (%usd-mat4-identity))))
                       (dolist (pc (getf proto :children))
                         (walk (usd-compose-xforms pc wxf))))))
                 ;; Walk active variantSet choices
                 (let ((meta-vars (cdr (assoc "variants" (getf p :metadata) :test #'string=))))
                   (dolist (vs (getf p :variant-sets))
                     (let* ((sname (getf vs :name))
                            (sel (or (cdr (assoc sname variant-selections :test #'string=))
                                     (cdr (assoc sname meta-vars :test #'string=))))
                            (choice (or (when sel
                                          (find sel (getf vs :choices)
                                                :key #'(lambda (c) (getf c :name))
                                                :test #'string=))
                                        (first (getf vs :choices)))))
                       (when choice
                         (dolist (vc (getf choice :children))
                           (walk vc))))))
                 (dolist (c (getf p :children))
                   (walk c)))))
      (dolist (root (getf stage :prims))
        (walk root)))
    (nreverse acc)))

(defun usd-extract-prefixed-attrs (stage prefix)
  "Collect an alist of (prim-path . ((attr-name . value) ...)) for every
attribute in STAGE whose name starts with PREFIX (e.g., \"gendl:\", \"sysml:\",
or \"physics:\")."
  (let ((plen (length prefix))
        (out nil))
    (dolist (p (usd-collect-prims stage) (nreverse out))
      (let ((hits nil))
        (dolist (a (getf p :attributes))
          (let ((nm (getf a :name)))
            (when (and (>= (length nm) plen)
                       (string= nm prefix :end1 plen))
              (push (cons nm (getf a :value)) hits))))
        (when hits
          (push (cons (getf p :path) (nreverse hits)) out))))))

(defun usd-node-mesh-solid (mesh-prim &key (apply-xform? t))
  "Construct a geom-base:mesh-solid from a parsed USD def Mesh prim plist."
  (let* ((raw-pts (%usd-attr-val mesh-prim "points"))
         (counts (%usd-attr-val mesh-prim "faceVertexCounts"))
         (indices (%usd-attr-val mesh-prim "faceVertexIndices"))
         (mat (if apply-xform? (or (getf mesh-prim :world-xform) (%usd-mat4-identity))
                  (%usd-mat4-identity))))
    (unless (and raw-pts counts indices)
      (return-from usd-node-mesh-solid nil))
    (let* ((npts (length raw-pts))
           (verts (make-array npts))
           (tris nil)
           (cursor (coerce indices 'vector))
           (pos 0))
      (let ((i 0))
        (dolist (pt raw-pts)
          (setf (aref verts i) (%usd-transform-point3 (first pt) (second pt) (third pt) mat))
          (incf i)))
      (dolist (cnt counts)
        (when (>= cnt 3)
          (let ((i0 (aref cursor pos)))
            (loop for k from 1 below (1- cnt)
                  do (push (list i0 (aref cursor (+ pos k)) (aref cursor (+ pos k 1))) tris))))
        (incf pos cnt))
      (make-object 'mesh-solid
                   :vertices verts
                   :triangles (coerce (nreverse tris) 'vector)))))

;;; ---------------------------------------------------------------------------
;;; Minimal Pure-CL SysML v2 Textual Subset Parser & Requirement Evaluator
;;; ---------------------------------------------------------------------------

(defun %sysml-strip-line-comment (line)
  (let ((p (search "//" line)))
    (if p (subseq line 0 p) line)))

(defun %sysml-split-tokens (line)
  (let ((len (length line))
        (pos 0)
        (toks nil))
    (loop while (< pos len)
          do (let ((c (char line pos)))
               (cond
                 ((%ul-whitespace-p c) (incf pos))
                 ((find c "{};:=()")
                  (push (string c) toks)
                  (incf pos))
                 ((and (or (char= c #\<) (char= c #\>) (char= c #\!))
                       (< (1+ pos) len) (char= (char line (1+ pos)) #\=))
                  (push (subseq line pos (+ pos 2)) toks)
                  (incf pos 2))
                 ((find c "<>")
                  (push (string c) toks)
                  (incf pos))
                 ((char= c #\")
                  (let ((start (1+ pos)))
                    (incf pos)
                    (loop while (and (< pos len) (not (char= (char line pos) #\"))) do (incf pos))
                    (push (subseq line start pos) toks)
                    (when (< pos len) (incf pos))))
                 (t
                  (let ((start pos))
                    (loop while (and (< pos len)
                                     (not (%ul-whitespace-p (char line pos)))
                                     (not (find (char line pos) "{};:=()<>\"")))
                          do (incf pos))
                    (push (subseq line start pos) toks))))))
    (nreverse toks)))

(defun %sysml-parse-number-or-string (s)
  (handler-case
      (%ul-parse-number-string s)
    (error () s)))

(defun parse-sysml-v2-subset (text)
  "Parse a minimal SysML v2 textual model (package, part def, requirement def,
attribute declarations, and require constraint inequalities) in pure CL.
Returns a plist (:package name :parts (...) :requirements (...))."
  (let ((pkg nil)
        (parts nil)
        (reqs nil)
        (mode nil)
        (cur-name nil)
        (cur-attrs nil)
        (cur-constraints nil)
        (cur-doc nil)
        (depth 0)
        (block-depth 0))
    (flet ((flush-block ()
             (cond
               ((eq mode :part)
                (push (list :name cur-name :doc cur-doc :attributes (nreverse cur-attrs)) parts))
               ((eq mode :requirement)
                (push (list :name cur-name :doc cur-doc
                            :attributes (nreverse cur-attrs)
                            :constraints (nreverse cur-constraints))
                      reqs)))
             (setq mode nil cur-name nil cur-attrs nil cur-constraints nil cur-doc nil)))
      (with-input-from-string (in text)
        (loop for raw-line = (read-line in nil nil)
              while raw-line
              do (let* ((clean (%sysml-strip-line-comment raw-line))
                        (toks (%sysml-split-tokens clean)))
                   (when toks
                     (cond
                       ((string= (first toks) "package")
                        (setq pkg (second toks)))
                       ((and (string= (first toks) "part") (string= (second toks) "def"))
                        (setq mode :part cur-name (third toks) block-depth (1+ depth)))
                       ((and (string= (first toks) "requirement") (string= (second toks) "def"))
                        (setq mode :requirement cur-name (third toks) block-depth (1+ depth)))
                       ((string= (first toks) "doc")
                        (setq cur-doc (second toks)))
                       ((and mode (string= (first toks) "attribute"))
                        ;; attribute name [: Type] = value ;
                        (let* ((aname (second toks))
                               (eq-pos (position "=" toks :test #'string=))
                               (val-tok (when (and eq-pos (< (1+ eq-pos) (length toks)))
                                          (nth (1+ eq-pos) toks))))
                          (when (and aname val-tok)
                            (push (cons aname (%sysml-parse-number-or-string val-tok)) cur-attrs))))
                       ((and (eq mode :requirement) (string= (first toks) "require"))
                        ;; require constraint { lhs op rhs }
                        (let ((lbr (position "{" toks :test #'string=)))
                          (when (and lbr (<= (+ lbr 3) (length toks)))
                            (push (list :lhs (nth (+ lbr 1) toks)
                                        :op (nth (+ lbr 2) toks)
                                        :rhs (%sysml-parse-number-or-string (nth (+ lbr 3) toks)))
                                  cur-constraints)))))
                     (dolist (tk toks)
                       (cond ((string= tk "{") (incf depth))
                             ((string= tk "}")
                              (decf depth)
                              (when (and mode (< depth block-depth))
                                (flush-block))))))))))
    (list :package pkg :parts (nreverse parts) :requirements (nreverse reqs))))

(defun sysml-v2-evaluate-requirements (parsed-sysml measured-alist)
  "Evaluate all requirement constraints in PARSED-SYSML against MEASURED-ALIST
((metric-name . number) ...).  Returns a list of requirement evaluation plists
with :name, :status (\"PASS\" or \"FAIL\"), and :checks."
  (let ((results nil))
    (dolist (req (getf parsed-sysml :requirements) (nreverse results))
      (let* ((attrs (getf req :attributes))
             (all-pass t)
             (checks nil))
        (dolist (c (getf req :constraints))
          (let* ((lhs-name (getf c :lhs))
                 (op (getf c :op))
                 (rhs-raw (getf c :rhs))
                 (lhs-val (cdr (assoc lhs-name measured-alist :test #'string-equal)))
                 (rhs-val (if (numberp rhs-raw)
                              rhs-raw
                              (or (cdr (assoc rhs-raw attrs :test #'string-equal))
                                  (cdr (assoc rhs-raw measured-alist :test #'string-equal)))))
                 (ok (and (numberp lhs-val) (numberp rhs-val)
                          (cond
                            ((string= op "<=") (<= lhs-val rhs-val))
                            ((string= op "<")  (< lhs-val rhs-val))
                            ((string= op ">=") (>= lhs-val rhs-val))
                            ((string= op ">")  (> lhs-val rhs-val))
                            ((string= op "==") (< (abs (- lhs-val rhs-val)) 1d-9))
                            (t nil)))))
            (unless ok (setq all-pass nil))
            (push (list :lhs lhs-name :op op :rhs rhs-raw
                        :measured lhs-val :limit rhs-val
                        :margin (when (and (numberp lhs-val) (numberp rhs-val))
                                  (- rhs-val lhs-val))
                        :pass? ok)
                  checks)))
        (push (list :name (getf req :name)
                    :doc (getf req :doc)
                    :status (if all-pass "PASS" "FAIL")
                    :pass? all-pass
                    :checks (nreverse checks))
              results)))))
