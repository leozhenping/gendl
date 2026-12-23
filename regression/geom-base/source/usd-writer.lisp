;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;; OpenUSD (.usda and .usdz) output lens tests
;;; (geom-base/lenses/source/usd.lisp, usdz.lisp, mesh/source/usd-mesh.lisp,
;;; and surf/lenses/source/usd.lisp).
;;;
;;; The test judges for itself and answers :ok or what it got, as
;;; mesh-booleans-test and writers-kernel-test do.  Most cases need
;;; nothing but Gendl.  The cases that write a solid need a kernel with
;;; solids (the SMLib kernel of the smlib system): a process without one
;;; answers :ok for them unasked, so one seed serves both, and a place that
;;; is MEANT to have that kernel (GENDL_SOLIDS, which the Gendl images set
;;; to "smlib") answers :kernel-missing.  The mesh boolean case stands
;;; aside the same way where there is no engine (mesh-test-with-engine,
;;; mesh-booleans.lisp).

(defun usd-test-solids-kernel? ()
  "Whether this process's geometry kernel makes solids: the kernels that
write files are the ones that do."
  (and *geometry-kernel* (surf:kernel-writes-files-p *geometry-kernel*) t))

(defun usd-test-solids-expected? ()
  (let ((said (ignore-errors (uiop:getenv "GENDL_SOLIDS"))))
    (and said (plusp (length said)) (not (member said '("false" "none" "0" "nil") :test #'string-equal)))))

(defmacro usd-test-with-solids (&body body)
  "BODY's answer where the kernel makes solids; :ok where it does not and
none is expected; :kernel-missing where one is expected."
  `(cond ((usd-test-solids-kernel?) (progn ,@body))
         ((usd-test-solids-expected?) :kernel-missing)
         (t :ok)))

(defun usd-test-count (needle haystack)
  (let ((count 0) (start 0))
    (loop
      (let ((found (search needle haystack :start2 start)))
        (if found
            (setq count (1+ count) start (+ found (length needle)))
            (return count))))))

(defun usd-test-check (text &rest needles-and-min-counts)
  "Verify balanced delimiters and required substring counts in TEXT.
Each pair in NEEDLES-AND-MIN-COUNTS is (substring expected-count), or
(substring (:>= n)) for at-least checks."
  (let ((wrong nil))
    (do ((rest needles-and-min-counts (cddr rest)))
        ((null rest))
      (let* ((needle (first rest))
             (spec (second rest))
             (found (usd-test-count needle text)))
        (cond ((and (consp spec) (eq (first spec) :>=))
               (unless (>= found (second spec))
                 (push (list needle :found found :need spec) wrong)))
              (t
               (unless (= found spec)
                 (push (list needle :found found :expected spec) wrong))))))
    (unless (and (= (count #\( text) (count #\) text))
                 (= (count #\[ text) (count #\] text))
                 (= (count #\{ text) (count #\} text)))
      (push :unbalanced wrong))
    (or (reverse wrong) :ok)))

(define-object usd-test-roller (box)
  :input-slots
  ((width 8) (length 40) (height 8)
   (usd-prototype-key "RollerUnit")
   (usd-part-number "PN-ROLLER-01")
   (usd-description "Standard conveyor roller")))

(define-object usd-test-assembly (base-object)
  :input-slots
  ((bay-width 80)
   (roller-count 3)
   (usd-attributes '((:material . "6061-T6") ("sysml:requirementId" . "REQ-042"))))
  :objects
  ((frame :type 'box :width (the bay-width) :length 50 :height 6
          :display-controls '(:color :steel-blue :metallic 0.8 :roughness 0.3))
   (rollers :type 'usd-test-roller
            :sequence (:size (the roller-count))
            :center (translate (the center) :right (+ -20 (* 20 (the-child index))) :up 10)
            :display-controls '(:color :silver))))

(define-object usd-test-sphere-ring (base-object)
  :input-slots ((count 10) (sphere-radius 3))
  :objects
  ((spheres :type 'sphere :sequence (:size (the count))
            :radius (the sphere-radius)
            :center (make-point (* 10 (the-child index)) 0 0)
            :display-controls '(:color :steel-blue))))

(defun usd-test-compact-numbers ()
  (let ((cases (list (list 0d0 "0")
                     (list -1d-14 "0")
                     (list -0.000001d0 "-1.0e-6")
                     (list 1.4d-5 "0.000014")
                     (list 1.000001d0 "1.000001")
                     (list 1.00000001d0 "1")
                     (list 1.50000d0 "1.5")
                     (list 12.0d0 "12")
                     (list 0.12345678d0 "0.1234568")
                     (list -0.25d0 "-0.25")))
        (bad nil))
    (dolist (c cases)
      (let ((got (geom-base::usd-number (first c))))
        (unless (string= got (second c))
          (push (list (first c) :got got :expected (second c)) bad))))
    (unless (string= (geom-base::usd-number 0.12345678d0 5) "0.12346")
      (push (list :five-dec (geom-base::usd-number 0.12345678d0 5)) bad))
    (or (nreverse bad) :ok)))

(defun usd-test-mesh-face-counts (usda)
  "Return the list of polygon/triangle face counts for every Mesh prim in USDA."
  (let* ((stage (geom-base:parse-usd-string usda))
         (meshes (geom-base::usd-collect-prims stage :type "Mesh")))
    (mapcar #'(lambda (m)
                (let ((attr (find "faceVertexCounts" (getf m :attributes)
                                  :key #'(lambda (a) (getf a :name))
                                  :test #'string=)))
                  (length (getf attr :value))))
            meshes)))

(define-object usd-test-collision-box (box)
  :input-slots ((width 4) (length 4) (height 4)
                (usd-prototype-key "Mesh_1")))

(define-object usd-test-collision-box-2 (box)
  :input-slots ((width 4) (length 4) (height 4)
                (usd-prototype-key "_AutoMesh_1")))

(define-object usd-test-proto-collision-asm (base-object)
  :objects
  ((s1 :type 'sphere :radius 3 :center (make-point 0 0 0))
   (s2 :type 'sphere :radius 3 :center (make-point 20 0 0))
   (b1 :type 'usd-test-collision-box :center (make-point 40 0 0))
   (b2 :type 'usd-test-collision-box-2 :center (make-point 60 0 0))))

(define-object usd-test-torus-ring (base-object)
  :input-slots ((count 10))
  :objects
  ((tori :type 'torus :sequence (:size (the count))
         :major-radius 10 :minor-radius 2
         :center (let ((a (* (the-child index) 0.6283185307179586d0)))
                   (make-point (* 30 (cos a)) (* 30 (sin a)) 0)))))

(defun usd-test-triangle-budget ()
  (let* ((ring (make-object 'usd-test-sphere-ring))
         (w-def 0)
         (usda-def (handler-bind ((warning #'(lambda (c) (incf w-def) (muffle-warning c))))
                     (usd-string ring :sections 48 :deduplicate-meshes? nil)))
         (fc-def (usd-test-mesh-face-counts usda-def))
         (w-bnd 0)
         (usda-bnd (handler-bind ((warning #'(lambda (c) (incf w-bnd) (muffle-warning c))))
                     (usd-string ring :sections 48 :max-triangles 500 :min-sections 12 :deduplicate-meshes? nil)))
         (fc-bnd (usd-test-mesh-face-counts usda-bnd))
         (w-low 0)
         (usda-low (handler-bind ((warning #'(lambda (c) (incf w-low) (muffle-warning c))))
                     (usd-string ring :sections 4 :max-triangles 10 :deduplicate-meshes? nil)))
         (fc-low (usd-test-mesh-face-counts usda-low))
         (ring5 (make-object 'usd-test-sphere-ring :count 5))
         (w-inst 0)
         (usda-inst (handler-bind ((warning #'(lambda (c) (incf w-inst) (muffle-warning c))))
                      (usd-string ring5 :sections 24 :max-triangles 1000 :min-sections 12 :deduplicate-meshes? t)))
         (fc-inst (usd-test-mesh-face-counts usda-inst)))
    (if (and (null *usd-default-max-triangles*)
             (zerop w-def)
             (equal fc-def '(2208 2208 2208 2208 2208 2208 2208 2208 2208 2208))
             (= w-bnd 1)
             (equal fc-bnd '(2208 120 120 120 120 120 120 120 120 120))
             (= (reduce #'+ fc-bnd) 3288)
             (zerop w-low)
             (equal fc-low '(16 16 16 16 16 16 16 16 16 16))
             (zerop w-inst)
             (equal fc-inst '(528 528 528 528 528)))
        :ok
        (list :def (list w-def fc-def) :bnd (list w-bnd fc-bnd)
              :low (list w-low fc-low) :inst (list w-inst fc-inst)))))

(defun usd-test-usdz-zip32-limits ()
  (let* ((utf8-65535 (make-string 21845 :initial-element (code-char #x20AC)))
         (utf8-65536 (concatenate 'string utf8-65535 "a"))
         (utf8-err nil)
         (utf8-oct (handler-case (pack-usdz (list (cons utf8-65535 "x")))
                     (error (e) (setq utf8-err (princ-to-string e)) nil)))
         (utf8-name-len (when (and (vectorp utf8-oct) (>= (length utf8-oct) 28))
                          (logior (aref utf8-oct 26) (ash (aref utf8-oct 27) 8))))
         (ascii-err nil)
         (ascii-oct (handler-case (pack-usdz (list (cons (make-string 65535 :initial-element #\a) "x")))
                      (error (e) (setq ascii-err (princ-to-string e)) nil)))
         (long-name-err?
           (and (and (null ascii-err) (vectorp ascii-oct) (plusp (length ascii-oct)))
                (handler-case
                    (progn (pack-usdz (list (cons (make-string 65536 :initial-element #\a) "x"))) nil)
                  (error (e)
                    (not (null (search "entry name exceeds 65535-byte ZIP32 limit"
                                       (substitute #\Space #\Newline (princ-to-string e)))))))
                (eql utf8-name-len 65535)
                (handler-case
                    (progn (pack-usdz (list (cons utf8-65536 "x"))) nil)
                  (error (e)
                    (not (null (search "entry name exceeds 65535-byte ZIP32 limit"
                                       (substitute #\Space #\Newline (princ-to-string e)))))))))
         (many-entries-err?
           ;; 65535 (#xFFFF) is ZIP64's sentinel entry count and must be refused by pack-usdz.
           (let ((entries (loop for i from 1 to 65535
                                collect (cons (format nil "f~d" i) "x"))))
             (handler-case
                 (progn (pack-usdz entries) nil)
               (error () t))))
         (entry-size-err?
           (let ((geom-base::*usdz-zip32-size-limit* 200))
             (handler-case
                 (progn (pack-usdz (list (cons "a.bin" (make-array 200 :element-type '(unsigned-byte 8)
                                                                       :initial-element 1))))
                        nil)
               (error () t))))
         (cd-offset-err?
           ;; Direct helper edge pins isolate each of the four checks at limit-1 vs limit.
           (and (null (geom-base::%usdz-check-zip32-limits 65534 #xFFFFFFFE #xFFFFFFFE #xFFFFFFFE))
                (every #'(lambda (args-and-tag)
                           (handler-case
                               (progn (apply #'geom-base::%usdz-check-zip32-limits (first args-and-tag)) nil)
                             (error (e) (and (search (second args-and-tag) (princ-to-string e)) t))))
                       '(((65535 1 1 1) "entry count")
                         ((1 #xFFFFFFFF 1 1) "central directory offset")
                         ((1 1 #xFFFFFFFF 1) "central directory size")
                         ((1 1 1 #xFFFFFFFF) "archive size")))
                ;; Pack edges isolating entry-size (limit=10 -> err at 10; limit-1=9 clears entry-size and hits CD offset) and local-offset (b.bin sits at offset=124: fails at 124, clears local-offset at 125):
                (let ((geom-base::*usdz-zip32-size-limit* 10))
                  (and
                   (handler-case
                       (progn (pack-usdz (list (cons "a" (make-array 9 :element-type '(unsigned-byte 8) :initial-element 1)))) nil)
                     (error (e) (and (search "central directory offset" (princ-to-string e)) t)))
                   (handler-case
                       (progn (pack-usdz (list (cons "a" (make-array 10 :element-type '(unsigned-byte 8) :initial-element 1)))) nil)
                     (error (e) (and (search "entry \"a\" reaches or exceeds" (princ-to-string e)) t)))))
                (let ((geom-base::*usdz-zip32-size-limit* 124))
                  (handler-case
                      (progn (pack-usdz (list (cons "a.bin" (make-array 60 :element-type '(unsigned-byte 8) :initial-element 1))
                                              (cons "b.bin" (make-array 1 :element-type '(unsigned-byte 8) :initial-element 2))))
                             nil)
                    (error (e) (and (search "\"b.bin\" offset" (princ-to-string e)) t))))
                (let ((geom-base::*usdz-zip32-size-limit* 125))
                  (handler-case
                      (progn (pack-usdz (list (cons "a.bin" (make-array 60 :element-type '(unsigned-byte 8) :initial-element 1))
                                              (cons "b.bin" (make-array 1 :element-type '(unsigned-byte 8) :initial-element 2))))
                             nil)
                    (error (e) (and (search "central directory offset" (princ-to-string e)) t))))
                (let ((geom-base::*usdz-zip32-entry-limit* 2))
                  (and (verify-usdz-octets (pack-usdz (list (cons "a" "x"))))
                       (handler-case
                           (progn (pack-usdz (list (cons "a" "x") (cons "b" "y"))) nil)
                         (error (e) (and (search "entry count" (princ-to-string e)) t)))))))
         (cd-size-err?
           ;; Two 30-char zero-byte entries give cd-offset = 128 (< 140) and cd-size = 152 (>= 140).
           (let ((geom-base::*usdz-zip32-size-limit* 140))
             (handler-case
                 (progn (pack-usdz (list (cons "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "")
                                         (cons "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "")))
                        nil)
               (error (e) (and (search "central directory size" (princ-to-string e)) t)))))
         (total-size-err?
           ;; One 5-char + 40-byte entry gives cd-offset = 104, cd-size = 51, total = 177 (>= 160).
           (let ((geom-base::*usdz-zip32-size-limit* 160))
             (handler-case
                 (progn (pack-usdz (list (cons "a.bin" (make-array 40 :element-type '(unsigned-byte 8) :initial-element 1))))
                        nil)
               (error (e) (and (search "archive size" (princ-to-string e)) t)))))
         (eocd-tamper-err?
           (let* ((ok-bytes (pack-usdz (list (cons "a.txt" "hello"))))
                  (bad-bytes (copy-seq ok-bytes))
                  (eocd-pos (- (length bad-bytes) 22)))
             (setf (aref bad-bytes (+ eocd-pos 10)) 2)
             (multiple-value-bind (ok? report) (verify-usdz-octets bad-bytes)
               (and (not ok?)
                    (consp (getf report :errors))
                    (some #'(lambda (msg) (search "EOCD" msg)) (getf report :errors)))))))
    (if (and long-name-err? many-entries-err? entry-size-err? cd-offset-err?
             cd-size-err? total-size-err? eocd-tamper-err?)
        :ok
        (list :long-name long-name-err? :ascii-err ascii-err :utf8-err utf8-err
              :many many-entries-err? :entry entry-size-err? :cd-off cd-offset-err?
              :cd-sz cd-size-err? :total total-size-err? :eocd eocd-tamper-err?))))

(defun usd-test-normalized-sci-p (s)
  "True when S matches ^-?[1-9]\\.[0-9]+e[+-][0-9]+$."
  (and (stringp s)
       (let ((len (length s))
             (pos 0))
         (when (and (< pos len) (char= (char s pos) #\-))
           (incf pos))
         (when (and (< (+ pos 5) len)
                    (let ((d0 (char s pos)))
                      (and (char<= #\1 d0) (char<= d0 #\9)))
                    (char= (char s (1+ pos)) #\.))
           (incf pos 2)
           (let ((frac-digits 0))
             (loop while (and (< pos len)
                              (let ((ch (char s pos)))
                                (and (char<= #\0 ch) (char<= ch #\9))))
                   do (incf frac-digits) (incf pos))
             (when (and (plusp frac-digits)
                        (< (+ pos 2) len)
                        (char= (char s pos) #\e)
                        (let ((sgn (char s (1+ pos))))
                          (or (char= sgn #\+) (char= sgn #\-))))
               (incf pos 2)
               (let ((exp-digits 0))
                 (loop while (and (< pos len)
                                  (let ((ch (char s pos)))
                                    (and (char<= #\0 ch) (char<= ch #\9))))
                       do (incf exp-digits) (incf pos))
                 (and (= pos len) (plusp exp-digits)))))))))

(defun usd-test-non-finite-values ()
  "Return (values +inf -inf nan) as double-floats with float traps masked."
  #+allegro
  (values excl:*infinity-double* excl:*negative-infinity-double* excl:*nan-double*)
  #+sbcl
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (locally (declare (notinline /))
      (values (/ 1.0d0 0.0d0) (/ -1.0d0 0.0d0) (/ 0.0d0 0.0d0))))
  #+ccl
  (let ((old-mode (ccl:get-fpu-mode)))
    (unwind-protect
         (progn
           (ccl:set-fpu-mode :invalid nil :overflow nil :division-by-zero nil)
           (locally (declare (notinline /))
             (values (/ 1.0d0 0.0d0) (/ -1.0d0 0.0d0) (/ 0.0d0 0.0d0))))
      (apply #'ccl:set-fpu-mode old-mode)))
  ;; ECL signals division-by-zero for these quotients and has no form to
  ;; mask the trap around them; it names the three values instead.
  #+ecl
  (values ext:double-float-positive-infinity ext:double-float-negative-infinity
          (ext:nan))
  #-(or allegro sbcl ccl ecl)
  (locally (declare (notinline /))
    (values (/ 1.0d0 0.0d0) (/ -1.0d0 0.0d0) (/ 0.0d0 0.0d0))))

(defun usd-test-exact-rounding ()
  "Verify usd-number and usd-double round exact rational magnitudes rather than scaled float products."
  (let ((checks
          (list (list (geom-base::usd-number 9.4741393405665d0 12) "9.474139340567")
                (list (geom-base::usd-double 9.4741393405665d0) "9.474139340567")
                (list (geom-base::usd-number -9.4741393405665d0 12) "-9.474139340567")
                (list (geom-base::usd-double -9.4741393405665d0) "-9.474139340567")
                (list (geom-base::usd-number 3.084742623343d0 12) "3.084742623343")
                (list (geom-base::usd-double 3.084742623343d0) "3.084742623343")
                (list (geom-base::usd-number 0.000015d0 5) "0.00002")
                (list (geom-base::usd-number 1.23455d0 4) "1.2346")
                (list (geom-base::usd-number 0.27455d0 4) "0.2746")
                (list (geom-base::usd-number 0.2745098d0 4) "0.2745")
                (list (geom-base::usd-number 0.7058824d0 4) "0.7059")
                ;; Exact half-to-even ties (0.00390625 = 2^-8 at 7 places rounds to 0.0039062, even):
                (list (geom-base::usd-number 0.00390625d0 7) "0.0039062")
                (list (geom-base::usd-number -0.00390625d0 7) "-0.0039062")
                ;; Above midpoint (0.00390635 at 7 places rounds up to 0.0039064):
                (list (geom-base::usd-number 0.00390635d0 7) "0.0039064")
                ;; [1e-5, 1e5) uses shortest up to 12 places (fallback exact 12-place rounding when none round-trips); [1e5, 1e9) caps to <=17 significant digits:
                (list (geom-base::usd-double (+ 1000.0d0 (expt 2.0d0 -13))) "1000.000122070312")
                (list (geom-base::usd-double -10000.00390625d0) "-10000.00390625")
                (list (geom-base::usd-double 54321.3d0) "54321.3")
                (list (geom-base::usd-double 918936801.6d0) "918936801.6")
                (list (geom-base::usd-double 454199.2469326657d0) "454199.2469326657")
                (list (geom-base::usd-double 1234567.8901234567d0) "1234567.8901234567")
                (list (geom-base::usd-double 99999999.12345678d0) "99999999.12345678")
                (list (geom-base::usd-double 999999999.0d0) "999999999")
                ;; Band edge & boundary pins: < 1e-15 => "0"; [1e-15, 1e-5) & >= 1e9 => sci; [1e-5, 1e9) => fixed
                (list (geom-base::usd-double 0.0d0) "0")
                (list (geom-base::usd-double 5.0d-16) "0")
                (list (geom-base::usd-double -5.0d-16) "0")
                (list (geom-base::usd-double 9.999999999999999d-16) "0")
                (list (geom-base::usd-double 1.0d-5) "0.00001")
                (list (geom-base::usd-double -1.0d-5) "-0.00001")
                (list (geom-base::usd-double 1.5d-5) "0.000015")
                (list (geom-base::usd-double (+ 8500.0d0 9.0d-12)) "8500.00000000001")
                (list (geom-base::usd-double 999999999.9999999d0) "999999999.9999999")
                (list (geom-base::usd-double 1.0d-15) "1.0e-15")
                (list (geom-base::usd-double -2.5d-8) "-2.5e-8")
                (list (geom-base::usd-double 1.0d9) "1.0e+9")
                (list (geom-base::usd-double -1.25d12) "-1.25e+12")
                ;; Scientific normalization pins (unnormalized Allegro prin1 outputs):
                (list (geom-base::usd-double 1.0d11) "1.0e+11")
                (list (geom-base::usd-double -1.0d11) "-1.0e+11")
                (list (geom-base::usd-double 1.0d28) "1.0e+28")
                (list (geom-base::usd-double -1.0d28) "-1.0e+28")
                (list (geom-base::usd-double 9.999999999999999d289) "9.999999999999999e+289")
                (list (geom-base::usd-double -9.999999999999999d289) "-9.999999999999999e+289")
                ;; One double, two shortest spellings: 1.0e+23 on the Lisps that
                ;; read that spelling back as this double and prefer it.
                (list (geom-base::usd-double 9.999999999999999d22)
                      #+(or sbcl dotcl) "1.0e+23" #-(or sbcl dotcl) "9.999999999999999e+22")
                (list (geom-base::usd-double -9.999999999999999d22)
                      #+(or sbcl dotcl) "-1.0e+23" #-(or sbcl dotcl) "-9.999999999999999e+22")))
          (roundtrip-vals (list 1.0d-15 1.5d-15 1.0d-14 1.5d-13 5.0d-13 -1.5d-13
                                1.0d-6 5.0d-6 9.999999999999999d-6
                                1.0d-5 1.000000000000001d-5 1.5d-5 9.999999999999999d-5
                                (+ 8500.0d0 9.0d-12)
                                10000.0d0 10000.000000000002d0 12345.678901234567d0 54321.3d0
                                99999.99999999999d0 100000.00000000001d0 454199.2469326657d0
                                9999999.999999998d0 99999999.12345678d0 123456789.12345678d0
                                918936801.6d0 999999999.9999999d0
                                1.0d9 -1.0d9 1.0d11 -1.0d11 1.0d28 -1.0d28
                                9.999999999999999d22 -9.999999999999999d22
                                9.999999999999999d289 -9.999999999999999d289
                                1.2345678901234567d12 2.073497539351705d16)))
    (let ((bad nil))
      (dolist (c checks)
        (unless (string= (first c) (second c))
          (push c bad))
        (when (position #\e (first c) :test #'char-equal)
          (unless (usd-test-normalized-sci-p (first c))
            (push (list :unnormalized-sci-check (first c)) bad))))
      ;; Non-finite write + read-back checks (inf, -inf, nan)
      (multiple-value-bind (pinf ninf nan) (usd-test-non-finite-values)
        (flet ((safe-fmt (fn v)
                 (handler-case (funcall fn v)
                   (error (e) (format nil "ERR:~a" e)))))
          (let ((d-pinf (safe-fmt #'geom-base::usd-double pinf))
                (d-ninf (safe-fmt #'geom-base::usd-double ninf))
                (d-nan  (safe-fmt #'geom-base::usd-double nan))
                (n-pinf (safe-fmt #'geom-base::usd-number pinf))
                (n-ninf (safe-fmt #'geom-base::usd-number ninf))
                (n-nan  (safe-fmt #'geom-base::usd-number nan)))
            (dolist (pair (list (list :d-pinf d-pinf "inf")
                                (list :d-ninf d-ninf "-inf")
                                (list :d-nan  d-nan  "nan")
                                (list :n-pinf n-pinf "inf")
                                (list :n-ninf n-ninf "-inf")
                                (list :n-nan  n-nan  "nan")))
              (unless (string= (second pair) (third pair))
                (push (list :non-finite-write (first pair) :got (second pair) :expected (third pair))
                      bad)))
            (when (every (lambda (s) (member s '("inf" "-inf" "nan") :test #'string=))
                         (list d-pinf d-ninf d-nan n-pinf n-ninf n-nan))
              (let* ((usda (format nil
                                   "#usda 1.0~%def Xform \"NonFinite\" {~%    double a = ~a~%    double b = ~a~%    double c = ~a~%    double[] arr = [~a, ~a, ~a]~%}~%"
                                   d-pinf d-ninf d-nan n-pinf n-ninf n-nan))
                     (stage (geom-base:parse-usd-string usda))
                     (prim (first (geom-base::usd-collect-prims stage)))
                     (attrs (and prim (getf prim :attributes)))
                     (aval (getf (find "a" attrs :key (lambda (a) (getf a :name)) :test #'string=) :value))
                     (bval (getf (find "b" attrs :key (lambda (a) (getf a :name)) :test #'string=) :value))
                     (cval (getf (find "c" attrs :key (lambda (a) (getf a :name)) :test #'string=) :value))
                     (arrval (getf (find "arr" attrs :key (lambda (a) (getf a :name)) :test #'string=) :value)))
                (unless (and (eql aval 1.0d308)
                             (eql bval -1.0d308)
                             (eql cval 0.0d0)
                             (equal arrval (list 1.0d308 -1.0d308 0.0d0)))
                  (push (list :non-finite-read aval bval cval arrval) bad)))))))
      ;; Edge band-notation checks (must use sci outside [1e-5, 1e9) and fixed inside)
      (dolist (v (list 1.0d-15 1.5d-13 5.0d-13 5.0d-6 9.999999999999999d-6 1.0d9 1.2345678901234567d12))
        (let ((s (geom-base::usd-double v)))
          (unless (position #\e s :test #'char-equal)
            (push (list :expected-sci v s) bad))
          (when (position #\e s :test #'char-equal)
            (unless (usd-test-normalized-sci-p s)
              (push (list :unnormalized-sci-edge v s) bad)))))
      (dolist (v (list 1.0d-5 1.000000000000001d-5 1.5d-5 9.999999999999999d-5 999999999.9999999d0))
        (let ((s (geom-base::usd-double v)))
          (when (position #\e s :test #'char-equal)
            (push (list :expected-fixed v s) bad))))
      (let ((*read-default-float-format* 'double-float)
            (sweep (copy-list roundtrip-vals)))
        (dolist (lo '(1d3 1d4 1d5 1d6 1d7 1d8))
          (let ((base-sig #.(ash 1 52))
                (hi-limit (* 10.0d0 lo)))
            (multiple-value-bind (_sig lo-exp _sign) (integer-decode-float lo)
              (declare (ignore _sig _sign))
              (dotimes (i 800)
                (let* ((mant (+ base-sig (mod (* i 5629499534213) base-sig)))
                       (cand (scale-float (float mant 1.0d0) (+ lo-exp (mod i 4))))
                       (v (if (>= cand hi-limit) (/ cand 2.0d0) cand))
                       (signed (if (oddp i) (- v) v)))
                  (when (<= lo (abs signed) (- hi-limit 1.0d-4))
                    (push signed sweep)))))))
        (let ((base-sig #.(ash 1 52)))
          (multiple-value-bind (_sig e13 _sign) (integer-decode-float 8192.0d0)
            (declare (ignore _sig _sign))
            (dotimes (i 260)
              (let* ((mant (+ base-sig (mod (* i 67553994410557) (floor (* base-sig 113) 512))))
                     (v (scale-float (float mant 1.0d0) e13))
                     (signed (if (oddp i) (- v) v)))
                (when (and (<= 8192.0d0 (abs signed)) (< (abs signed) 1.0d4))
                  (push signed sweep))))))
        (dolist (v sweep)
          (let* ((s (geom-base::usd-double v))
                 (back (read-from-string s))
                 (back-ok (and (or (integerp back) (typep back 'double-float))
                               (eql v (coerce back 'double-float))))
                 (abs-v (abs v))
                 (below-1e4? (and (>= abs-v 1.0d-5) (< abs-v 1.0d4))))
            (cond
              ((or (not below-1e4?) back-ok)
               (unless back-ok
                 (push (list :roundtrip v s back) bad)))
              (t
               (unless (string= s (geom-base::usd-number v 12))
                 (push (list :not-exact-12 v s (geom-base::usd-number v 12)) bad))))
            (when (position #\e s :test #'char-equal)
              (unless (usd-test-normalized-sci-p s)
                (push (list :unnormalized-sci v s) bad)))
            (let ((dot (position #\. s)))
              (when (and dot (null (position #\e s :test #'char-equal)))
                (let* ((neg? (char= (char s 0) #\-))
                       (start (if neg? 1 0))
                       (frac-len (- (length s) dot 1))
                       (int-part (parse-integer s :start start :end dot))
                       (frac-int (parse-integer s :start (1+ dot)))
                       (scale-k (expt 10 frac-len))
                       (cur-int (+ (* int-part scale-k) frac-int))
                       (cur-rat (* (if neg? -1 1) (/ cur-int scale-k)))
                       (nbr-lo (float (* (if neg? -1 1) (/ (1- cur-int) scale-k)) 1.0d0))
                       (nbr-hi (float (* (if neg? -1 1) (/ (1+ cur-int) scale-k)) 1.0d0))
                       (rv (rational v)))
                  (when (and back-ok (eql nbr-lo v)
                             (< (abs (- rv (* (if neg? -1 1) (/ (1- cur-int) scale-k))))
                                (abs (- rv cur-rat))))
                    (push (list :not-nearest-lo v s) bad))
                  (when (and back-ok (eql nbr-hi v)
                             (< (abs (- rv (* (if neg? -1 1) (/ (1+ cur-int) scale-k))))
                                (abs (- rv cur-rat))))
                    (push (list :not-nearest-hi v s) bad))
                  (when (and (not back-ok) below-1e4?)
                    (let* ((s12 (expt 10 12))
                           (m12 (round (* (rational abs-v) s12))))
                      (when (or (eql (float (* (if neg? -1 1) (/ (1- m12) s12)) 1.0d0) v)
                                (eql (float (* (if neg? -1 1) (/ m12 s12)) 1.0d0) v)
                                (eql (float (* (if neg? -1 1) (/ (1+ m12) s12)) 1.0d0) v))
                        (push (list :missed-12-place-roundtrip v s) bad))))
                  (let* ((trunc-frac (if (> frac-len 1)
                                         (parse-integer s :start (1+ dot) :end (1- (length s)))
                                         0))
                         (scale-1 (expt 10 (max 0 (1- frac-len))))
                         (trunc-int (+ (* int-part scale-1) trunc-frac))
                         (n1 (float (* (if neg? -1 1) (/ trunc-int scale-1)) 1.0d0))
                         (n2 (float (* (if neg? -1 1) (/ (1+ trunc-int) scale-1)) 1.0d0)))
                    (when (or (eql n1 v) (eql n2 v))
                      (push (list :not-shortest v s n1 n2) bad)))))))))
      (or (nreverse bad) :ok))))

(define-object usd-test-subdiv-cube (ifs-output-mixin base-object)
  :input-slots
  ((size 10)
   (display-controls '(:color :orange
                       :subdivision-scheme :catmull-clark
                       :crease-indices (0 1)
                       :crease-lengths (2)
                       :crease-sharpnesses (2.5))))
  :computed-slots
  ((polygons-for-ifs
    (let* ((s (* 0.5d0 (the size)))
           (v (vector (make-point (- s) (- s) (- s)) (make-point s (- s) (- s))
                      (make-point s s (- s)) (make-point (- s) s (- s))
                      (make-point (- s) (- s) s) (make-point s (- s) s)
                      (make-point s s s) (make-point (- s) s s))))
      (mapcar #'(lambda (quad) (mapcar #'(lambda (i) (svref v i)) quad))
              '((0 3 2 1) (4 5 6 7) (0 1 5 4) (2 3 7 6) (1 2 6 5) (3 0 4 7)))))))

(defun usd-test-sanitization ()
  (let ((cases (list (list "normalName" "normalName")
                     (list "123-part" "_123_part")
                     (list "def" "def_prim")
                     (list "class" "class_prim")
                     (list "a/b \"quoted\"" "a_b__quoted")
                     (list "" "Object"))))
    (let ((bad nil))
      (dolist (c cases)
        (let ((got (geom-base::usd-prim-name (first c))))
          (unless (string= got (second c))
            (push (list (first c) :got got :expected (second c)) bad))))
      (or (nreverse bad) :ok))))

(defun usd-test-usdz-alignment ()
  "Exercise pure-CL USDZ packaging across all tricky filename lengths (including
padding remainders 1, 2, and 3 mod 64 that require the +64 extra-field wrap)."
  (let* ((box (make-object 'box :width 10 :length 10 :height 10))
         (usda (usd-string box :up-axis :y))
         (entries (cons (cons "scene.usda" usda)
                        (loop for len from 1 to 68
                              collect (cons (format nil "~a.bin" (make-string len :initial-element #\a))
                                            (make-array 17 :element-type '(unsigned-byte 8)
                                                           :initial-element (mod len 256))))))
         (archive (pack-usdz entries)))
    (multiple-value-bind (ok? report) (verify-usdz-octets archive)
      (if (and ok?
               (getf report :aligned?)
               (getf report :crc-ok?)
               (getf report :uncompressed?)
               (= (length (getf report :entries)) 69))
          :ok
          (list :failed report)))))

(define-object usd-writer-test ()
  :computed-slots
  ((regression-test-data
    (let* ((asm (make-object 'usd-test-assembly))
           (asm-usda (usd-string asm))
           (native-box (usd-string (make-object 'box :width 10 :length 20 :height 30) :native-primitives? t))
           (native-sph (usd-string (make-object 'sphere :radius 7) :native-primitives? t))
           (native-cyl (usd-string (make-object 'cylinder :radius 5 :length 20) :native-primitives? t))
           (native-cone (usd-string (make-object 'cone :radius-1 6 :radius-2 0 :length 15) :native-primitives? t))
           (line-usda (usd-string (make-object 'line :start (make-point 0 0 0) :end (make-point 10 5 2))))
           (poly-usda (usd-string (make-object 'global-polyline
                                               :vertex-list (list (make-point 0 0 0) (make-point 5 0 0)
                                                                  (make-point 5 5 0)))))
           (subdiv-usda (usd-string (make-object 'usd-test-subdiv-cube)))
           (mesh-usda (usd-string (make-object 'mesh-solid
                                               :vertices (vector (make-point 0 0 0) (make-point 4 0 0)
                                                                 (make-point 0 4 0) (make-point 0 0 4))
                                               :triangles (vector '(0 2 1) '(0 1 3) '(1 2 3) '(0 3 2)))))
           (solids? (usd-test-solids-kernel?))
           ;; a planar surface is the solids kernel's to make
           (surf-usda (when solids?
                        (usd-string (make-object 'surf:rectangular-surface :width 20 :length 15))))
           (brep-obj (when solids? (make-object 'surf:box-solid :width 20 :length 15 :height 10)))
           (brep-both-usda (when solids? (usd-string brep-obj)))
           (brep-mesh-usda (when solids? (usd-string brep-obj :representation :mesh)))
           (brep-only-usda (when solids? (usd-string brep-obj :representation :brep)))
           (surf-crv-usda (usd-string (make-object 'surf:linear-curve
                                                   :start (make-point 0 0 0)
                                                   :end (make-point 10 5 2))))
           (sub-brep-usda (when solids?
                            (usd-string (make-object 'surf:subtracted-solid
                                                     :brep (make-object 'surf:box-solid :width 10 :length 10 :height 10)
                                                     :other-brep (make-object 'surf:cylinder-solid :radius 2.5 :length 14)))))
           (sub-mesh-usda (when (mesh-boolean-available?)
                            (usd-string (make-object 'subtracted-mesh
                                                     :mesh (make-object 'box :width 10 :length 10 :height 10)
                                                     :other-mesh (make-object 'cylinder :radius 3 :length 14)))))
           (drw-usda (usd-string (make-object 'gwl:web-drawing
                                              :object-roots (list (make-object 'box :width 10 :length 20 :height 5
                                                                               :display-controls '(:color :blue))))))
           (phys-box (when solids?
                       (make-object 'surf:box-solid :width 2 :length 4 :height 6
                                                    :center (make-point 10 20 30)
                                                    :orientation (alignment :right (make-vector 1 1 0)
                                                                            :top (make-vector 0 0 1)))))
           (phys-usda (when solids? (usd-string phys-box :physics? t)))
           (var-small (make-object 'box :width 10 :length 10 :height 10 :display-controls '(:color :red)))
           (var-large (make-object 'box :width 20 :length 10 :height 15 :display-controls '(:color :blue)))
           (var-usda (usd-string var-small
                                 :variants (list (list "size" :default "small"
                                                       :choices (list (cons "small" var-small)
                                                                      (cons "large" var-large))))))
           (brep-exact? (and solids? (surf:usd-brep-export-available? (the-object brep-obj geometry-kernel))))
           (brep-usdz (when solids? (usdz-octets brep-obj)))
           (yup-usda (usd-string (make-object 'box :width 10 :length 10 :height 10) :up-axis :y))
           (z-octets (usdz-octets asm))
           (sph (make-object 'sphere :radius 5))
           (sph-12 (usd-string sph :sections 12))
           (sph-24 (usd-string sph :sections 24))
           (sph-stl-24 (let ((*stl-sections* 24)) (usd-string sph)))
           (sph-def (usd-string sph))
           (sph-48 (usd-string sph :sections 48))
           (ring (make-object 'usd-test-sphere-ring))
           (ring-dedup (usd-string ring))
           (ring-dedup-stage (geom-base:parse-usd-string ring-dedup))
           (ring-dedup-meshes (geom-base::usd-collect-prims ring-dedup-stage :type "Mesh"))
           (ring-usdz (usdz-octets ring))
           (torus-ring-usda (usd-string (make-object 'usd-test-torus-ring)))
           (torus-ring-fc (usd-test-mesh-face-counts torus-ring-usda))
           (collision-usda (usd-string (make-object 'usd-test-proto-collision-asm) :sections 24))
           (collision-fc (usd-test-mesh-face-counts collision-usda))
           (tmp-usda (merge-pathnames (format nil "gendl-usd-test-~d.usda" (get-universal-time))
                                      (uiop:temporary-directory)))
           (tmp-usdz (merge-pathnames (format nil "gendl-usd-test-~d.usdz" (get-universal-time))
                                      (uiop:temporary-directory)))
           (write-usda-ok?
             (unwind-protect
                  (let ((doc-utf8 "Gendl — µm"))
                    (multiple-value-bind (p sz) (write-usd ring tmp-usda :doc doc-utf8)
                      (let ((file-bytes (with-open-file (in p :element-type '(unsigned-byte 8))
                                          (file-length in)))
                            (str-len (length (usd-string ring :doc doc-utf8))))
                        (and (probe-file p)
                             (= sz file-bytes)
                             (> sz str-len)
                             (= (length (usd-test-mesh-face-counts
                                         (uiop:read-file-string p :external-format :utf-8)))
                                10)))))
               (when (probe-file tmp-usda) (ignore-errors (delete-file tmp-usda)))))
           (write-usdz-ok?
             (unwind-protect
                  (multiple-value-bind (p sz) (write-usd ring tmp-usdz)
                    (and (probe-file p) (> sz 100)
                         (nth-value 0 (verify-usdz-octets (geom-base::%usdz-ensure-octets p)))))
               (when (probe-file tmp-usdz) (ignore-errors (delete-file tmp-usdz))))))
      (list
       :assembly
       (usd-test-check asm-usda
                       "#usda 1.0" 1
                       "upAxis = \"Z\"" 1
                       "metersPerUnit = 0.001" 1
                       "class \"_Prototypes\"" 1
                       "instanceable = true" 3
                       "prepend references = </_Prototypes/RollerUnit>" 3
                       "def Scope \"Looks\"" 1
                       "UsdPreviewSurface" '(:>= 2)
                       "gendl:input_bay_width = 80" 1
                       "gendl:material = \"6061-T6\"" 1
                       "sysml:requirementId = \"REQ-042\"" 1)
       :native-box (usd-test-check native-box "def Cube \"Box\"" 1 "xformOp:scale = (5, 10, 15)" 1)
       :native-sphere (usd-test-check native-sph "def Sphere \"Sphere\"" 1 "double radius = 7" 1)
       :native-cylinder (usd-test-check native-cyl "def Cylinder \"Cylinder\"" 1 "double radius = 5" 1 "double height = 20" 1)
       :native-cone (usd-test-check native-cone "def Cone \"Cone\"" 1 "double radius = 6" 1 "double height = 15" 1)
       :line (usd-test-check line-usda "def BasisCurves \"Line\"" 1 "uniform token type = \"linear\"" 1)
       :polyline (usd-test-check poly-usda "def BasisCurves \"Polyline\"" 1 "int[] curveVertexCounts = [3]" 1)
       :subdiv (usd-test-check subdiv-usda
                               "def Mesh \"SubdivMesh\"" 1
                               "uniform token subdivisionScheme = \"catmullClark\"" 1
                               "int[] faceVertexCounts = [4, 4, 4, 4, 4, 4]" 1
                               "int[] creaseIndices = [0, 1]" 1
                               "float[] creaseSharpnesses = [2.5]" 1)
       :mesh-solid (usd-test-check mesh-usda "def Mesh \"Mesh\"" 1 "int[] faceVertexCounts = [3, 3, 3, 3]" 1)
       :nurbs-surface (usd-test-with-solids
                        (usd-test-check surf-usda
                                        "def NurbsPatch \"NurbsSurface\"" 1
                                        "int uVertexCount = " 1
                                        "int vVertexCount = " 1
                                        "double[] uKnots = [" 1
                                        "double[] vKnots = [" 1))
       :brep-both (usd-test-with-solids
                    (usd-test-check brep-both-usda
                                    "def Mesh \"Mesh\"" 1
                                    "gendl:representationMode = \"both\"" 1
                                    "gendl:faceCount = 6" 1))
       :brep-mesh (usd-test-with-solids
                    (usd-test-check brep-mesh-usda
                                    "def Mesh \"Mesh\"" 1
                                    "gendl:representationMode = \"mesh\"" 1))
       :brep-only (usd-test-with-solids
                    (if brep-exact?
                        (usd-test-check brep-only-usda
                                        "def BrepArray \"Brep\"" 1
                                        "def Mesh " 0
                                        "BrepSurfacePlaneAPI" '(:>= 2)
                                        "string source = \"Gendl\"" 1)
                        (usd-test-check brep-only-usda
                                        "gendl:representationMode = \"brep\"" 1
                                        "gendl:exactBrepPending = true" 1)))
       :brep-exact-array (usd-test-with-solids
                           (if brep-exact?
                               (usd-test-check brep-both-usda
                                               "def BrepArray \"Brep\"" 1
                                               "def Mesh \"Mesh\"" 1
                                               ;; the prim is named for the class, in the case
                                               ;; the Lisp reads symbols (BOX_SOLID, or box_solid
                                               ;; on an Allegro in modern mode)
                                               (format nil "custom rel BrepSource = </World/~a/Brep>"
                                                       (geom-base::usd-prim-name (symbol-name 'surf:box-solid)))
                                               1
                                               "BrepPointAPI:vertexPoint" 1
                                               "BrepCurve3dNurbAPI:edge3dNurb" 1
                                               "BrepSurfacePlaneAPI" '(:>= 2))
                               ;; Older SMLib kernel (e.g., 8.11.0) without GendlUsdBrep_* exports:
                               ;; step aside cleanly while confirming mesh fallback works.
                               (usd-test-check brep-both-usda "def Mesh \"Mesh\"" 1)))
       :physics-jacobi
       (let* ((phys (and solids? (geom-base::usd-object-physics-data phys-box)))
              (diag (sort (copy-list (getf phys :diagonal-inertia)) #'>))
              (mass (getf phys :mass))
              (com (getf phys :center-of-mass))
              (ok-nums (and (numberp mass) (< (abs (- mass 48d0)) 1d-6)
                            (= (length diag) 3)
                            (< (abs (- (first diag) 208d0)) 1d-5)
                            (< (abs (- (second diag) 160d0)) 1d-5)
                            (< (abs (- (third diag) 80d0)) 1d-5)
                            (every #'(lambda (c) (< (abs c) 1d-6)) com)))
              (str-chk (usd-test-check phys-usda
                                       "PhysicsRigidBodyAPI" 1
                                       "PhysicsMassAPI" 1
                                       "PhysicsCollisionAPI" 1
                                       "float physics:mass = 48" 1
                                       "point3f physics:centerOfMass = " 1
                                       "float3 physics:diagonalInertia = " 1
                                       "quatf physics:principalAxes = " 1)))
         (usd-test-with-solids
           (if (and ok-nums (eq str-chk :ok)) :ok (list :nums ok-nums :str str-chk :phys phys))))
       :variants (usd-test-check var-usda
                                 "prepend variantSets = [\"size\"]" 1
                                 "string size = \"small\"" 1
                                 "variantSet \"size\" = {" 1
                                 "\"small\" {" 1
                                 "\"large\" {" 1
                                 "def Material \"Mat_red\"" 1
                                 "def Material \"Mat_blue\"" 1)
       :brep-usdz (usd-test-with-solids
                    (if (nth-value 0 (verify-usdz-octets brep-usdz)) :ok :failed))
       :surf-curve (usd-test-check surf-crv-usda "def BasisCurves " 1)
       :sub-brep (usd-test-with-solids
                   (usd-test-check sub-brep-usda "def Mesh \"Mesh\"" 1 "gendl:faceCount = " 1))
       :sub-mesh (mesh-test-with-engine
                   (usd-test-check sub-mesh-usda "def Mesh \"Mesh\"" 1))
       :drawing-cameras (usd-test-check drw-usda "def Scope \"Cameras\"" 1 "def Camera \"View_TRIMETRIC\"" 1 "def Material \"Mat_blue\"" 1)
       :y-up (usd-test-check yup-usda "upAxis = \"Y\"" 1 "def Xform \"ZUpToYUp\"" 1 "xformOp:rotateX = -90" 1)
       :sanitization (usd-test-sanitization)
       :usdz-single (if (nth-value 0 (verify-usdz-octets z-octets)) :ok :failed)
       :usdz-alignment (usd-test-usdz-alignment)
       :compact-numbers (usd-test-compact-numbers)
       :uniform-normals (usd-test-check mesh-usda "interpolation = \"uniform\"" 1)
       :sections-control (let ((fc-12 (usd-test-mesh-face-counts sph-12))
                              (fc-24 (usd-test-mesh-face-counts sph-24))
                              (fc-stl-24 (usd-test-mesh-face-counts sph-stl-24))
                              (fc-def (usd-test-mesh-face-counts sph-def)))
                          (if (and (eq (usd-test-check sph-12 "#usda 1.0" 1 "def Mesh \"Mesh\"" 1) :ok)
                                   (eq (usd-test-check sph-def "#usda 1.0" 1 "def Mesh \"Mesh\"" 1) :ok)
                                   (eq (usd-test-check sph-48 "#usda 1.0" 1 "def Mesh \"Mesh\"" 1) :ok)
                                   (equal fc-12 '(120))
                                   (equal fc-24 '(528))
                                   (equal fc-stl-24 '(528))
                                   (equal fc-def '(9024))
                                   (< (length sph-12) (length sph-24) (length sph-48) (length sph-def)))
                              :ok
                              (list :fc12 fc-12 :fc24 fc-24 :fcstl24 fc-stl-24 :fcdef fc-def)))
       :triangle-budget-bound (usd-test-triangle-budget)
       :auto-mesh-deduplication
       (let ((chk (usd-test-check ring-dedup
                                  "class \"_Prototypes\"" 1
                                  "instanceable = true" 10
                                  "def Mesh \"Mesh\"" 1))
             (paths (mapcar #'(lambda (m) (getf m :path)) ring-dedup-meshes)))
         (if (and (eq chk :ok)
                  (= (length ring-dedup-meshes) 10)
                  (= (length (remove-duplicates paths :test #'string=)) 10)
                  (every #'(lambda (p)
                             (and (stringp p)
                                  (>= (length p) 7)
                                  (string= p "/World/" :end1 7)))
                         paths)
                  (nth-value 0 (verify-usdz-octets ring-usdz)))
             :ok
             (list :chk chk :meshes (length ring-dedup-meshes) :paths paths)))
       :write-usd-stream (if (and write-usda-ok? write-usdz-ok?)
                             :ok
                             (list :usda write-usda-ok? :usdz write-usdz-ok?))
       :root-path-omitted-on-root (usd-test-check asm-usda
                                                 "gendl:rootPath = \"NIL\"" 0
                                                 (format nil "gendl:rootPath = \"_~a_\"" (symbol-name 'frame)) 1)
       :prototype-no-collision (if (equal collision-fc '(528 528 12 12))
                                   :ok
                                   (list :collision-fc collision-fc))
       :physics-7-decimals (if (and (string= (geom-base::usd-number 1.4d-5) "0.000014")
                                    (string= (geom-base::usd-number 0.12345678d0) "0.1234568")
                                    (search "0.12346"
                                            (usd-string (make-object 'mesh-solid
                                                                     :vertices (vector (make-point 0.12345678d0 0 0)
                                                                                       (make-point 4 0 0)
                                                                                       (make-point 0 4 0)
                                                                                       (make-point 0 0 4))
                                                                     :triangles (vector '(0 2 1) '(0 1 3) '(1 2 3) '(0 3 2))))))
                               :ok
                               :failed)
       :torus-auto-dedup (let ((key (geom-base::usd-primitive-mesh-cache-key
                                       (make-object 'torus :major-radius 10 :minor-radius 2) 24))
                                 (chk (usd-test-check torus-ring-usda
                                                      "class \"_Prototypes\"" 1
                                                      "instanceable = true" 10
                                                      "def Mesh \"Mesh\"" 1)))
                           (if (and key (eq (first key) :torus)
                                    (eq chk :ok)
                                    (= (length torus-ring-fc) 10))
                               :ok
                               (list :key key :chk chk :count (length torus-ring-fc))))
       :usdz-zip32-limits (usd-test-usdz-zip32-limits)
       :exact-decimal-rounding (usd-test-exact-rounding))))))

(register-test-definition 'usd-writer-test)
