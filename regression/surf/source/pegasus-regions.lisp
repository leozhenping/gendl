;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl-lift-tests)

;;
;; A solid of many faces read from a native file and split into its
;; regions (regioned-solid): a part that no test builds for itself.
;;
;; THE FILE, ../inputs/pegasus-subtracted-resaved.iwp, is described in
;; ../inputs/README.md: a solid produced from public test data of the
;; European PEGASUS project, saved again by this kernel.
;;
;; WHY THE SAVED-AGAIN COPY AND NOT THE OLDER FILE IT WAS MADE FROM.  A
;; native file written before the kernel had a healer is healed when it is
;; read, and the healer changes this one.  In usd-brep v1.0.1 its merging
;; of coincident vertices came out differently according to where the
;; allocator put a block of memory: the older file read as 425 edges in one
;; process and 431 in another, and everything after followed.  v1.0.2
;; mended that, and reads the older file the same way every time, but as a
;; model that has lost its regions: one filled region, where the file's own
;; tables record a void and two filled ones.  A file saved by this kernel
;; carries its healer version and is read as it stands, by v1.0.1 and by
;; v1.0.2 alike.  So this test reads the copy, which v1.0.1 saved from a
;; reading that kept the regions, and what it asserts is exact.
;;
;; The test judges for itself and answers :ok or what it got.  There is no
;; formula for this part's volume, so what is held is topology, which is
;; exact for a file read as it stands, and one thing any kernel must agree
;; on: the regions together are the solid.
;;
;;   - one solid, of 192 faces and 425 edges;
;;   - two filled regions, of 132 and 61 faces, 319 and 140 edges;
;;   - 132 + 61 is 192 + 1 (the case :one-face-between, named before the
;;     faces were counted one by one): two faces lie between the two
;;     regions and belong to both, and one face lies in the void inside the
;;     part and belongs to neither, so 132 + 61 - 2 + 1 is 192;
;;   - the two regions' volumes add up to the solid's volume, to within
;;     *pr-volumes*, 1e-5 of it: each of the three is integrated to the
;;     kernel's own tolerance, and the sum comes out 1.1e-6 from the whole.
;;
;; Like the other tests here that need the kernel with solids: without one
;; every case answers :ok unasked, and :kernel-missing where GENDL_SOLIDS
;; says one is expected.
;;
;; A KERNEL OLDER THAN THE FILE is not asked either.  A native file says
;; in its first lines which version of the format it is written in
;; (pr-database-version), and a kernel cannot read a version newer than
;; the one it writes.  The test has the kernel write a small file of its
;; own and compares the two versions: where the kernel's is the older,
;; every case answers :ok unasked, as where there is no kernel.  That is
;; the case for a program built on an earlier SMLib (which writes version
;; 40) running this suite; this file is version 42.
;;

(defparameter *pr-volumes* 1d-5)

(defun pr-database-version (file)
  "The version of the native file format FILE is written in, or nil if its
summary does not say: the millions of the first count there, as in
'//   (1) 42000000 Curves'."
  (with-open-file (in file :if-does-not-exist nil)
    (when in
      (loop repeat 6
            for line = (read-line in nil)
            while line
            do (let ((at (search "(1)" line)))
                 (when at
                   (let ((count (parse-integer line :start (+ at 3) :junk-allowed t)))
                     (return (and count (floor count 1000000))))))))))

(defparameter *pr-cases*
  '(:one-solid :faces :edges :filled-regions :region-faces :region-edges
    :one-face-between :volumes-add-up)
  "The cases of pegasus-regions-test, in the order its data lists them.")

(define-object pegasus-regions-test (base-object)

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (regression-test-data
    (cond ((not (wk-kernel))
           (let ((answer (if (wk-kernel-expected?) :kernel-missing :ok)))
             (loop for key in *pr-cases* append (list key answer))))
          ;; a kernel older than the file: not asked
          ((not (the kernel-reads-file?))
           (loop for key in *pr-cases* append (list key :ok)))
          ((equal (plist-keys (the checks)) *pr-cases*) (the checks))
          (t (list :cases-out-of-step (plist-keys (the checks))))))

   (file-name (merge-pathnames "pegasus-subtracted-resaved.iwp"
                               (gethash (the type) gdl-lift-utils:*input-directories-hash*)))

   ;; the version of the format the kernel itself writes
   (kernel-database-version
    (let ((file (namestring (glisp:temporary-file :extension "iwp"))))
      (unwind-protect
           (progn (with-format (native file) (write-the probe cad-output))
                  (pr-database-version file))
        (when (probe-file file) (delete-file file)))))

   ;; nil only when both versions are known and the kernel's is the older
   (kernel-reads-file?
    (let ((kernel (the kernel-database-version))
          (file (pr-database-version (the file-name))))
      (not (and kernel file (< kernel file)))))

   (solid (the file (breps 0)))
   (regions (list-elements (the regioned breps)))

   (checks
    (let ((region-faces (sort (mapcar #'ss-faces (the regions)) #'<))
          (region-edges (sort (mapcar #'ss-edges (the regions)) #'<)))
      (list
       :one-solid (ss-count (the file breps number-of-elements) 1)
       :faces (ss-count (ss-faces (the solid)) 192)
       :edges (ss-count (ss-edges (the solid)) 425)
       :filled-regions (ss-count (length (the regions)) 2)
       :region-faces (if (equal region-faces '(61 132)) :ok (list :got region-faces))
       :region-edges (if (equal region-edges '(140 319)) :ok (list :got region-edges))
       :one-face-between (ss-count (- (reduce #'+ region-faces) (ss-faces (the solid))) 1)
       :volumes-add-up
       (ss-number (reduce #'+ (mapcar #'(lambda (region) (the-object region volume)) (the regions)))
                  (the solid volume)
                  *pr-volumes*)))))

  :hidden-objects
  ((file :type 'native-reader
         :geometry-kernel (the kernel)
         :file-name (the file-name))
   (probe :type 'box-solid
          :geometry-kernel (the kernel)
          :width 1 :length 1 :height 1)
   (regioned :type 'regioned-solid
             :geometry-kernel (the kernel)
             :brep (the solid))))

(register-test-definition 'pegasus-regions-test)
