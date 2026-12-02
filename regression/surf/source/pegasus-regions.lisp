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
;; read, and in usd-brep v1.0.1 the healer's merging of coincident
;; vertices comes out differently according to where the allocator puts a
;; block of memory: the older file reads as 425 edges in one process and
;; 431 in another, and everything after follows.  A file saved by this
;; kernel carries its healer version and is read as it stands.  So this
;; test reads the copy, and what it asserts is exact.  When the healer is
;; fixed the older file can be read here too, and should then give these
;; same answers; until then a test on it could only be loose or flaky.
;;
;; The test judges for itself and answers :ok or what it got.  There is no
;; formula for this part's volume, so what is held is topology, which is
;; exact for a file read as it stands, and one thing any kernel must agree
;; on: the regions together are the solid.
;;
;;   - one solid, of 192 faces and 425 edges;
;;   - two filled regions, of 132 and 61 faces, 319 and 140 edges;
;;   - 132 + 61 is 192 + 1: one face lies between the two regions and
;;     belongs to both;
;;   - the two regions' volumes add up to the solid's volume, to within
;;     *pr-volumes*, 1e-5 of it: each of the three is integrated to the
;;     kernel's own tolerance, and the sum comes out 1.1e-6 from the whole.
;;
;; Like the other tests here that need the kernel with solids: without one
;; every case answers :ok unasked, and :kernel-missing where GENDL_SOLIDS
;; says one is expected.
;;

(defparameter *pr-volumes* 1d-5)

(defparameter *pr-cases*
  '(:one-solid :faces :edges :filled-regions :region-faces :region-edges
    :one-face-between :volumes-add-up)
  "The cases of pegasus-regions-test, in the order its data lists them.")

(define-object pegasus-regions-test (base-object)

  :computed-slots
  ((kernel (or (wk-kernel) *geometry-kernel*))

   (regression-test-data
    (cond ((wk-kernel)
           (if (equal (plist-keys (the checks)) *pr-cases*)
               (the checks)
               (list :cases-out-of-step (plist-keys (the checks)))))
          (t (let ((answer (if (wk-kernel-expected?) :kernel-missing :ok)))
               (loop for key in *pr-cases* append (list key answer))))))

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
         :file-name (merge-pathnames "pegasus-subtracted-resaved.iwp"
                                     (gethash (the type) gdl-lift-utils:*input-directories-hash*)))
   (regioned :type 'regioned-solid
             :geometry-kernel (the kernel)
             :brep (the solid))))

(register-test-definition 'pegasus-regions-test)
