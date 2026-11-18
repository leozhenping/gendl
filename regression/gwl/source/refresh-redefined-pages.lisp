;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;
;; gwl:refresh-redefined-pages! (gwl/ajax/source/datastar.lisp), the
;; class-redefinition hook that calls update! on the live page roots of
;; redefined classes when gwl:*refresh-pages-on-redefinition?* is set.
;; The tests call it by hand with a list of classes, so nothing sleeps
;; and no thread is made: gwl:*class-redefinition-hooks* is bound to nil
;; while they define and amend, which keeps the settle thread from
;; starting, and the switch is bound, never set.  Each puts its roots
;; in gwl:*instance-hash-table* as publish-shared does, a list of the
;; root, and takes them out again.
;;
;; The pages are of two packages of their own.  The function refreshes a
;; root of a redefined class and a root whose type is of a redefined
;; class's package, so pages defined in gwl-lift-tests would have had
;; every other test's roots refreshed with them, and a root that must be
;; left alone has to be of another package.  The names are long because
;; these packages use gwl's, whose exports a short name could be.
;;
;; Each test defines the pages again, which takes an earlier test's
;; amendment away.  The suite compares numbers loosely, so everything
;; here is a keyword, a string, or T or NIL.
;;

(gwl:define-package :gwl-lift-refreshed
  (:export #:define-refreshed-pages #:amend-refreshed-page
           #:refreshed-page #:same-package-page #:faulty-page))

(gwl:define-package :gwl-lift-bystander
  (:export #:define-bystander-pages #:bystander-page #:borrowing-page))


(in-package :gwl-lift-refreshed)

(defun define-refreshed-pages ()
  (eval '(define-object refreshed-part ()
          :input-slots ((size 1))))
  (eval '(define-object refreshed-page (base-html-sheet)
          :input-slots ((remark "as made"))
          :computed-slots ((motto :before))
          :objects ((first-part :type 'refreshed-part))))
  ;; of the same package, and nothing else in common
  (eval '(define-object same-package-page (base-html-sheet)
          :computed-slots ((motto :same-package))))
  ;; a page that cannot be updated
  (eval '(define-object faulty-page (refreshed-page)
          :functions ((update! (&rest arguments)
                               (error "~s does not update (~s)." self arguments))))))

(defun amend-refreshed-page ()
  "What a hot-load does to refreshed-page: a slot answers differently and
there is one more child."
  (eval '(define-object-amendment refreshed-page ()
          :computed-slots ((motto :after))
          :objects ((second-part :type 'refreshed-part)))))


(in-package :gwl-lift-bystander)

(defun define-bystander-pages ()
  ;; nothing of the other package: must be left alone
  (eval '(define-object bystander-page (base-html-sheet)
          :computed-slots ((motto :bystander))))
  ;; of this package, and a refreshed-page by inheritance
  (eval '(define-object borrowing-page (gwl-lift-refreshed:refreshed-page))))


(in-package :gwl-lift-tests)

(defun refresh-test-root (type key)
  "A page root of TYPE, in the instance table under KEY."
  (let ((root (make-object type :instance-id key)))
    (setf (gethash key *instance-hash-table*) (list root))
    root))

(defmacro with-refresh-test-roots ((&rest keys) &body body)
  "BODY with no redefinition hooks and nothing written to *error-output*;
the roots under KEYS are taken out of the instance table afterwards."
  `(let ((*class-redefinition-hooks* nil)
         (*error-output* (make-broadcast-stream)))
     (unwind-protect (progn ,@body)
       (dolist (key ',keys) (remhash key *instance-hash-table*)))))

(defun refresh-test-state (page)
  "What PAGE answers for its children and for a plain computed slot."
  (list :children (mapcar #'(lambda (child) (make-keyword (the-object child name-for-display)))
                          (the-object page children))
        :motto (the-object page motto)))

(defun refresh-test-call (switch classes)
  "refresh-redefined-pages! on CLASSES with the switch bound to SWITCH:
a list of its two values."
  (let ((*refresh-pages-on-redefinition?* switch))
    (multiple-value-list (refresh-redefined-pages! classes))))

(defun refresh-test-classes ()
  (list (find-class 'gwl-lift-refreshed:refreshed-page)))


;;
;; 1. A root that had answered before the amendment answers the same
;; after it with the switch off, and what the definition says with it on.
;;
(defun refresh-pages-fresh-and-stale-results ()
  (let ((registered? (and (member 'refresh-redefined-pages! *class-redefinition-hooks*) t))
        (off-by-default? (null *refresh-pages-on-redefinition?*)))
    (with-refresh-test-roots (:refresh-pages-1)
      (gwl-lift-refreshed:define-refreshed-pages)
      (let* ((page (refresh-test-root 'gwl-lift-refreshed:refreshed-page :refresh-pages-1))
             (before (refresh-test-state page)))
        (gwl-lift-refreshed:amend-refreshed-page)
        (let* ((off (refresh-test-call nil (refresh-test-classes)))
               (stale (refresh-test-state page))
               (on (refresh-test-call t (refresh-test-classes)))
               (fresh (refresh-test-state page)))
          (list :hook-registered registered?
                :off-by-default off-by-default?
                :before before
                :switch-off (list :refreshed (first off) :state stale)
                :switch-on (list :refreshed-this-page (equal (first on) (list page))
                                 :failed (second on)
                                 :state fresh)))))))

(define-object refresh-pages-fresh-and-stale ()
  :computed-slots ((regression-test-data (refresh-pages-fresh-and-stale-results))))

(register-test-definition 'refresh-pages-fresh-and-stale)


;;
;; 2. Slots set by hand, on the root and on a child, are still set after
;; the refresh; the root keeps the instance id it was made with and the
;; response lock it had.
;;
(defun refresh-pages-set-slots-survive-results ()
  (with-refresh-test-roots (:refresh-pages-2)
    (gwl-lift-refreshed:define-refreshed-pages)
    (let* ((page (refresh-test-root 'gwl-lift-refreshed:refreshed-page :refresh-pages-2))
           (lock (the-object page response-lock)))
      (refresh-test-state page)
      (the-object page (set-slot! :remark "set by hand"))
      (the-object page first-part (set-slot! :size 7))
      (gwl-lift-refreshed:amend-refreshed-page)
      (let ((on (refresh-test-call t (refresh-test-classes))))
        (list :refreshed-this-page (equal (first on) (list page))
              :state (refresh-test-state page)
              :root-slot (the-object page remark)
              :root-slot-status (the-object page (slot-status :remark))
              :child-slot-kept (eql (the-object page first-part size) 7)
              :child-slot-status (the-object page first-part (slot-status :size))
              :new-child-at-its-default (eql (the-object page second-part size) 1)
              :instance-id-kept (eq (the-object page instance-id) :refresh-pages-2)
              :locks-responses (and (the-object page lock-responses?) t)
              :same-response-lock (eq (the-object page response-lock) lock))))))

(define-object refresh-pages-set-slots-survive ()
  :computed-slots ((regression-test-data (refresh-pages-set-slots-survive-results))))

(register-test-definition 'refresh-pages-set-slots-survive)


;;
;; 3. Which roots: the redefined class's, one of another class of its
;; package, and one of another package that inherits from it are
;; refreshed; a root with nothing of the redefined class is not, and a
;; slot it had computed is still computed.
;;
(defun refresh-pages-bystander-untouched-results ()
  (with-refresh-test-roots (:refresh-pages-3a :refresh-pages-3b :refresh-pages-3c :refresh-pages-3d)
    (gwl-lift-refreshed:define-refreshed-pages)
    (gwl-lift-bystander:define-bystander-pages)
    (let ((page (refresh-test-root 'gwl-lift-refreshed:refreshed-page :refresh-pages-3a))
          (same-package (refresh-test-root 'gwl-lift-refreshed:same-package-page :refresh-pages-3b))
          (borrowing (refresh-test-root 'gwl-lift-bystander:borrowing-page :refresh-pages-3c))
          (bystander (refresh-test-root 'gwl-lift-bystander:bystander-page :refresh-pages-3d)))
      (dolist (root (list page same-package borrowing bystander)) (refresh-test-state root))
      (gwl-lift-refreshed:amend-refreshed-page)
      (let* ((refreshed (first (refresh-test-call t (refresh-test-classes))))
             ;; read before anything is asked again
             (statuses (mapcar #'(lambda (root) (the-object root (slot-status :motto)))
                               (list page same-package borrowing bystander))))
        (list :refreshed (list :of-the-class (and (member page refreshed) t)
                               :of-its-package (and (member same-package refreshed) t)
                               :inheriting-from-it (and (member borrowing refreshed) t)
                               :bystander (and (member bystander refreshed) t)
                               :three-in-all (eql (length refreshed) 3))
              :motto-status (list :of-the-class (first statuses)
                                  :of-its-package (second statuses)
                                  :inheriting-from-it (third statuses)
                                  :bystander (fourth statuses))
              :bystander-children-status (the-object bystander (slot-status :children))
              :inheriting-state (refresh-test-state borrowing)
              :bystander-state (refresh-test-state bystander))))))

(define-object refresh-pages-bystander-untouched ()
  :computed-slots ((regression-test-data (refresh-pages-bystander-untouched-results))))

(register-test-definition 'refresh-pages-bystander-untouched)


;;
;; 4. A root whose update! signals an error is reported, and the other
;; root is refreshed all the same.  The table is walked in no promised
;; order, so the scene is played twice, the faulty root first under one
;; key and then second under the other: in one of the two it is met
;; before the good one.
;;
(defun refresh-test-failure-scene (first-type second-type)
  (with-refresh-test-roots (:refresh-pages-4a :refresh-pages-4b)
    (gwl-lift-refreshed:define-refreshed-pages)
    (let* ((root-a (refresh-test-root first-type :refresh-pages-4a))
           (root-b (refresh-test-root second-type :refresh-pages-4b))
           (faulty (if (typep root-a 'gwl-lift-refreshed:faulty-page) root-a root-b))
           (good (if (eq faulty root-a) root-b root-a)))
      (refresh-test-state good)
      (refresh-test-state faulty)
      (gwl-lift-refreshed:amend-refreshed-page)
      (let ((on (refresh-test-call t (refresh-test-classes))))
        (list :good-refreshed (equal (first on) (list good))
              :faulty-reported (equal (mapcar #'car (second on)) (list faulty))
              :reported-an-error (and (typep (cdr (first (second on))) 'error) t)
              :good (refresh-test-state good)
              :faulty (refresh-test-state faulty))))))

(defun refresh-pages-failure-isolated-results ()
  (list :faulty-first (refresh-test-failure-scene 'gwl-lift-refreshed:faulty-page
                                                  'gwl-lift-refreshed:refreshed-page)
        :faulty-second (refresh-test-failure-scene 'gwl-lift-refreshed:refreshed-page
                                                   'gwl-lift-refreshed:faulty-page)))

(define-object refresh-pages-failure-isolated ()
  :computed-slots ((regression-test-data (refresh-pages-failure-isolated-results))))

(register-test-definition 'refresh-pages-failure-isolated)


;;
;; 5. A refreshed root whose page has a stream open is marked changed,
;; which is what wakes the stream; one with no stream gets no channel.
;; The open stream is a subscriber put on the root's channel by hand.
;;
(defun refresh-pages-stream-told-results ()
  (with-refresh-test-roots (:refresh-pages-5a :refresh-pages-5b)
    (gwl-lift-refreshed:define-refreshed-pages)
    (let* ((streaming (refresh-test-root 'gwl-lift-refreshed:refreshed-page :refresh-pages-5a))
           (quiet (refresh-test-root 'gwl-lift-refreshed:refreshed-page :refresh-pages-5b))
           (channel (gwl::sheet-channel streaming)))
      (unwind-protect
           (progn
             (push (list nil) (gwl::sheet-channel-subscribers channel))
             (refresh-test-state streaming)
             (refresh-test-state quiet)
             (gwl-lift-refreshed:amend-refreshed-page)
             (let* ((streaming? (and (sheet-streaming-p streaming) t))
                    (marked-before? (and (gwl::sheet-channel-dirty? channel) t))
                    (refreshed (first (refresh-test-call t (refresh-test-classes)))))
               (list :streaming streaming?
                     :marked-changed-before marked-before?
                     :both-refreshed (and (member streaming refreshed) (member quiet refreshed)
                                          (eql (length refreshed) 2))
                     :marked-changed-after (and (gwl::sheet-channel-dirty? channel) t)
                     :quiet-root-has-a-channel (and (gwl::sheet-channel quiet :create? nil) t))))
        (gwl::drop-sheet-channel :refresh-pages-5a)
        (gwl::drop-sheet-channel :refresh-pages-5b)))))

(define-object refresh-pages-stream-told ()
  :computed-slots ((regression-test-data (refresh-pages-stream-told-results))))

(register-test-definition 'refresh-pages-stream-told)
