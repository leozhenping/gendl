;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;
;; gwl:refresh-redefined-pages! (gwl/ajax/source/datastar.lisp), the
;; class-redefinition hook that brings the live page roots of redefined
;; classes up to date when gwl:*refresh-pages-on-redefinition?* is set:
;; a root with a stream open has update! called on it at once, any other
;; is marked and brought up to date at its next request, at the door.
;; The doors themselves, under real requests, are in
;; refresh-stale-pages.lisp; here the hook, and refresh-stale-page!,
;; what every door calls, called by hand.  The tests call the hook by
;; hand with a list of classes, so nothing sleeps and no thread is made:
;; gwl:*class-redefinition-hooks* is bound to nil while they define and
;; amend, which keeps the settle thread from starting, and the switch is
;; bound, never set.  Each puts its roots in gwl:*instance-hash-table*
;; as publish-shared does, a list of the root, and takes them out again,
;; with any mark the hook put on them.
;;
;; The pages are of two packages of their own.  The function refreshes a
;; root of a redefined class and a root whose type is of a redefined
;; class's package, so pages defined in gwl-lift-tests would have had
;; every other test's roots refreshed with them, and a root that must be
;; left alone has to be of another package.  The names are long because
;; these packages use gwl's, whose exports a short name could be.
;;
;; Each test defines the pages again, which takes an earlier test's
;; amendment away.  The suite compares numbers loosely and drops NILs, so
;; each test judges for itself and answers a keyword for each thing it
;; looked at, one word when it is as it should be and another when not.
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

(defun forget-refresh-test-root (key)
  "Take the root under KEY out of the instance table, with its mark and
its channel."
  (let ((root (first (gethash key *instance-hash-table*))))
    (when root (gwl::forget-stale-page! root)))
  (remhash key *instance-hash-table*)
  (gwl::drop-sheet-channel key))

(defmacro with-refresh-test-roots ((&rest keys) &body body)
  "BODY with no redefinition hooks and nothing written to *error-output*;
the roots under KEYS are taken out of the instance table afterwards, and
unmarked."
  `(let ((*class-redefinition-hooks* nil)
         (*error-output* (make-broadcast-stream)))
     (unwind-protect (progn ,@body)
       (dolist (key ',keys) (forget-refresh-test-root key)))))

(defun refresh-test-state (page)
  "What PAGE answers for its children and for a plain computed slot."
  (list :children (mapcar #'(lambda (child) (make-keyword (the-object child name-for-display)))
                          (the-object page children))
        :motto (the-object page motto)))

(defun refresh-test-call (switch classes)
  "refresh-redefined-pages! on CLASSES with the switch bound to SWITCH:
a list of its four values, refreshed, failed, marked and fenced."
  (let ((*refresh-pages-on-redefinition?* switch))
    (multiple-value-list (refresh-redefined-pages! classes))))

(defun refresh-test-classes ()
  (list (find-class 'gwl-lift-refreshed:refreshed-page)))

(defun verdict (good? yes no)
  "YES when GOOD?, else NO: a keyword either way, which the suite's
comparison neither drops nor reads loosely."
  (if good? yes no))

(defparameter *old-state* '(:children (:first-part) :motto :before))
(defparameter *new-state* '(:children (:first-part :second-part) :motto :after))


;;
;; 1. With the switch off the hook does nothing.  With it on, a root that
;; had answered before the amendment is marked, not updated: it answers
;; as before until it is next asked through a door, and then (here
;; refresh-stale-page!, which every door calls) from the definition as
;; it stands, and is no longer marked.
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
               (marked-when-off? (gwl::page-stale-p page))
               (on (refresh-test-call t (refresh-test-classes)))
               (marked? (gwl::page-stale-p page))
               (status (the-object page (slot-status :motto)))
               (stale (refresh-test-state page))
               (refreshed? (gwl::refresh-stale-page! page))
               (fresh (refresh-test-state page))
               (again? (gwl::refresh-stale-page! page)))
          (list (verdict registered? :hook-registered :hook-not-registered)
                (verdict off-by-default? :off-by-default :on-by-default)
                (verdict (equal before *old-state*) :old-before :not-old-before)
                (verdict (and (every #'null off) (not marked-when-off?)) :off-does-nothing :off-did-something)
                (verdict (equal (third on) (list page)) :on-marks-the-page :on-did-not-mark-it)
                (verdict (null (first on)) :on-refreshes-nothing-now :on-refreshed-at-once)
                (verdict marked? :page-marked :page-not-marked)
                (verdict (and (eq status :evaluated) (equal stale *old-state*))
                         :untouched-until-asked :touched-before-asked)
                (verdict refreshed? :door-refreshed :door-did-not-refresh)
                (verdict (equal fresh *new-state*) :answers-new :answers-old)
                (verdict (not (gwl::page-stale-p page)) :mark-cleared :mark-kept)
                (verdict (not again?) :refreshed-once :refreshed-twice)))))))

(define-object refresh-pages-fresh-and-stale ()
  :computed-slots ((regression-test-data (refresh-pages-fresh-and-stale-results))))

(register-test-definition 'refresh-pages-fresh-and-stale)


;;
;; 2. Slots set by hand, on the root and on a child, are still set after
;; the refresh; the root keeps the instance id it was made with and the
;; response lock it had, the same objects.
;;
(defun refresh-pages-set-slots-survive-results ()
  (with-refresh-test-roots (:refresh-pages-2)
    (gwl-lift-refreshed:define-refreshed-pages)
    (let* ((page (refresh-test-root 'gwl-lift-refreshed:refreshed-page :refresh-pages-2))
           (lock (the-object page response-lock))
           (iid (the-object page instance-id)))
      (refresh-test-state page)
      (the-object page (set-slot! :remark "set by hand"))
      (the-object page first-part (set-slot! :size 7))
      (gwl-lift-refreshed:amend-refreshed-page)
      (let ((on (refresh-test-call t (refresh-test-classes)))
            (refreshed? (gwl::refresh-stale-page! page)))
        (list (verdict (and (equal (third on) (list page)) refreshed?) :marked-then-refreshed :not-refreshed)
              (verdict (equal (refresh-test-state page) *new-state*) :answers-new :answers-old)
              (verdict (equal (the-object page remark) "set by hand") :root-slot-kept :root-slot-lost)
              (the-object page (slot-status :remark))
              (verdict (eql (the-object page first-part size) 7) :child-slot-kept :child-slot-lost)
              (the-object page first-part (slot-status :size))
              (verdict (eql (the-object page second-part size) 1) :new-child-at-its-default :new-child-wrong)
              (verdict (eq (the-object page instance-id) iid) :same-instance-id :new-instance-id)
              (verdict (the-object page lock-responses?) :locks-responses :locks-no-responses)
              (verdict (eq (the-object page response-lock) lock) :same-response-lock :new-response-lock))))))

(define-object refresh-pages-set-slots-survive ()
  :computed-slots ((regression-test-data (refresh-pages-set-slots-survive-results))))

(register-test-definition 'refresh-pages-set-slots-survive)


;;
;; 3. Which roots: the redefined class's, one of another class of its
;; package, and one of another package that inherits from it are
;; marked; a root with nothing of the redefined class is neither marked
;; nor refreshed, and a slot it had computed is still computed.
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
      (let* ((on (refresh-test-call t (refresh-test-classes)))
             (marked (third on))
             ;; read before anything is asked again
             (statuses (mapcar #'(lambda (root) (the-object root (slot-status :motto)))
                               (list page same-package borrowing bystander))))
        (list (verdict (member page marked) :of-the-class-marked :of-the-class-not-marked)
              (verdict (member same-package marked) :of-its-package-marked :of-its-package-not-marked)
              (verdict (member borrowing marked) :inheriting-marked :inheriting-not-marked)
              (verdict (not (member bystander marked)) :bystander-not-marked :bystander-marked)
              (verdict (not (gwl::page-stale-p bystander)) :bystander-unmarked :bystander-stale)
              (verdict (and (eql (length marked) 3) (null (first on)) (null (fourth on)))
                       :three-marked-none-refreshed :other-count)
              (verdict (every #'(lambda (status) (eq status :evaluated)) statuses)
                       :all-untouched-by-the-hook :some-touched-by-the-hook)
              (the-object bystander (slot-status :children))
              (progn (gwl::refresh-stale-page! borrowing)
                     (gwl::refresh-stale-page! bystander)
                     (verdict (equal (refresh-test-state borrowing) *new-state*)
                              :inheriting-answers-new :inheriting-answers-old))
              (verdict (eq (the-object bystander (slot-status :motto)) :evaluated)
                       :bystander-still-computed :bystander-refreshed)
              (verdict (equal (refresh-test-state bystander) '(:children nil :motto :bystander))
                       :bystander-as-it-was :bystander-changed))))))

(define-object refresh-pages-bystander-untouched ()
  :computed-slots ((regression-test-data (refresh-pages-bystander-untouched-results))))

(register-test-definition 'refresh-pages-bystander-untouched)


;;
;; 4. A root whose update! signals an error: the refresh answers nil,
;; the failure is reported once, as a line of text, the mark is cleared
;; (it is not tried again at every request) and the root is as it was;
;; another root marked by the same batch is refreshed all the same.  The
;; same with the root's stream open, where the hook updates at once: the
;; failure is in its second value and the other root is still marked.
;;
(defun refresh-test-failure-count (iid)
  (count iid gwl::*page-refresh-failures* :key #'car :test #'equal))

(defun refresh-pages-failure-isolated-results ()
  (with-refresh-test-roots (:refresh-pages-4a :refresh-pages-4b :refresh-pages-4c)
    (gwl-lift-refreshed:define-refreshed-pages)
    (let* ((faulty (refresh-test-root 'gwl-lift-refreshed:faulty-page :refresh-pages-4a))
           (good (refresh-test-root 'gwl-lift-refreshed:refreshed-page :refresh-pages-4b))
           (streaming (refresh-test-root 'gwl-lift-refreshed:faulty-page :refresh-pages-4c))
           (channel (gwl::sheet-channel streaming))
           (failures-before (refresh-test-failure-count :refresh-pages-4a)))
      (push (list nil) (gwl::sheet-channel-subscribers channel))
      (dolist (root (list faulty good streaming)) (refresh-test-state root))
      (gwl-lift-refreshed:amend-refreshed-page)
      (let* ((on (refresh-test-call t (refresh-test-classes)))
             (faulty-refreshed? (gwl::refresh-stale-page! faulty))
             (failures (- (refresh-test-failure-count :refresh-pages-4a) failures-before))
             (faulty-again? (gwl::refresh-stale-page! faulty))
             (failures-again (- (refresh-test-failure-count :refresh-pages-4a) failures-before))
             (good-marked? (gwl::page-stale-p good))
             (good-refreshed? (gwl::refresh-stale-page! good)))
        (list (verdict (and (member faulty (third on)) (member good (third on)))
                       :both-quiet-roots-marked :not-both-marked)
              (verdict (equal (mapcar #'car (second on)) (list streaming))
                       :streaming-failure-in-second-value :streaming-failure-not-reported)
              (verdict (typep (cdr (first (second on))) 'error) :reported-an-error :reported-no-error)
              (verdict (not faulty-refreshed?) :faulty-not-refreshed :faulty-refreshed)
              (verdict (eql failures 1) :reported-once :not-reported-once)
              (verdict (stringp (cdr (find :refresh-pages-4a gwl::*page-refresh-failures* :key #'car)))
                       :kept-as-text :kept-otherwise)
              (verdict (not (gwl::page-stale-p faulty)) :faulty-mark-cleared :faulty-mark-kept)
              (verdict (and (not faulty-again?) (eql failures-again 1)) :not-tried-again :tried-again)
              (verdict (equal (refresh-test-state faulty) *old-state*) :faulty-as-it-was :faulty-changed)
              (verdict (and good-marked? good-refreshed?) :good-refreshed-after :good-not-refreshed)
              (verdict (equal (refresh-test-state good) *new-state*) :good-answers-new :good-answers-old)
              (verdict (null (gwl::sheet-channel-collecting? channel))
                       :channel-given-back :channel-held))))))

(define-object refresh-pages-failure-isolated ()
  :computed-slots ((regression-test-data (refresh-pages-failure-isolated-results))))

(register-test-definition 'refresh-pages-failure-isolated)


;;
;; 5. A root whose page has a stream open is updated as the batch is
;; heard, and its channel is marked changed, which is what wakes the
;; stream, and given back; a root with no stream is marked, left as it
;; is until a request, and gets no channel.  The open stream is a
;; subscriber put on the root's channel by hand.
;;
(defun refresh-pages-stream-told-results ()
  (with-refresh-test-roots (:refresh-pages-5a :refresh-pages-5b)
    (gwl-lift-refreshed:define-refreshed-pages)
    (let* ((streaming (refresh-test-root 'gwl-lift-refreshed:refreshed-page :refresh-pages-5a))
           (quiet (refresh-test-root 'gwl-lift-refreshed:refreshed-page :refresh-pages-5b))
           (channel (gwl::sheet-channel streaming)))
      (push (list nil) (gwl::sheet-channel-subscribers channel))
      (refresh-test-state streaming)
      (refresh-test-state quiet)
      (gwl-lift-refreshed:amend-refreshed-page)
      (let* ((streaming? (sheet-streaming-p streaming))
             (changed-before? (gwl::sheet-channel-dirty? channel))
             (on (refresh-test-call t (refresh-test-classes)))
             (quiet-status (the-object quiet (slot-status :motto))))
        (list (verdict streaming? :streaming :not-streaming)
              (verdict (not changed-before?) :unchanged-before :changed-before)
              (verdict (equal (first on) (list streaming)) :streaming-refreshed-now :streaming-not-refreshed)
              (verdict (equal (third on) (list quiet)) :quiet-marked :quiet-not-marked)
              (verdict (gwl::sheet-channel-dirty? channel) :stream-told :stream-not-told)
              (verdict (null (gwl::sheet-channel-collecting? channel)) :channel-given-back :channel-held)
              (verdict (not (gwl::page-stale-p streaming)) :streaming-unmarked :streaming-marked)
              (verdict (equal (refresh-test-state streaming) *new-state*)
                       :streaming-answers-new :streaming-answers-old)
              (verdict (eq quiet-status :evaluated) :quiet-untouched :quiet-touched)
              (verdict (not (gwl::sheet-channel quiet :create? nil)) :quiet-has-no-channel :quiet-has-a-channel))))))

(define-object refresh-pages-stream-told ()
  :computed-slots ((regression-test-data (refresh-pages-stream-told-results))))

(register-test-definition 'refresh-pages-stream-told)
