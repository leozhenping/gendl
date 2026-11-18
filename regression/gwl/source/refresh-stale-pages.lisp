;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;
;; The doors of a page marked for an update at its next request
;; (gwl:*refresh-pages-on-redefinition?*; refresh-redefined-pages.lisp
;; has the hook that marks): each brings the root up to date before it
;; finds the request's objects, and with the switch off none does
;; anything it did not do before.  Real requests, to this suite's own
;; server.
;;
;; A request is answered on one of the server's threads, which sees the
;; switch's global value, not a let in the test's thread, and the switch
;; is bound here, never set.  So the tests publish doors of their own,
;; /regression-stale/on/... and /regression-stale/off/..., each binding
;; the switch on its worker's thread and calling the real door function:
;; gwl::answer, gwl::gdlAjax, gwl::gdl-action, gwl::gdl-stream, and for
;; a page's own address gwl::respond-with-part, given the page object
;; that address's function holds (a table here, by name).  The real
;; address a page publishes is asked with the switch off only (test 5),
;; as the suite runs with it.  The doors also bind *error-output* to a
;; sink and the stream's keepalive to a second, so that a stream's
;; worker notices soon after its client has gone.
;;
;; The hook is called by hand with the switch bound in the test's
;; thread, which marks in gwl's own table; whatever a test marks, puts
;; in the instance table or publishes, it takes out in unwind-protect.
;; What a request reached is heard through gwl-lift-stale::*heard*, set
;; on the server's thread by the object the request named.  A stream
;; never ends: its status line is read from a socket with a deadline
;; (answer-body-limit-await-line, which polls), then the socket is
;; closed.
;;

(gwl:define-package :gwl-lift-stale
  (:export #:define-stale-pages #:amend-stale-child #:amend-stale-root
           #:stale-root #:stale-child #:faulty-stale-root
           #:lockless-stale-root #:opted-in-stale-root #:*heard*))


(in-package :gwl-lift-stale)

(defvar *heard* nil
  "What the object a request reached answered for its motto, set on the
server's thread.")

(defun define-stale-pages ()
  (eval '(define-object stale-child (base-ajax-sheet)
          :computed-slots ((motto :before)
                           (main-sheet-body (format nil "motto-~(~a~)" (the motto))))
          :functions ((hear! () (setq *heard* (the motto)))
                      (after-set! () (setq *heard* (the motto)) nil))))
  (eval '(define-object stale-root (base-ajax-sheet)
          :input-slots ((remark "as made")
                        (ajax-callable-functions :any))
          :computed-slots ((motto :before)
                           (main-sheet-body (format nil "motto-~(~a~)" (the motto))))
          :objects ((first-page :type 'stale-child))
          ;; asked from this process, not by the browser a session is
          ;; minted for, so the remote host check is passed
          :functions ((do-security-check () t)
                      (hear-signals! (signals)
                                     (declare (ignore signals))
                                     (setq *heard* (the motto))))))
  ;; a page that cannot be updated
  (eval '(define-object faulty-stale-root (stale-root)
          :functions ((update! (&rest arguments)
                               (error "~s does not update (~s)." self arguments)))))
  ;; a page that keeps no response lock, as datastar-mixin's do
  (eval '(define-object lockless-stale-root (datastar-mixin stale-root)
          :input-slots ((datastar-actions (list :hear-signals!)))))
  ;; the same, its application having said it may be refreshed
  (eval '(define-object opted-in-stale-root (lockless-stale-root)
          :input-slots ((refresh-on-redefinition? t)))))

(defun amend-stale-child ()
  (eval '(define-object-amendment stale-child ()
          :computed-slots ((motto :after)))))

(defun amend-stale-root ()
  (eval '(define-object-amendment stale-root ()
          :computed-slots ((motto :after)))))


(in-package :gwl-lift-tests)

(defvar *stale-test-parts* (make-hash-table :test #'equal)
  "Page objects a test's present door answers for, by name.")

(defparameter *stale-doors*
  '(("present" . stale-present-door)
    ("answer" . gwl::answer)
    ("gdlAjax" . gwl::gdlAjax)
    ("gdlAction" . gwl::gdl-action)
    ("gdlStream" . gwl::gdl-stream)))

(defun stale-present-door (req ent)
  "What the address a page publishes for itself does with the page: the
page named by the request's part."
  (let ((part (gethash (net.aserve:request-query-value "part" req) *stale-test-parts*)))
    (if part
        (gwl::respond-with-part part req ent)
        (net.aserve::failed-request req))))

(defun stale-door-path (switch name)
  (format nil "/regression-stale/~(~a~)/~a" switch name))

(defun stale-door-function (on? door)
  #'(lambda (req ent)
      (let ((*refresh-pages-on-redefinition?* on?)
            (*error-output* (make-broadcast-stream))
            (gwl::*datastar-keepalive-seconds* 1))
        (funcall door req ent))))

(defmacro with-stale-doors (() &body body)
  "BODY with the test's doors published, no redefinition hooks and
nothing written to *error-output*; the doors are taken away afterwards."
  `(let ((*class-redefinition-hooks* nil)
         (*error-output* (make-broadcast-stream)))
     (dolist (switch '(:on :off))
       (dolist (door *stale-doors*)
         (net.aserve:publish :path (stale-door-path switch (car door)) :server *http-server*
                             :function (stale-door-function (eq switch :on) (cdr door)))))
     (unwind-protect (progn ,@body)
       (dolist (switch '(:on :off))
         (dolist (door *stale-doors*)
           (net.aserve:publish :path (stale-door-path switch (car door)) :server *http-server*
                               :remove t)))
       (clrhash *stale-test-parts*))))

(defun stale-test-root (type iid)
  "A page root of TYPE with the instance id IID, a string, in the instance
table as publish-shared puts one."
  (let ((root (make-object type :instance-id iid)))
    (setf (gethash (make-keyword-sensitive iid) *instance-hash-table*) (list root))
    root))

(defmacro with-stale-roots ((&rest bindings) &body body)
  "BODY with each (VAR TYPE IID) of BINDINGS bound to a new page root;
afterwards each is unmarked and cleared (clear-instance: out of the
instance table, its addresses unpublished, its channel dropped)."
  `(let ,(mapcar #'first bindings)
     (unwind-protect
          (progn
            ,@(mapcar #'(lambda (binding)
                          `(setq ,(first binding) (stale-test-root ,(second binding) ,(third binding))))
                      bindings)
            ,@body)
       ,@(mapcar #'(lambda (binding)
                     `(progn (when ,(first binding) (gwl::forget-stale-page! ,(first binding)))
                             (gwl::clear-instance (make-keyword-sensitive ,(third binding)))))
                 bindings))))

(defun stale-hook (on? class-name)
  "refresh-redefined-pages! on the class named CLASS-NAME with the switch
bound to ON?: a list of its four values."
  (let ((*refresh-pages-on-redefinition?* on?))
    (multiple-value-list (refresh-redefined-pages! (list (find-class class-name))))))

(defun stale-url (path)
  (format nil "http://127.0.0.1:~a~a" (gwl::server-port :server *http-server*) path))

(defun stale-get (path &key (method :get) content)
  "A list of the body and status a request of PATH (with its query) is
answered with; (\"\" :signaled) if it signals.  Redirects are not followed."
  (handler-case
      (multiple-value-bind (body status)
          (net.aserve.client:do-http-request (stale-url path)
            :method method :redirect nil
            :content content :content-type (when content "application/json"))
        (list (or body "") status))
    (error () (list "" :signaled))))

(defun stale-door (switch name query)
  (stale-get (format nil "~a?~a" (stale-door-path switch name) query)
             :method (if (equal name "gdlAction") :post :get)
             :content (when (equal name "gdlAction") "{}")))

(defun stale-motto-in (answer)
  "Which motto the page in ANSWER (body and status) showed."
  (let ((body (first answer)))
    (cond ((not (eql (second answer) 200)) :not-answered-200)
          ((search "motto-after" body) :showed-new)
          ((search "motto-before" body) :showed-old)
          (t :showed-neither))))

(defun stale-heard (answer)
  "What the object a request reached answered for its motto, with
whether the request was answered."
  (list (if (member (second answer) '(200 302)) :answered :not-answered)
        (case gwl-lift-stale:*heard*
          (:after :reached-new)
          (:before :reached-old)
          (t :reached-nothing))))

(defun stale-ajax-query (iid object function)
  "The query of a gdlAjax call of FUNCTION on OBJECT, found in the tree of
the root IID by its root path, as a page's own call names it."
  (format nil "args=~a&fields=~a"
          (gwl::base64-encode-safe
           (format nil "~s" (gwl::encode-for-ajax (list :|iid| iid :|bashee| object
                                                       :|function| function))))
          (gwl::base64-encode-safe "nil")))

(defun stale-stream-first-line (switch iid)
  "The first line the stream door answers for IID within ten seconds,
:no-answer, or :signaled.  Allegro's own sockets there, as in
answer-body-limit.lisp."
  (handler-case
      (let* ((port (gwl::server-port :server *http-server*))
             #-allegro (socket (usocket:socket-connect "127.0.0.1" port))
             (stream #+allegro (socket:make-socket :remote-host "127.0.0.1" :remote-port port)
                     #-allegro (usocket:socket-stream socket))
             (crlf (format nil "~c~c" #\return #\linefeed)))
        (unwind-protect
             (progn
               (format stream "GET ~a?iid=~a HTTP/1.1~aHost: 127.0.0.1~a~a"
                       (stale-door-path switch "gdlStream") iid crlf crlf crlf)
               (force-output stream)
               (answer-body-limit-await-line stream 10))
          #+allegro (ignore-errors (close stream :abort t))
          #-allegro (ignore-errors (usocket:socket-close socket))))
    (error () :signaled)))

(defun stale-status-ok (line)
  (if (and (stringp line) (search " 200" line)) :stream-answered-200 :stream-not-answered))

(defun stale-mark-word (root)
  (if (gwl::page-stale-p root) :still-marked :unmarked))


;;
;; 1. A root asked before an amendment answers its next request, made
;; after it, from the new definition with the switch on, and from the
;; old with it off.  With it on the root keeps the slot set by hand, its
;; instance id and its response lock, the same objects, and is no longer
;; marked.  Through the door of a page's own address.
;;
(defun stale-root-scene (switch iid)
  (gwl-lift-stale:define-stale-pages)
  (with-stale-roots ((root 'gwl-lift-stale:stale-root iid))
    (setf (gethash iid *stale-test-parts*) root)
    (the-object root motto)
    (let ((before (stale-door switch "present" (format nil "part=~a" iid)))
          (lock (the-object root response-lock)))
      (the-object root (set-slot! :remark "set by hand"))
      (gwl-lift-stale:amend-stale-root)
      (let* ((hook (stale-hook (eq switch :on) 'gwl-lift-stale:stale-root))
             (marked? (member root (third hook)))
             (after (stale-door switch "present" (format nil "part=~a" iid))))
        (list (stale-motto-in before)
              (if marked? :marked :not-marked)
              (stale-motto-in after)
              (verdict (equal (the-object root remark) "set by hand") :root-slot-kept :root-slot-lost)
              (verdict (equal (the-object root instance-id) iid) :same-instance-id :new-instance-id)
              (verdict (eq (the-object root response-lock) lock) :same-response-lock :new-response-lock)
              (stale-mark-word root))))))

(defun refresh-stale-door-new-and-old-results ()
  (with-stale-doors ()
    (list :switch-on (stale-root-scene :on "stale-1-on")
          :switch-off (stale-root-scene :off "stale-1-off"))))

(define-object refresh-stale-door-new-and-old ()
  :computed-slots ((regression-test-data (refresh-stale-door-new-and-old-results))))

(register-test-definition 'refresh-stale-door-new-and-old)


;;
;; 2. A child page's own address answers from the child the root has
;; after a refresh, not the one the address was made for; /answer and
;; gdlAjax, naming the child by its place in the tree, reach the new
;; child; gdlAction and gdlStream, which name the root, find it fresh.
;; Each door in a scene of its own, with the switch on.  The datastar
;; doors' roots keep no response lock and have said they may be
;; refreshed (refresh-on-redefinition? t).
;;
(defun stale-child-scene (door iid)
  (gwl-lift-stale:define-stale-pages)
  (setq gwl-lift-stale:*heard* nil)
  (with-stale-roots ((root 'gwl-lift-stale:stale-root iid))
    (let ((old-child (the-object root first-page)))
      (setf (gethash iid *stale-test-parts*) old-child)
      (the-object old-child motto)
      (gwl-lift-stale:amend-stale-child)
      (let* ((hook (stale-hook t 'gwl-lift-stale:stale-child))
             (answer (cond ((equal door "present")
                            (stale-door :on door (format nil "part=~a" iid)))
                           ((equal door "answer")
                            (stale-door :on door (format nil "requestor=~a&iid=~a"
                                                         (gwl::root-path-to-query-arg
                                                          (the-object old-child root-path))
                                                         iid)))
                           ((equal door "gdlAjax")
                            (stale-door :on door (stale-ajax-query iid old-child :hear!))))))
        (list (if (member root (third hook)) :marked :not-marked)
              (if (equal door "present") (stale-motto-in answer) (stale-heard answer))
              (verdict (not (eq (the-object root first-page) old-child))
                       :root-has-a-new-child :root-has-the-old-child)
              (stale-mark-word root))))))

(defun stale-datastar-scene (door iid)
  (gwl-lift-stale:define-stale-pages)
  (setq gwl-lift-stale:*heard* nil)
  (with-stale-roots ((root 'gwl-lift-stale:opted-in-stale-root iid))
    (the-object root motto)
    (gwl-lift-stale:amend-stale-root)
    (let* ((hook (stale-hook t 'gwl-lift-stale:stale-root))
           (answer (if (equal door "gdlAction")
                       (stale-heard (stale-door :on door (format nil "iid=~a&fn=hear-signals!" iid)))
                       (list (stale-status-ok (stale-stream-first-line :on iid))
                             (if (eq (the-object root motto) :after) :root-fresh :root-stale)))))
      (list (if (member root (third hook)) :marked :not-marked)
            answer
            (stale-mark-word root)))))

(defun refresh-stale-child-doors-results ()
  (with-stale-doors ()
    (list :present (stale-child-scene "present" "stale-2-present")
          :answer (stale-child-scene "answer" "stale-2-answer")
          :gdl-ajax (stale-child-scene "gdlAjax" "stale-2-ajax")
          :gdl-action (stale-datastar-scene "gdlAction" "stale-2-action")
          :gdl-stream (stale-datastar-scene "gdlStream" "stale-2-stream"))))

(define-object refresh-stale-child-doors ()
  :computed-slots ((regression-test-data (refresh-stale-child-doors-results))))

(register-test-definition 'refresh-stale-child-doors)


;;
;; 3. A root whose update! signals: its request is answered, from the
;; root as it stands, the failure is reported once and not tried again
;; at its next request, and another root marked by the same batch is
;; still marked and answers from the new definition at its own request.
;;
(defun stale-failure-count (iid)
  (count iid gwl::*page-refresh-failures* :key #'car :test #'equal))

(defun refresh-stale-failure-answered-results ()
  (with-stale-doors ()
    (gwl-lift-stale:define-stale-pages)
    (with-stale-roots ((faulty 'gwl-lift-stale:faulty-stale-root "stale-3-faulty")
                       (good 'gwl-lift-stale:stale-root "stale-3-good"))
      (setf (gethash "faulty" *stale-test-parts*) faulty
            (gethash "good" *stale-test-parts*) good)
      (the-object faulty motto)
      (the-object good motto)
      (gwl-lift-stale:amend-stale-root)
      (let* ((count-before (stale-failure-count "stale-3-faulty"))
             (hook (stale-hook t 'gwl-lift-stale:stale-root))
             (first-answer (stale-door :on "present" "part=faulty"))
             (failures (- (stale-failure-count "stale-3-faulty") count-before))
             (second-answer (stale-door :on "present" "part=faulty"))
             (failures-after (- (stale-failure-count "stale-3-faulty") count-before))
             (good-mark (stale-mark-word good))
             (good-answer (stale-door :on "present" "part=good")))
        (list (verdict (and (member faulty (third hook)) (member good (third hook)))
                       :both-marked :not-both-marked)
              (stale-motto-in first-answer)
              (verdict (eql failures 1) :reported-once :not-reported-once)
              (stale-mark-word faulty)
              (stale-motto-in second-answer)
              (verdict (eql failures-after 1) :not-tried-again :tried-again)
              good-mark
              (stale-motto-in good-answer)
              (stale-mark-word good))))))

(define-object refresh-stale-failure-answered ()
  :computed-slots ((regression-test-data (refresh-stale-failure-answered-results))))

(register-test-definition 'refresh-stale-failure-answered)


;;
;; 4. A root that keeps no response lock is fenced: the hook leaves it
;; unmarked, in its fourth value, and it answers from the old
;; definition.  One whose application says refresh-on-redefinition? t
;; is marked and answers from the new.
;;
(defun refresh-stale-lockless-fenced-results ()
  (with-stale-doors ()
    (gwl-lift-stale:define-stale-pages)
    (with-stale-roots ((lockless 'gwl-lift-stale:lockless-stale-root "stale-4-lockless")
                       (opted-in 'gwl-lift-stale:opted-in-stale-root "stale-4-opted-in"))
      (setf (gethash "lockless" *stale-test-parts*) lockless
            (gethash "opted-in" *stale-test-parts*) opted-in)
      (the-object lockless motto)
      (the-object opted-in motto)
      (gwl-lift-stale:amend-stale-root)
      (let ((hook (stale-hook t 'gwl-lift-stale:stale-root)))
        (list (verdict (not (the-object lockless lock-responses?)) :keeps-no-lock :keeps-a-lock)
              (verdict (not (the-object lockless refresh-on-redefinition?)) :not-opted-in :opted-in)
              (verdict (equal (fourth hook) (list lockless)) :lockless-fenced :lockless-not-fenced)
              (stale-mark-word lockless)
              (stale-motto-in (stale-door :on "present" "part=lockless"))
              (verdict (equal (third hook) (list opted-in)) :opted-in-marked :opted-in-not-marked)
              (stale-motto-in (stale-door :on "present" "part=opted-in"))
              (stale-mark-word opted-in))))))

(define-object refresh-stale-lockless-fenced ()
  :computed-slots ((regression-test-data (refresh-stale-lockless-fenced-results))))

(register-test-definition 'refresh-stale-lockless-fenced)


;;
;; 5. Switch off: roots marked by hand are left marked, and every door
;; answers from what the root had before -- the published address of a
;; child page (its real one, asked as the suite runs, with the switch
;; off), the same through the present door, /answer, gdlAjax, gdlAction
;; and gdlStream.
;;
(defun refresh-stale-switch-off-results ()
  (with-stale-doors ()
    (gwl-lift-stale:define-stale-pages)
    (setq gwl-lift-stale:*heard* nil)
    (with-stale-roots ((root 'gwl-lift-stale:stale-root "stale-5-root")
                       (datastar 'gwl-lift-stale:opted-in-stale-root "stale-5-datastar"))
      (let* ((child (the-object root first-page))
             (url (the-object child url))
             (motto (the-object child motto))
             (before (stale-get url)))
        (declare (ignore motto))
        (setf (gethash "child" *stale-test-parts*) child)
        (the-object datastar motto)
        (gwl-lift-stale:amend-stale-child)
        (gwl-lift-stale:amend-stale-root)
        (gwl::mark-page-stale! root)
        (gwl::mark-page-stale! datastar)
        (list (verdict *refresh-pages-on-redefinition?* :switch-on :switch-off)
              (stale-motto-in before)
              (stale-motto-in (stale-get url))
              (stale-motto-in (stale-door :off "present" "part=child"))
              (stale-heard (stale-door :off "answer" (format nil "requestor=first-page&iid=stale-5-root")))
              (progn (setq gwl-lift-stale:*heard* nil)
                     (stale-heard (stale-door :off "gdlAjax" (stale-ajax-query "stale-5-root" child :hear!))))
              (verdict (eq (the-object root first-page) child) :root-keeps-its-child :root-has-a-new-child)
              (stale-mark-word root)
              (progn (setq gwl-lift-stale:*heard* nil)
                     (stale-heard (stale-door :off "gdlAction" "iid=stale-5-datastar&fn=hear-signals!")))
              (stale-status-ok (stale-stream-first-line :off "stale-5-datastar"))
              (if (eq (the-object datastar motto) :before) :root-as-it-was :root-refreshed)
              (stale-mark-word datastar))))))

(define-object refresh-stale-switch-off ()
  :computed-slots ((regression-test-data (refresh-stale-switch-off-results))))

(register-test-definition 'refresh-stale-switch-off)
