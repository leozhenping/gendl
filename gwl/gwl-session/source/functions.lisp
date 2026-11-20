;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(defun clear-nil-sessions ()
  (maphash #'(lambda(key val)
               (let ((object (first val)))
                 (when (and (eql (class-of (class-of object)) (find-class 'gdl-class))
                            (or (null (defaulting (the-object object instance-id)))
                                (null (defaulting (the-object object time-last-touched)))))
                   (clear-instance key))))
           *instance-hash-table*))


(defun start-session-reaper (&key (minutes 20) (debug? t) (listeners 20) extra-functions restart-server?)
  (format t "~2%Lauching Expired Session Reaper to awaken and run every ~a minute~:p~2%" minutes)
  (glisp:process-run-function
   "GWL Session Reaper" 
   #'(lambda() 
       (do ()(nil) (sleep (* minutes 60))
         (when debug? (format t "~&Reaper waking up...~%"))

         ;;(clear-nil-sessions)
         
         (when *reap-expired-sessions?*
           ;; The roots are listed under the registries' lock and each is
           ;; looked at outside it: clearing one takes the lock itself, and
           ;; a session's own clean-up may take as long as it likes.
           (dolist (object (with-session-registries
                             (let (objects)
                               (maphash #'(lambda (key val) (declare (ignore key))
                                            (push (first val) objects))
                                        *instance-hash-table*)
                               objects)))
             (when (typep object 'session-control-mixin)
               (the-object object (clear-expired-session :debug? debug?))))
           (flush-session-registries))
         (when restart-server?
           (glisp:w-o-interrupts
             (let ((port (server-port)))
               (when (and port (>= port 1000))
                 (net.aserve:shutdown) (net.aserve:start :port port :listeners listeners)))))
         (glisp:w-o-interrupts
           (mapc #'funcall (ensure-list extra-functions)) (glisp:gc-full))))))


(defun publish-make-and-answer (server)

  (publish :path "/make"
           :server server
           :content-type "text/html"
           :function 'make-object-internal)

  (publish :path "/answer"
           :server server
           :content-type "text/html"
           :function 'answer))

(pushnew 'publish-make-and-answer *publishers*)

(defun publish-fixed-prefix (fixed-prefix)
  (with-all-servers (server)
    (publish :path (string-append "/" fixed-prefix "/make")
             :server server
             :content-type "text/html"
             :function 'make-object-internal)

    (publish :path (string-append "/" fixed-prefix "/answer")
             :server server
             :content-type "text/html"
             :function 'answer)))
