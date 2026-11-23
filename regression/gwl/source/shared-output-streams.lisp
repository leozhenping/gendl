;;;;  -*- Coding: utf-8-unix -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;
;; On Allegro CL, start-gwl marks the streams the server's threads share
;; for their output as synchronized output streams
;; (gwl::synchronize-shared-output-streams, gwl/zzinit/source/initialize.lisp).
;; The test asks, from a thread made for the purpose, as a request's worker
;; is made, whether what *terminal-io*, *standard-output* and
;; *error-output* stand for there reads as marked.  The other Lisps have no
;; such mark: there the three answer T, and the list of shared streams is
;; empty.
;;

(defun shared-output-streams-marked ()
  "Plist: for each of *terminal-io*, *standard-output* and *error-output*
as the calling thread has it, T when every stream its output ends up in
is marked as a synchronized output stream."
  (flet ((marked? (stream)
           #+allegro
           (and (every #'excl:synchronized-output-stream-p
                       (gwl::output-stream-targets stream))
                t)
           #-allegro
           (and stream t)))
    (list :terminal-io (marked? *terminal-io*)
          :standard-output (marked? *standard-output*)
          :error-output (marked? *error-output*))))

(defun shared-output-streams-cases ()
  (list :in-a-new-thread
        (bt2:join-thread
         (bt2:make-thread #'shared-output-streams-marked
                          :name "shared-output-streams-test"))
        ;; Allegro CL has streams to mark; the others have none
        :streams-to-mark?
        (eql (and (gwl::shared-output-streams) t)
             #+allegro t #-allegro nil)))

(define-object shared-output-streams (base-object)
  :computed-slots
  ((regression-test-data (shared-output-streams-cases))))

(register-test-definition 'shared-output-streams)
