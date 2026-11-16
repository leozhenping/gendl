;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl-lift-tests)

;;
;; invite-gate and visitor-log: the names records are kept under.  An
;; invite is not minted for a blank or path-like name, nor for one with
;; the same letters as a name already invited; the log keeps, reads and
;; deletes nothing under such a name (an empty one once made the
;; uploads directory the filesystem's root); and no invite token reaches
;; a line, however the query spells its key.  Everything happens in a
;; directory of its own under the temporary directory, removed after.
;; The delete of an empty name is tried only once the log has said it
;; has no file for it, so this test cannot harm the machine it runs on
;; with an older visitor-log in the image: it fails instead.  The suite
;; compares numbers loosely, so every count here is a T or NIL.
;;

(defun visitor-log-test-request (method address)
  "An AllegroServe request for ADDRESS, as a door sees one, with no server."
  (let ((req (make-instance 'net.aserve::http-request :method method :uri (net.uri:parse-uri address))))
    (setf (net.aserve::request-header-block req) nil)
    req))

(defun visitor-log-test-minted? (gate name)
  (handler-case (progn (invite-gate:mint-invite! gate name) :minted)
    (error () :refused)))

(define-object visitor-log-names-test (base-object)

  :computed-slots
  ((regression-test-data
    (let* ((root (merge-pathnames (format nil "visitor-log-names-~36r/" (random (expt 36 6) (make-random-state t)))
                                  (uiop:temporary-directory)))
           (top (merge-pathnames "activity/" root))
           (beside (merge-pathnames "beside.txt" root))
           (roster (merge-pathnames "invites.sexp" root))
           (gate (invite-gate:make-gate :name "Test" :prefix "/app"))
           (log (visitor-log:make-visitor-log :reads '("/app/")))
           ;; asked of while reading a request's cookies; nothing is started
           (net.aserve:*wserver* (make-instance 'net.aserve:wserver))
           (*error-output* (make-broadcast-stream)))
      (unwind-protect
           (progn
             (ensure-directories-exist top)
             (with-open-file (out beside :direction :output :if-exists :supersede)
               (write-line "a file beside the log" out))
             (visitor-log:open-log! log top)
             (setf (invite-gate:gate-invites-file gate) (namestring roster))
             (let* ((token (invite-gate:mint-invite! gate "Ann Lee"))
                    (minted (list :empty (visitor-log-test-minted? gate "")
                                  :blank (visitor-log-test-minted? gate "   ")
                                  :slash (visitor-log-test-minted? gate "../etc")
                                  :like-another (visitor-log-test-minted? gate "ann_lee")
                                  :open-gate (visitor-log-test-minted? gate "Open Gate")
                                  :same-again (visitor-log-test-minted? gate "Ann Lee"))))
               ;; a roster line written by hand, with an empty name
               (with-open-file (out roster :direction :output :if-exists :append)
                 (write-line "(\"handwrittentoken\" \"\" \"2026-11-16\")" out))
               (visitor-log:note! log gate (visitor-log-test-request :get (format nil "/app/?invite=~a&x=1" token)))
               (visitor-log:note! log gate (visitor-log-test-request :get (format nil "/app/?%69nvite=~a&x=2" token)))
               (visitor-log:note! log gate (visitor-log-test-request :post (format nil "/app/upload?invite=~a&note=~a" token token))
                                  :upload (coerce '(137 80 78 71 1 2 3) '(vector (unsigned-byte 8))))
               (visitor-log:note! log gate (visitor-log-test-request :get "/app/?invite=handwrittentoken"))
               (let* ((lines (visitor-log:lines log "Ann Lee"))
                      (empty-name-safe? (null (visitor-log:visitor-file-name "")))
                      (empty-delete (if empty-name-safe?
                                        (handler-case (progn (visitor-log:delete-visitor! log "") :deleted)
                                          (error () :refused))
                                        :not-tried))
                      (slash-delete (if (null (visitor-log:visitor-file-name "../etc"))
                                        (handler-case (progn (visitor-log:delete-visitor! log "../etc") :deleted)
                                          (error () :refused))
                                        :not-tried))
                      (gone (visitor-log:delete-visitor! log "Ann Lee")))
                 (list
                  (list :minted minted)
                  (list :file-names
                        :empty (null (visitor-log:visitor-file-name ""))
                        :slash (null (visitor-log:visitor-file-name "a/b"))
                        :dots (null (visitor-log:visitor-file-name ".."))
                        :spaced (visitor-log:visitor-file-name "Ann Lee")
                        :open (visitor-log:visitor-file-name nil))
                  (list :three-lines (= (length lines) 3)
                        :queries (mapcar (lambda (line) (getf line :query)) lines)
                        :token-nowhere (notany (lambda (line) (search token (prin1-to-string line))) lines))
                  (list :hand-written-empty-name-kept-nothing
                        (null (probe-file (merge-pathnames ".log" top))))
                  (list :deletes :empty empty-delete :slash slash-delete
                        :beside-still-there (and (probe-file beside) t)
                        :log-still-there (and (probe-file top) t))
                  (list :named-delete-took-three-lines-and-one-upload (equal gone '(:lines 3 :uploads 1))
                        :none-left (null (visitor-log:visitor-keys log)))))))
        (when (and (probe-file root) (search "visitor-log-names-" (namestring root)))
          (uiop:delete-directory-tree (uiop:ensure-directory-pathname root) :validate t)))))))

(register-test-definition 'visitor-log-names-test)
