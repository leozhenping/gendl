(in-package :gwl)
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(defun session-report () 
  "Returns list of instances in a runtime environment. Those that are of type session-control-mixin, it provides more detailed information, that can be useful in tracking the session life. Currently, this is intended to run from the lisp command prompt."
  
  (let ((session-active 0)
	(session-recovery 0)
	(unknown 0))
  (maphash #'(lambda (k v) 
	       (let ((inst (car v)))
		 (if (typep inst 'session-control-mixin)
		     (let ((recovery? (typep inst 'session-recovery)))
		       (if recovery?
			   (incf session-recovery)
			 (incf session-active))
		       (format t "Key: ~a   Org Type:  ~s   Is Active?: ~a   Expires:   ~a~%"
			       k (the-object inst :org-type) (not (typep inst 'session-recovery))
			       (when (the-object inst expires-at)
				 (multiple-value-bind (sec min hr day mon yr)
				     (decode-universal-time (the-object inst expires-at))
				   (format nil "~d-~2,'0d-~2,'0d :: ~2,'0d:~2,'0d:~2,'0d"
					   yr mon day hr min sec)))))
		   (progn
		     (incf unknown)
		     (format t "~a ~s~%" k inst)))))
	   *instance-hash-table*)
  (format t "~2%************ Summary **************~%")
  (format t "
Active sessions:   ~d
Recovery sessions: ~d
Other sessions:    ~d
                  -----
Total sessions:    ~d"
	  session-active
	  session-recovery
	  unknown	  
	  (+ session-active session-recovery unknown))))
