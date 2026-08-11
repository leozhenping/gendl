;;;; -*- coding: utf-8 -*-
;;
;; Copyright 2020 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (Gendl).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;;
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;;

(in-package :parenscript)

(defmethod ps-print ((number number))
  (cond
    ((integerp number)
     (format *psw-stream* "~D" number))
    ((or (typep number 'single-float)
         (typep number 'double-float))
     ;; Match *read-default-float-format* to the actual float type to avoid
     ;; Allegro’s type suffix (d/s) under WSIS, and disable readable printing.
     (let* ((*print-readably* nil)
            (*read-default-float-format*
              (etypecase number
                ;;(short-float  'short-float)
                (single-float 'single-float)
                (double-float 'double-float)
                ;;(long-float   'long-float)
                ))
            (s (format nil "~f" number))
            )
       (write-string s *psw-stream*)))
    (t
     ;; Ratios and other numbers: coerce to a double and reuse the
     ;; float path.
     (ps-print (coerce number 'double-float)))))


(in-package :gwl)

(defun gwl-clean-helper/script ()
  "Define window.GWL_CLEAN with regCleanup for registering keyed cleanup functions; clean on pagehide/visibilitychange hidden."
  (ps:ps*
   '((lambda ()
       (unless (ps:getprop window "GWL_CLEAN")
         (ps:var cleanups (ps:create))  ;; Use plain object for key => fn

         (defun reg-cleanup (key fn)
           (setf (ps:getprop cleanups key) fn))

         (ps:var
          cleaner
          (lambda (e)
            (ps:for-in (key cleanups)
              (let ((fn (ps:getprop cleanups key)))
                (when fn  ;; Guard against undefined
                  (ps:try (fn)
                          (:catch (err)
                            (ps:chain console (warn (+ "[GWL_CLEAN] Error in cleanup for " key ": " err))))))))))

         (ps:chain window (add-event-listener "pagehide" cleaner))

         (ps:chain document (add-event-listener "visibilitychange"
                                                (lambda (e)
                                                  (when (string= (ps:getprop document "visibilityState") "hidden")
                                                    (cleaner e))
                                                  (ps:var __ 0))))  ;; Avoid implicit return

         (setf (ps:getprop window "GWL_CLEAN")
               (ps:create "regCleanup" reg-cleanup)))))))



(defun gwl-ajax-helper/script ()
  (ps:ps*
   '((lambda ()
       (when (not (ps:aref window "GWL_CALL_KV"))
         (ps:var js-to-lisp
		 (lambda (v)
                   (cond
                     ((eql v null) "nil")
                     ((eql (typeof v) "boolean") (if v "t" "nil"))
                     ((eql (typeof v) "number") ((ps:getprop v "toString")))
                     ((eql (typeof v) "object")
                      (js-object-to-lisp-plist v)))))

	 (ps:var keywordize (lambda(s) (+ ":" s)))
	 
	 (ps:var js-object-to-lisp-plist
		 (lambda (obj)
		   (let ((s "("))
		     (ps:for-in (k obj)
				(let ((v (ps:getprop obj k)))
				  (setf s (+ s " " (keywordize k)
					     " " (js-to-lisp v)))))
		     (+ s ")"))))

	 (let ((gwl-call-kv
		 (lambda
		     (iid bashee-rp respondent-rp &optional fn args quiet?)
		   (let* ((args-plist (js-object-to-lisp-plist args))
			  (enc (or (ps:aref window "encode64")
				   (ps:aref window "btoa")))
			  (ajax (ps:aref window "gdlAjax"))
			  ;; Case-preserving pipes on the payload keywords:
			  ;; the gdlAjax handler getfs :|iid| :|bashee| etc.
			  ;; (matching what the form-control path emits).
			  ;; Unpiped :iid reads as :IID on ANSI-upcasing
			  ;; lisps (CCL) and only happened to work on
			  ;; modern-mode Allegro.
			  (payload (+ "(:|iid| \"" iid "\""
				      " :|bashee| (:%rp% " bashee-rp ")"
				      " :|respondent| (:%rp% " respondent-rp ")"
				      " :|function| " fn
				      " :|arguments| " args-plist ")")))
		     (ajax nil (+ "args=" (enc payload)) true quiet?)))))
           (setf (ps:aref window "GWL_CALL_KV") gwl-call-kv)))))))
